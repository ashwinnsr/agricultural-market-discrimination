# ==============================================================================
# 02_dataloading_FINAL.R
# Loads both Visit 1 and Visit 2 for Block 6 (L6+L7), Block 4, Block 5.
# Also loads Block 13 (loans), Block 14 (MSP), Block 7 (inputs) for merging.
# ==============================================================================

if (!exists("DATA_PATH", inherits = TRUE)) {
  .setup_candidates <- c(
    "01_setup.R",
    file.path("cleaning", "01_setup.R"),
    file.path("code", "cleaning", "01_setup.R")
  )
  .setup_candidates <- .setup_candidates[file.exists(.setup_candidates)]
  if (length(.setup_candidates) == 0) {
    stop("01_setup.R not found and DATA_PATH is undefined. ",
         "Run from the project root or code/cleaning/.", call. = FALSE)
  }
  source(.setup_candidates[1])
}

load_all_nss_data <- function() {
  cat("=== LOADING NSS 77TH ROUND DATA (BOTH VISITS) ===\n")
  R_PATH <- "C:/Program Files/R/R-4.5.3/bin/Rscript.exe"

  # read .sav and standardise column names to UPPERCASE
  read_clean <- function(filename) {
    path <- file.path(DATA_PATH, filename)
    if (!file.exists(path)) stop(paste("File missing:", filename))
    df <- read_sav(path)
    names(df) <- toupper(names(df))
    df
  }

  # Helper: safe as.numeric stripping labelled attributes
  safe_num <- function(x) as.numeric(as.character(x))

  # ===========================================================================
  # 1. BLOCK 6 CROP SALES  -- Level-06 (cols b6q1–b6q14) + Level-07 (b6q15–b6q22)
  #    The two levels share the same rows but have different columns.
  #    Join key: HHID + B6Q1 (crop serial) + B6Q2 (crop code)
  # ===========================================================================
  cat("\n[1] Loading Block 6 crop sales (both levels, both visits)...\n")

  blk6_join_keys <- c("HHID", "B6Q1", "B6Q2")

  load_blk6_visit <- function(f_l6, f_l7, visit_label) {
    l6 <- read_clean(f_l6)
    l7 <- read_clean(f_l7)
    # Level 7 has duplicate id cols + b6q15–b6q22; keep only unique cols
    l7_unique <- l7 %>% select(all_of(blk6_join_keys), matches("^B6Q1[5-9]|^B6Q2[0-2]"))
    combined <- left_join(l6, l7_unique, by = blk6_join_keys) %>%
      mutate(
        visit = visit_label,
        # NSS 77th HHID format: FSU_SLNO (5 digits) + SSS (1 digit) + HH_NO (2 digits) + VISIT (1 digit) = 9 digits.
        # The first 8 digits uniquely identify the household. The 9th digit is the visit number (1 or 2).
        # We strip the visit number to construct a common panel ID for linking across waves.
        panel_id = substr(as.character(HHID), 1, 8)
      )
    cat("   Visit", visit_label, ":", nrow(combined), "rows loaded\n")
    combined
  }


  blk6_v1 <- load_blk6_visit(
    "Visit 1 Level - 06 (Block 6) output of crops produced during the period July - December 2018.sav",
    "Visit 1 Level 07 (Block 6) output of crops produced during the period July - December 2018.sav",
    "1"
  )

  # NOTE: NSS 77th Round release naming quirk: Visit 2 Block 6 filenames on disk
  # retain the string 'July - December 2018' despite containing Rabi (Jan-Jun 2019) data.
  # This has been explicitly verified against the files on disk.
  blk6_v2 <- load_blk6_visit(
    "Visit 2 Level - 06 (Block 6) output of crops produced during the period July - December 2018.sav",
    "Visit 2 Level 07 (Block 6) output of crops produced during the period July - December 2018.sav",
    "2"
  )

  # Confirming Visit 1 and Visit 2 panel_ids share panel households as expected.
  v1_panels <- unique(blk6_v1$panel_id)
  v2_panels <- unique(blk6_v2$panel_id)
  overlap <- sum(v2_panels %in% v1_panels)

  cat("\n[DIAGNOSTIC] Wave identity check (Fix 1):\n")
  cat(sprintf("   Visit 1 unique households (panel_id): %d\n", length(v1_panels)))
  cat(sprintf("   Visit 2 unique households (panel_id): %d\n", length(v2_panels)))
  cat(sprintf("   Overlapping households (panel_id):    %d (%.1f%% of Visit 2)\n", overlap, 100 * overlap / length(v2_panels)))

  if (identical(sort(v1_panels), sort(v2_panels))) {
    stop("CRITICAL ERROR: Visit 2 is an exact duplicate of Visit 1 panel_id set!")
  } else if (overlap == 0) {
    warning("Zero overlap between Visit 1 and Visit 2 panel_ids. Is this expected (no panel tracking)?")
  } else {
    cat("   Wave identity check passed (Visit 1 and 2 are distinct but share panel HHs as expected).\n")
  }

  blk6 <- bind_rows(blk6_v1, blk6_v2)
  cat("   Combined Block 6:", nrow(blk6), "rows\n")

  # DIAGNOSTIC: Verify panel_id construction
  # panel_id = substr(HHID, 1, 8) correctly identifies the household.
  # NSS 77th HHID = FSU_SLNO(5) + SSS(1) + HH_NO(2) + VISITNO(1).
  # The 9th digit (VISITNO) differs across waves; stripping it gives a stable
  # 8-digit household ID to link Visit 1 and Visit 2 records.
  # This check confirms each panel_id maps to at most 1 HHID per visit wave.
  panel_check <- blk6 %>%
    group_by(panel_id, visit) %>%
    summarise(
      n_hhids = n_distinct(HHID),
      .groups = "drop"
    )
  max_hhids <- max(panel_check$n_hhids)

  cat("\n[DIAGNOSTIC] panel_id validity check:\n")
  cat(sprintf("   Maximum unique HHIDs per panel_id per visit: %d\n", max_hhids))
  if (max_hhids > 1) {
    warning("CRITICAL WARNING: panel_id maps to multiple distinct HHIDs within the same visit wave! Substring length 8 is too short.")
  } else {
    cat("   panel_id validity check passed (each panel_id maps to a single HHID per visit wave).\n")
  }


  # ===========================================================================
  # 2. BLOCK 4 HOUSEHOLD CHARACTERISTICS (Visit 1 only - canvassed once)
  # ===========================================================================
  cat("\n[2] Loading Block 4 household characteristics (Visit 1)...\n")
  blk4_raw <- read_clean("Visit1  Level - 03 (Block 4) - demographic and other particulars of household members  .sav")

  blk4 <- blk4_raw %>%
    mutate(
      social_group = safe_num(coalesce(
        if ("B4Q3" %in% names(.)) B4Q3 else NULL,
        if ("SOCIAL_GROUP" %in% names(.)) SOCIAL_GROUP else NULL
      )),
      mpce = safe_num(coalesce(
        if ("B4Q5" %in% names(.)) B4Q5 else NULL,
        if ("MPCE" %in% names(.)) MPCE else NULL
      )),
      hh_weight = safe_num(MLT) / WEIGHT_DIVISOR,
      # Strip visit suffix (always 1 for Block 4) to make it linkable to Visit 2
      panel_id = substr(as.character(HHID), 1, 8)
    ) %>%
    select(panel_id, STATE, DISTRICT, social_group, mpce, hh_weight) %>%
    distinct(panel_id, .keep_all = TRUE)
  cat("   Households:", nrow(blk4), "\n")

  # ===========================================================================
  # 3. BLOCK 5 LAND (Visit 1 -- July-Dec 2018 reference; Visit 1 Level-04)
  #    We use this for total operational land & sharecropping flag.
  # ===========================================================================
  cat("\n[3] Loading Block 5 land data (Visit 1)...\n")
  blk5_raw <- read_clean("Visit1  Level - 04 (Block 5) - particulars of land of the household and its operation during the period July- December 2018.sav")

  # ---------------------------------------------------------------------------
  # Block 5 Structure (NSS Schedule 33.1):
  #   b5q1 = row code (1=owned/homestead mix, 2–4=leased-in variants, 5=leased-out,
  #                    6=homestead, 7–9=other small parcels, 10=TOTAL possessed)
  #   b5q3 = area in ACRES (label: "area of land (0.00 acre)")
  #   b5q16 = tenure of lease for major part of land (code)
  #            Code 3 = share of produce (sharecropper flag)
  #
  # Correct derivation of operational land excl. homestead (acres):
  #   = Row-10 b5q3  (total land possessed incl. homestead)
  #   - Row-6  b5q3  (homestead land)
  #
  # SSS sampling thresholds: 0.618, 2.471, 4.942 acres = 0.25, 1.00, 2.00 ha
  # ---------------------------------------------------------------------------

  # Extract row-10 (totals) and row-6 (homestead) per household
  blk5_r10 <- blk5_raw %>%
    filter(safe_num(B5Q1) == 10) %>%
    mutate(panel_id = substr(as.character(HHID), 1, 8),
           total_possessed_acres = safe_num(B5Q3)) %>%
    select(panel_id, total_possessed_acres) %>%
    distinct(panel_id, .keep_all = TRUE)

  blk5_r6 <- blk5_raw %>%
    filter(safe_num(B5Q1) == 6) %>%
    mutate(panel_id = substr(as.character(HHID), 1, 8),
           homestead_acres = safe_num(B5Q3)) %>%
    select(panel_id, homestead_acres) %>%
    distinct(panel_id, .keep_all = TRUE)

  # Sharecropper flag: any row with lease tenure code 3 (share of produce)
  # B5Q16 = "tenure of lease for major part of the land (code)"
  blk5_lease <- blk5_raw %>%
    mutate(panel_id  = substr(as.character(HHID), 1, 8),
           lease_code = safe_num(B5Q16)) %>%
    group_by(panel_id) %>%
    summarise(is_sharecropper = as.integer(any(lease_code == 3, na.rm = TRUE)),
              .groups = "drop")

  # Leased-out area (row 5)
  blk5_r5 <- blk5_raw %>%
    filter(safe_num(B5Q1) == 5) %>%
    mutate(panel_id = substr(as.character(HHID), 1, 8),
           leased_out_acres = safe_num(B5Q3)) %>%
    group_by(panel_id) %>%
    summarise(land_leased_out = sum(leased_out_acres, na.rm = TRUE), .groups = "drop")

  # Combine
  blk5 <- blk5_r10 %>%
    left_join(blk5_r6,     by = "panel_id") %>%
    left_join(blk5_lease,  by = "panel_id") %>%
    left_join(blk5_r5,     by = "panel_id") %>%
    mutate(
      homestead_acres       = coalesce(homestead_acres, 0),
      land_leased_out       = coalesce(land_leased_out, 0),
      is_sharecropper       = coalesce(is_sharecropper, 0L),
      # Operational agricultural land possessed excluding homestead (acres)
      # = total possessed (row 10) minus homestead (row 6)
      total_land_acres      = pmax(total_possessed_acres - homestead_acres, 0, na.rm = TRUE),
      total_land            = total_land_acres,   # alias used downstream
      land_possessed_total  = total_possessed_acres,
      land_possessed_agri   = total_land_acres
    )

  # Diagnostic
  cat("   Block 5 land diagnostic (operational excl. homestead, in ACRES):\n")
  print(summary(blk5$total_land_acres))
  cat("   SSS bin shares (cutpoints: 0.618, 2.471, 4.942 acres = 0.25, 1, 2 ha):\n")
  bins_diag <- cut(blk5$total_land_acres,
    breaks = c(-Inf, 0, 0.618, 2.471, 4.942, Inf),
    labels = c("zero", "<0.25ha", "0.25-1ha", "1-2ha", ">=2ha"), right = TRUE)
  print(round(prop.table(table(bins_diag, useNA = "no")) * 100, 1))

  cat("   Households with land data:", nrow(blk5), "\n")

  # ===========================================================================
  # 4. BLOCK 13 LOANS -- aggregate to household level (Visit 1 survey date)
  # ===========================================================================
  # NOTE ON TEMPORAL STRUCTURE & MEASUREMENT:
  # Block 13 was canvassed exclusively in Visit 1 (survey date: July-Dec 2018).
  # No Block 13 was administered in Visit 2. When merged via panel_id, this
  # represents pre-season or baseline household indebtedness across both visits.
  # While it provides a reliable proxy for structural credit constraints, it
  # cannot capture seasonal loans or input credit incurred during the Rabi season.
  cat("\n[4] Loading Block 13 loan data...\n")
  blk13_raw <- read_clean("Visit 1 Level 15 (Block 13) loans (cash and kind) payable as on the date of survey.sav")

  blk13 <- blk13_raw %>%
    mutate(
      loan_source = safe_num(B13Q3),
      loan_purpose = safe_num(B13Q4),
      loan_amount = safe_num(B13Q7),
      # Institutional sources: codes 01-13; Non-institutional: 14-20
      is_institutional = as.integer(loan_source <= 13),
      # Moneylender / trader lending
      is_informal_lender = as.integer(loan_source %in% c(15, 16, 17, 20)),
      # Agricultural purpose loan
      is_agri_loan = as.integer(loan_purpose %in% c(1, 2)),
      # Farm revenue expenditure loans (purpose 2: seasonal agricultural operations / inputs)
      is_farm_rev_loan = as.integer(loan_purpose == 2),
      # Trader/input dealer debt for seasonal crop operations at survey date
      is_trader_dealer_rev = as.integer(loan_purpose == 2 & loan_source %in% c(17, 20)),
      # Strip visit suffix
      panel_id = substr(as.character(HHID), 1, 8)
    ) %>%
    group_by(panel_id) %>%
    summarise(
      total_debt = sum(loan_amount, na.rm = TRUE),
      has_any_loan = as.integer(any(!is.na(loan_amount) & loan_amount > 0)),
      has_institutional = as.integer(any(is_institutional == 1, na.rm = TRUE)),
      has_informal_lender = as.integer(any(is_informal_lender == 1, na.rm = TRUE)),
      has_agri_loan = as.integer(any(is_agri_loan == 1, na.rm = TRUE)),
      # Timing-aware flag: trader/dealer-indebted for farm revenue expenditure at Visit 1 survey
      has_trader_debt_survey = as.integer(any(is_trader_dealer_rev == 1, na.rm = TRUE)),
      trader_debt_survey_amt = sum(loan_amount[is_trader_dealer_rev == 1], na.rm = TRUE),
      .groups = "drop"
    )
  cat("   Households with loans:", nrow(blk13), "\n")

  # ===========================================================================
  # 5. BLOCK 14 MSP AWARENESS -- crop-household level
  # ===========================================================================
  cat("\n[5] Loading Block 14 MSP awareness data...\n")
  blk14_raw <- read_clean("Visit 1 Level 16 (Block 14) awareness about Minimum Support Price (MSP).sav")

  blk14 <- blk14_raw %>%
    mutate(
      crop_code = as.character(B14Q2),
      msp_aware = as.integer(safe_num(B14Q4) == 1), # 1 = aware
      knows_agency = as.integer(!is.na(safe_num(B14Q5)) & safe_num(B14Q5) != 9),
      sold_at_msp = as.integer(safe_num(B14Q6) != 9), # 9 = did not sell at MSP agency
      msp_qty = safe_num(B14Q7),
      msp_rate = safe_num(B14Q8),
      # Actual NSS 77th Schedule 33.1 B14Q9 codes:
      # 1=procurement agency not available, 2=no local purchaser, 3=poor quality,
      # 4=crop pre-pledged, 5=received better price than MSP, 9=others
      msp_skip_reason = safe_num(B14Q9),
      # Strip visit suffix
      panel_id = substr(as.character(HHID), 1, 8)
    ) %>%
    # NOTE ON MSP AWARENESS AGGREGATION:
    # In Block 14, awareness is canvassed per crop (B14Q2). The aggregation below
    # collapses across all reported crops to the household (panel_id) level.
    # Therefore, `any_msp_aware` indicates general household-level awareness of MSP
    # for AT LEAST ONE crop, rather than transaction-specific awareness for the crop
    # being marketed in Block 6.
    group_by(panel_id) %>%
    summarise(
      any_msp_aware = as.integer(any(msp_aware == 1, na.rm = TRUE)),
      any_knows_agency = as.integer(any(knows_agency == 1, na.rm = TRUE)),
      any_sold_at_msp = as.integer(any(sold_at_msp == 1, na.rm = TRUE)),
      reason_no_agency = as.integer(any(msp_skip_reason == 1, na.rm = TRUE)),
      reason_no_purchaser = as.integer(any(msp_skip_reason == 2, na.rm = TRUE)),
      reason_poor_quality = as.integer(any(msp_skip_reason == 3, na.rm = TRUE)),
      reason_prepledged = as.integer(any(msp_skip_reason == 4, na.rm = TRUE)),
      reason_better_price = as.integer(any(msp_skip_reason == 5, na.rm = TRUE)),
      reason_other = as.integer(any(msp_skip_reason == 9, na.rm = TRUE)),
      msp_skip_reason_mode = as.character(
        ifelse(all(is.na(msp_skip_reason)), NA_character_,
          names(which.max(table(msp_skip_reason[!is.na(msp_skip_reason)])))
        )
      ),
      .groups = "drop"
    )
  cat("   Households with MSP data:", nrow(blk14), "\n")

  # ===========================================================================
  # 6. BLOCK 7 INPUT COSTS -- aggregate paid-out expenses per crop per household
  # ===========================================================================
  cat("\n[6] Loading Block 7 input expenses (Visit 1)...\n")
  # We only load Visit 1 inputs to match Visit 1 crop data; Visit 2 available too
  blk7_v1 <- read_clean("Visit 1 Level 8 (Block 7) particulars of input and other expenses for crop production from July - December 2018.sav")
  blk7_v2 <- read_clean("Visit 2  Level 8 (Block 7) particulars of input and other expenses for crop production from July - December 2018.sav")

  process_blk7 <- function(df, visit_label) {
    df %>%
      mutate(
        crop_code = as.character(B7Q4),
        input_source = safe_num(B7Q5),
        paid_out_exp = safe_num(B7Q7),
        imputed_exp = safe_num(B7Q8),
        input_quality = safe_num(B7Q6),
        visit = visit_label,
        # Strip visit suffix
        panel_id = substr(as.character(HHID), 1, 8)
      ) %>%
      # Keep only derived columns before row-binding the two visits. The raw
      # B7Q4 labelled vector carries conflicting value labels between Visit 1
      # and Visit 2, which makes bind_rows() emit a warning; nothing downstream
      # uses it (input costs are aggregated to household level below).
      select(panel_id, visit, crop_code, input_source, paid_out_exp,
             imputed_exp, input_quality)
  }

  blk7 <- bind_rows(
    process_blk7(blk7_v1, "1"),
    process_blk7(blk7_v2, "2")
  ) %>%
    group_by(panel_id, visit) %>%
    summarise(
      total_paid_input_exp = sum(paid_out_exp, na.rm = TRUE),
      total_imputed_input_exp = sum(imputed_exp, na.rm = TRUE),
      # Share of inputs from institutional sources
      pct_institutional_input = mean(input_source %in% c(2, 4, 5, 6), na.rm = TRUE) * 100,
      .groups = "drop"
    )
  cat("   Input records aggregated:", nrow(blk7), "\n")

  # ===========================================================================
  # 7. FINAL MERGE
  # ===========================================================================
  cat("\n[7] Merging all blocks...\n")

  df_merged <- blk6 %>%
    # Standardise names to lowercase for analysis
    rename_with(tolower) %>%
    # Merge household-level data (Block 4, 5, 13, 14) via panel_id
    left_join(rename_with(blk4, tolower), by = c("panel_id", "state", "district")) %>%
    left_join(rename_with(blk5, tolower), by = "panel_id") %>%
    # Block 13 loans: Visit 1 only, acts as baseline/pre-season indebtedness proxy
    left_join(rename_with(blk13, tolower), by = "panel_id") %>%
    # Block 14 awareness: Household-level general MSP awareness across crops
    left_join(rename_with(blk14, tolower), by = "panel_id") %>%
    # Merge input costs (visit-specific)
    left_join(rename_with(blk7, tolower), by = c("panel_id", "visit"))

  cat("   Final merged dataset:", nrow(df_merged), "rows\n")
  cat("   Columns:", ncol(df_merged), "\n")

  return(df_merged)
}

df_raw <- load_all_nss_data()
cat("\n✅ Data loading complete.\n")
