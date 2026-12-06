# ==============================================================================
# 03_cleaning.r
# Cleans df_raw into df_final -- the analytic dataset.
#
# Key Methodological Updates:
#   1. Major Disposal Price: unit_price = val_major / qty_major strictly.
#      No fallback to blended rate_all (prevents channel attribution contamination).
#   2. Metric unit restriction: keeps b6q3 == "1" (kg only). Excludes number/bunches.
#   3. Pre-harvest sales flag (b6q9 > 0 | b6q19 > 0) tracked and retained.
#   4. FSU cluster ID: paste(state, district, sample, fsu_slno, sep = "_").
#   5. Land bins aligned with NSS SSS sampling cuts (0.25, 1.00, 2.00 ha cutpoints).
#      Source: Block 5 row-10 (total possessed, acres) minus row-6 (homestead, acres),
#      converted to hectares. ZERO is treated as a separate bin (landless/non-cultivating).
#      DO NOT label bins as 'SSS 1-4' -- SSS 1 in the design = non-agricultural households.
#   6. Disaggregated 6-channel taxonomy (Local Trader, Input Dealer, APMC Mandi,
#      Govt Procurement, Cooperative/FPO, Processor/Contract). Code 09 (Others) flagged.
#   7. 2018-19 MSP schedule attached; price_to_msp & MSP bands (Below, At, Above) computed.
#   8. Non-destructive outlier flagging (rule-based 0.3-3.0x MSP and 1%-99% bounds).
#   9. Full Attrition Table by Caste logged and saved.
#  10. Household-level Selection into Selling table by Caste x Land Class saved.
#  11. Data-quality assertions run before saving df_final.rds.
# ==============================================================================

if (!exists("df_raw", inherits = TRUE)) {
  .loader_candidates <- c(
    "02_dataloading_FINAL.r",
    file.path("cleaning", "02_dataloading_FINAL.r"),
    file.path("code", "cleaning", "02_dataloading_FINAL.r")
  )
  .loader_candidates <- .loader_candidates[file.exists(.loader_candidates)]
  if (length(.loader_candidates) == 0) {
    stop("df_raw not found and 02_dataloading_FINAL.r could not be located. ",
         "Run from the project root or code/cleaning/.", call. = FALSE)
  }
  source(.loader_candidates[1])
}

# ---- Results directory (absolute, from 00_config.R) --------------------------
if (!exists("RESULTS_DIR", inherits = TRUE)) {
  .cfg_candidates <- c(
    "00_config.R",
    file.path("cleaning", "00_config.R"),
    file.path("code", "cleaning", "00_config.R")
  )
  .cfg_candidates <- .cfg_candidates[file.exists(.cfg_candidates)]
  if (length(.cfg_candidates) > 0) source(.cfg_candidates[1])
}
if (!exists("RESULTS_DIR", inherits = TRUE)) {
  RESULTS_DIR <- if (dir.exists("../results")) "../results" else "results"
}
dir.create(RESULTS_DIR, showWarnings = FALSE, recursive = TRUE)

safe_num <- function(x) as.numeric(as.character(haven::zap_labels(x)))

cat("\n=== CLEANING AND PREPARING ANALYTIC DATASET ===\n")

process_data <- function(df) {

  # --------------------------------------------------------------------------
  # STEP 0: INITIAL ATTRITION TRACKER
  # --------------------------------------------------------------------------
  attrition_steps <- list()

  log_attrition <- function(step_name, data_step) {
    counts <- data_step %>%
      mutate(
        caste = case_when(
          social_group == 1 ~ "ST",
          social_group == 2 ~ "SC",
          social_group == 3 ~ "OBC",
          social_group == 9 ~ "General",
          TRUE              ~ NA_character_
        )
      ) %>%
      group_by(caste) %>%
      summarise(n = n(), .groups = "drop") %>%
      pivot_wider(names_from = caste, values_from = n, values_fill = 0) %>%
      mutate(
        Total = nrow(data_step),
        Step  = step_name
      ) %>%
      select(Step, Total, General, OBC, SC, ST)
    counts
  }

  # Standardize column names to lowercase
  df_in <- df %>% rename_with(tolower)
  attrition_steps[[1]] <- log_attrition("0. Raw Block 6 records", df_in)

  # --------------------------------------------------------------------------
  # STEP 1: EXCLUDE SUMMARY & DUMMY CROP ROWS
  # b6q1 == '9' is pre-computed summary row; b6q2 == '9999' is dummy total
  # --------------------------------------------------------------------------
  cat("[1] Excluding summary and dummy crop rows...\n")
  df_step1 <- df_in %>%
    filter(as.character(b6q1) != "9", as.character(b6q2) != "9999")
  attrition_steps[[2]] <- log_attrition("1. Valid crop records (non-summary)", df_step1)

  # --------------------------------------------------------------------------
  # HOUSEHOLD-LEVEL SELECTION INTO SELLING TABLE
  # Before conditioning on sale, calculate the proportion of crop-producing HHs
  # that sold any produce, by Caste x Land Class
  # --------------------------------------------------------------------------
  cat("\n[Selection into Selling] Computing household-level crop sale participation...\n")
  hh_crop_sales <- df_step1 %>%
    mutate(
      caste_cat = factor(
        case_when(
          social_group == 1 ~ "ST",
          social_group == 2 ~ "SC",
          social_group == 3 ~ "OBC",
          social_group == 9 ~ "General",
          TRUE              ~ NA_character_
        ),
        levels = c("General", "OBC", "SC", "ST")
      ),
      # Agricultural land possessed excluding homestead, in hectares
      # total_land_acres = Block5 row10.b5q3 - row6.b5q3 (correct operational holding)
      land_ha = total_land * 0.404686,
      land_class = factor(
        case_when(
          is.na(land_ha)                   ~ NA_character_,
          land_ha == 0                     ~ "Zero",
          land_ha > 0 & land_ha < 0.25    ~ "<0.25 ha",
          land_ha >= 0.25 & land_ha < 1.00 ~ "0.25-1.00 ha",
          land_ha >= 1.00 & land_ha < 2.00 ~ "1.00-2.00 ha",
          land_ha >= 2.00                  ~ "2.00+ ha",
          TRUE                             ~ NA_character_
        ),
        levels = c("Zero", "<0.25 ha", "0.25-1.00 ha", "1.00-2.00 ha", "2.00+ ha")
      ),
      has_any_sale = as.integer(!is.na(b6q12) & b6q12 > 0 & !is.na(b6q13) & b6q13 > 0),
      hh_wt = safe_num(mlt) / WEIGHT_DIVISOR
    ) %>%
    # Aggregate to UNIQUE HOUSEHOLD (panel_id) level across both visits (avoids double-counting panel HHs)
    group_by(panel_id, caste_cat, land_class) %>%
    summarise(
      sold_anything = as.integer(any(has_any_sale == 1, na.rm = TRUE)),
      hh_wt         = first(hh_wt),
      .groups       = "drop"
    )

  hh_selling_tab <- hh_crop_sales %>%
    filter(!is.na(caste_cat), !is.na(land_class)) %>%
    group_by(caste_cat, land_class) %>%
    summarise(
      total_hh       = n(),
      selling_hh     = sum(sold_anything),
      unweighted_pct = round(100 * mean(sold_anything), 1),
      weighted_pct   = round(100 * sum(sold_anything * hh_wt) / sum(hh_wt), 1),
      .groups        = "drop"
    )
  write.csv(hh_selling_tab, file.path(RESULTS_DIR, "household_selling_participation.csv"), row.names = FALSE)
  cat("   Saved household selling participation to household_selling_participation.csv\n")
  print(as.data.frame(hh_selling_tab))

  # --------------------------------------------------------------------------
  # STEP 2: RESTRICT TO TRANSACTIONS WITH ACTUAL MAJOR DISPOSALS
  # Major disposal price: unit_price = val_major / qty_major strictly.
  # Drop rows where qty_major <= 0 or val_major <= 0 or agency is missing.
  # --------------------------------------------------------------------------
  cat("\n[2] Filtering to actual major disposals (strict val_major / qty_major)...\n")
  df_step2 <- df_step1 %>%
    mutate(
      qty_major = as.numeric(b6q12),
      val_major = as.numeric(b6q13),
      agency_raw = as.numeric(haven::zap_labels(b6q10))
    ) %>%
    filter(!is.na(qty_major), qty_major > 0,
           !is.na(val_major), val_major > 0,
           !is.na(agency_raw), agency_raw > 0)
  attrition_steps[[3]] <- log_attrition("2. Actual major disposals (qty > 0 & val > 0 & valid agency)", df_step2)

  # --------------------------------------------------------------------------
  # STEP 3: RESTRICT TO METRIC UNITS (b6q3 == 1, kg only)
  # Log how many non-kg rows are dropped by caste and state
  # --------------------------------------------------------------------------
  cat("[3] Filtering to metric weight transactions (b6q3 == 1, kg only)...\n")
  non_kg_dropped <- df_step2 %>%
    filter(as.character(b6q3) != "1") %>%
    mutate(
      caste = case_when(
        social_group == 1 ~ "ST",
        social_group == 2 ~ "SC",
        social_group == 3 ~ "OBC",
        social_group == 9 ~ "General",
        TRUE              ~ NA_character_
      ),
      state_pad = stringr::str_pad(as.character(state), 2, pad = "0")
    )
  cat(sprintf("   Non-kg rows dropped: %d\n", nrow(non_kg_dropped)))
  non_kg_summary <- non_kg_dropped %>%
    group_by(state_pad, caste) %>%
    summarise(dropped_n = n(), .groups = "drop") %>%
    pivot_wider(names_from = caste, values_from = dropped_n, values_fill = 0)
  write.csv(non_kg_summary, file.path(RESULTS_DIR, "non_kg_filter_drops_by_state_caste.csv"), row.names = FALSE)

  df_step3 <- df_step2 %>% filter(as.character(b6q3) == "1")
  attrition_steps[[4]] <- log_attrition("3. Metric units only (b6q3 == 1, kg)", df_step3)

  # --------------------------------------------------------------------------
  # STEP 4: CONSTRUCT CORE ANALYTIC VARIABLES
  # --------------------------------------------------------------------------
  cat("[4] Constructing analytic variables, 6-channel taxonomy, and land bins...\n")
  df_step4 <- df_step3 %>%
    mutate(
      # --- IDENTIFIERS ---
      hhid        = as.character(hhid),
      fsu_slno    = as.character(fsu_slno),
      # Some records ship with a blank sample component. Left as "", paste()
      # creates a malformed fsu_id ("36_17__70319") that splits one village
      # into two PSUs. Coalesce to "0" so the FSU key stays well-formed.
      sample      = {
        s <- as.character(sample)
        ifelse(is.na(s) | trimws(s) == "", "0", s)
      },
      state       = stringr::str_pad(as.character(state), 2, pad = "0"),
      district    = stringr::str_pad(as.character(district), 2, pad = "0"),
      crop_code   = as.character(b6q2),
      visit       = as.character(visit),

      # Unique FSU identifier (FSU serials are NOT unique across state/district/sample)
      fsu_id      = paste(state, district, sample, fsu_slno, sep = "_"),

      # Multiplier / Sampling weight
      weight      = as.numeric(mlt) / WEIGHT_DIVISOR,

      # --- PRICES & QUANTITIES ---
      # Strict major disposal price
      unit_price  = val_major / qty_major,
      qty_sold    = qty_major,

      # All disposals rate (for diagnostics)
      rate_all    = as.numeric(b6q18),
      qty_all     = as.numeric(b6q16),
      # Strictly verified single disposal (requires qty_all to be non-missing and equal to qty_major)
      is_single_disposal = as.integer(!is.na(qty_all) & qty_all == qty_major),

      # --- PRE-HARVEST SALES ---
      preharvest_area  = as.numeric(b6q9),
      val_preharvest   = as.numeric(b6q19),
      is_preharvest_sale = as.integer(coalesce(preharvest_area, 0) > 0 | coalesce(val_preharvest, 0) > 0),

      # --- PRODUCTION & TENANCY ---
      qty_produced     = as.numeric(b6q8),
      area_irrigated   = as.numeric(b6q4),
      area_unirrigated = as.numeric(b6q6),
      irrigation_share = case_when(
        (coalesce(area_irrigated, 0) + coalesce(area_unirrigated, 0)) > 0 ~
          coalesce(area_irrigated, 0) / (coalesce(area_irrigated, 0) + coalesce(area_unirrigated, 0)),
        TRUE ~ 0
      ),
      is_sharecropper  = as.integer(is_sharecropper),

      # --- SOCIAL GROUP ---
      social_group = as.numeric(haven::zap_labels(social_group)),
      caste_cat    = factor(
        case_when(
          social_group == 1 ~ "ST",
          social_group == 2 ~ "SC",
          social_group == 3 ~ "OBC",
          social_group == 9 ~ "General",
          TRUE              ~ NA_character_
        ),
        levels = c("General", "OBC", "SC", "ST")
      ),

      # --- LANDHOLDING (Operational agricultural land possessed excluding homestead) ---
      # Source: Block5 row10.b5q3 - row6.b5q3, converted from acres to ha
      # Units confirmed: b5q3 label = "area of land (0.00 acre)"
      # SSS sampling cutpoints: 0.25, 1.00, 2.00 ha (= 0.618, 2.471, 4.942 acres)
      # DO NOT collapse Zero into <0.25 ha -- they are a distinct landless group
      total_land_acres = as.numeric(total_land),
      land_ha          = total_land_acres * 0.404686,
      land_class       = factor(
        case_when(
          is.na(land_ha) ~ NA_character_,
          land_ha == 0   ~ "Zero",
          land_ha > 0 & land_ha < 0.25    ~ "<0.25 ha",
          land_ha >= 0.25 & land_ha < 1.00 ~ "0.25-1.00 ha",
          land_ha >= 1.00 & land_ha < 2.00 ~ "1.00-2.00 ha",
          land_ha >= 2.00                  ~ "2.00+ ha",
          TRUE                             ~ NA_character_
        ),
        levels = c("Zero", "<0.25 ha", "0.25-1.00 ha", "1.00-2.00 ha", "2.00+ ha")
      ),

      # Print land_ha distribution as a diagnostic
      # (will print below outside mutate)

      # --- WEALTH ---
      mpce           = as.numeric(haven::zap_labels(mpce)),
      log_unit_price = log(unit_price),
      log_qty_sold   = log(qty_sold),
      log_mpce       = log(pmax(mpce, 1, na.rm = TRUE)),
      log_total_land = log(pmax(total_land_acres, 0.01, na.rm = TRUE)),

      # --- DISAGGREGATED 6-CHANNEL TAXONOMY ---
      agency_code = agency_raw,
      channel_6cat = factor(
        case_when(
          agency_code == 1 ~ "Local Trader",
          agency_code == 3 ~ "Input Dealer",
          agency_code == 2 ~ "APMC Mandi",
          agency_code == 5 ~ "Govt Procurement",
          agency_code %in% c(4, 6) ~ "Cooperative/FPO",
          agency_code %in% c(7, 8) ~ "Processor/Contract",
          TRUE ~ NA_character_
        ),
        levels = c("Local Trader", "Input Dealer", "APMC Mandi", "Govt Procurement", "Cooperative/FPO", "Processor/Contract")
      ),

      # Macro 3-channel grouping (for comparative overviews)
      channel_3cat = factor(
        case_when(
          agency_code %in% c(1, 3, 7, 8) ~ "Market",
          agency_code %in% c(2, 5)       ~ "Government",
          agency_code %in% c(4, 6)       ~ "Farmer Organisation",
          TRUE                           ~ NA_character_
        ),
        levels = c("Market", "Government", "Farmer Organisation")
      ),

      # --- SATISFACTION / DISSATISFACTION CODES (Block 6 Col 11) ---
      # 1=satisfactory, 2=lower price, 3=delayed payment, 4=loan deduction, 5=faulty weighing, 9=others
      satisfaction_code   = as.character(as.numeric(haven::zap_labels(b6q11))),
      is_satisfied        = as.integer(satisfaction_code == "1"),
      dissat_lower_price  = as.integer(satisfaction_code == "2"),
      dissat_delayed_pay  = as.integer(satisfaction_code == "3"),
      dissat_loan_deduct  = as.integer(satisfaction_code == "4"), # Direct debt interlinkage
      dissat_faulty_weigh = as.integer(satisfaction_code == "5")  # Under-weighing discount
    )

  # LAND_HA DIAGNOSTIC: print before channel filter so we can verify bins
  cat("\n[LAND DIAGNOSTIC] land_ha summary (operational excl. homestead, ha):\n")
  print(summary(df_step4$land_ha))
  cat("[LAND DIAGNOSTIC] land_class unweighted shares:\n")
  print(round(prop.table(table(df_step4$land_class, useNA = "always")) * 100, 1))

  # ---- Diagnostic: share of Paddy/Wheat quantity sold via unclassified agency (code 09) ----
  # Code 09 (Others) is excluded from channel_6cat and therefore from df_final.
  # Record its share here so the descriptive phase can footnote it.
  agency09_excl <- df_step4 %>%
    filter(crop_code %in% c("0101", "0106")) %>%
    mutate(
      is_code09 = as.integer(agency_raw == 9),
      qty = as.numeric(qty_major)
    ) %>%
    group_by(crop_code) %>%
    summarise(
      n_entries        = n(),
      n_code09         = sum(is_code09, na.rm = TRUE),
      pct_entries_code09 = round(100 * sum(is_code09, na.rm = TRUE) / n(), 2),
      qty_total        = sum(qty, na.rm = TRUE),
      qty_code09       = sum(qty[is_code09 == 1], na.rm = TRUE),
      pct_qty_code09   = round(100 * sum(qty[is_code09 == 1], na.rm = TRUE) / sum(qty, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    mutate(crop_unit = ifelse(crop_code == "0101", "Paddy/rice", "Wheat")) %>%
    select(crop_unit, n_entries, n_code09, pct_entries_code09, qty_total, qty_code09, pct_qty_code09)
  write.csv(agency09_excl, file.path(RESULTS_DIR, "agency09_excluded.csv"), row.names = FALSE)
  cat("   Saved agency09_excluded.csv (code 09 exclusion diagnostic)\n")

  # Exclude Code 09 (Others), unclassified channels, and missing/non-positive weights
  df_step4_valid_chan <- df_step4 %>%
    filter(!is.na(channel_6cat), !is.na(weight), weight > 0)
  attrition_steps[[5]] <- log_attrition("4. Valid channels & positive weights (excl. Code 09)", df_step4_valid_chan)

  # --------------------------------------------------------------------------
  # STEP 5: ATTACH MSP TAXONOMY & PRICE RELATIVE TO MSP / MEDIAN
  # --------------------------------------------------------------------------
  cat("[5] Attaching 2018-19 MSP schedule and computing MSP ratios...\n")
  # Statutory MSP Table for 2018-19 (in Rs. per kg, verified against MSP.xlsx)
  # Paddy Common: 17.50, Wheat: 17.35 in RMS 18-19 (Visit 1), 18.40 in RMS 19-20 (Visit 2)
  msp_table <- tribble(
    ~crop_code, ~crop_name_std, ~msp_v1, ~msp_v2,
    "0101",     "Paddy",        17.50,   17.50,
    "0106",     "Wheat",        17.35,   18.40,
    "0102",     "Jowar",        24.30,   24.30,
    "0103",     "Bajra",        19.50,   19.50,
    "0104",     "Maize",        17.00,   17.00,
    "0105",     "Ragi",         28.97,   28.97,
    "0107",     "Barley",       14.10,   14.40,
    "0201",     "Gram",         44.00,   46.20,
    "0202",     "Tur(Arhar)",   56.75,   56.75,
    "0203",     "Urad",         56.00,   56.00,
    "0204",     "Moong",        69.75,   69.75,
    "0205",     "Masur",        42.50,   44.75,
    "0401",     "Sugarcane",     2.75,    2.75,
    "0801",     "Jute",         37.00,   37.00,
    "1001",     "Groundnut",    48.90,   48.90,
    "1003",     "Sesamum",      62.49,   62.49,
    "1004",     "Mustard",      40.00,   42.00,
    "1005",     "Nigerseed",    58.77,   58.77,
    "1006",     "Safflower",    44.00,   49.45,
    "1007",     "Sunflower",    53.88,   53.88,
    "1009",     "Soyabean",     33.99,   33.99,
    "1101",     "Cotton",       51.50,   51.50
  )
  write.csv(msp_table, file.path(RESULTS_DIR, "msp_schedule_2018_19.csv"), row.names = FALSE)

  df_step5 <- df_step4_valid_chan %>%
    left_join(msp_table, by = "crop_code") %>%
    mutate(
      msp_price = case_when(
        visit == "1" ~ msp_v1,
        visit == "2" ~ msp_v2,
        TRUE         ~ msp_v1
      ),
      is_msp_crop = !is.na(msp_price),
      price_to_msp = ifelse(is_msp_crop, unit_price / msp_price, NA_real_),
      msp_band = case_when(
        !is_msp_crop                     ~ "Non-MSP Crop",
        unit_price < 0.98 * msp_price    ~ "Below MSP",
        unit_price <= 1.02 * msp_price   ~ "At MSP",
        unit_price > 1.02 * msp_price    ~ "Above MSP"
      ),
      msp_band = factor(msp_band, levels = c("Below MSP", "At MSP", "Above MSP", "Non-MSP Crop"))
    ) %>%
    # Relative price within district x crop x visit (and state x crop x visit)
    group_by(state, crop_code, visit) %>%
    mutate(
      state_crop_med_price = median(unit_price, na.rm = TRUE),
      price_to_state_median = unit_price / state_crop_med_price
    ) %>%
    ungroup()

  # --------------------------------------------------------------------------
  # STEP 6: OUTLIER & PLAUSIBILITY FLAGGING (NON-DESTRUCTIVE & ROBUST TRIMMING)
  # --------------------------------------------------------------------------
  cat("[6] Flagging price plausibility and extreme bounds...\n")
  df_step6 <- df_step5 %>%
    mutate(
      # Plausibility rule: for MSP crops, price / MSP outside [0.30, 3.00];
      # for non-MSP crops, price / state_crop_median outside [0.20, 5.00]
      is_price_implausible = case_when(
        is_msp_crop ~ as.integer(price_to_msp < 0.30 | price_to_msp > 3.00),
        TRUE        ~ as.integer(price_to_state_median < 0.20 | price_to_state_median > 5.00)
      )
    ) %>%
    group_by(crop_code) %>%
    mutate(
      p01_crop = quantile(unit_price, 0.01, na.rm = TRUE),
      p99_crop = quantile(unit_price, 0.99, na.rm = TRUE),
      is_trimmed_1_99 = as.integer(unit_price < p01_crop | unit_price > p99_crop)
    ) %>%
    ungroup() %>%
    select(-p01_crop, -p99_crop)

  # Retain the flags, do NOT drop the rows.
  # Headline descriptives are UNTRIMMED (all post-code-09 rows). The 1%-99%
  # trim and the implausibility rule become a labelled robustness sample,
  # selected with trim_sample == 1.
  df_final_clean <- df_step6 %>%
    mutate(trim_sample = as.integer(is_price_implausible == 0 & is_trimmed_1_99 == 0))
  attrition_steps[[6]] <- log_attrition("5. Full analytic sample (post code-09; trim flags retained)", df_final_clean)

  # Export attrition table
  attrition_df <- bind_rows(attrition_steps)
  write.csv(attrition_df, file.path(RESULTS_DIR, "cleaning_attrition_log.csv"), row.names = FALSE)
  cat("\n=== ATTRITION LOG ACROSS CLEANING STEPS ===\n")
  print(as.data.frame(attrition_df))

  # --------------------------------------------------------------------------
  # STEP 7: PRE-HARVEST SALE INCIDENCE BY CASTE
  # --------------------------------------------------------------------------
  cat("\n[Pre-harvest Sales] Computing incidence by caste...\n")
  preharvest_inc <- df_step4_valid_chan %>%
    group_by(caste_cat) %>%
    summarise(
      n_total          = n(),
      n_preharvest     = sum(is_preharvest_sale == 1),
      unweighted_pct   = round(100 * mean(is_preharvest_sale == 1), 2),
      weighted_pct     = round(100 * sum((is_preharvest_sale == 1) * weight) / sum(weight), 2),
      .groups          = "drop"
    )
  write.csv(preharvest_inc, file.path(RESULTS_DIR, "preharvest_sales_incidence_by_caste.csv"), row.names = FALSE)
  print(as.data.frame(preharvest_inc))

  # --------------------------------------------------------------------------
  # STEP 8: DATA QUALITY ASSERTIONS
  # --------------------------------------------------------------------------
  cat("\n=== RUNNING DATA QUALITY ASSERTIONS ===\n")

  # 1. Share of single disposals
  pct_single <- round(100 * mean(df_final_clean$is_single_disposal, na.rm = TRUE), 1)
  cat(sprintf(" [Assertion 1] Single disposal share (qty_major == qty_all): %.1f%%\n", pct_single))

  # 2. Equality of unit_price and rate_all for single disposal rows
  single_rows <- df_final_clean %>% filter(is_single_disposal == 1, !is.na(rate_all))
  pct_rate_match <- round(100 * mean(abs(single_rows$unit_price - single_rows$rate_all) < 0.05, na.rm = TRUE), 1)
  cat(sprintf(" [Assertion 2] unit_price matches rate_all on single disposals: %.1f%%\n", pct_rate_match))

  # 3. MSP heaping check: Paddy (₹17.50) and Wheat (₹18.40 in Visit 2)
  paddy_v1 <- df_final_clean %>% filter(crop_code == "0101", visit == "1")
  pct_paddy_msp <- round(100 * mean(abs(paddy_v1$unit_price - 17.50) < 0.10, na.rm = TRUE), 1)
  wheat_v2 <- df_final_clean %>% filter(crop_code == "0106", visit == "2")
  pct_wheat_msp <- round(100 * mean(abs(wheat_v2$unit_price - 18.40) < 0.10, na.rm = TRUE), 1)
  cat(sprintf(" [Assertion 3] Paddy V1 heaping at MSP (17.50 +/- 0.10): %.1f%%\n", pct_paddy_msp))
  cat(sprintf("              Wheat V2 heaping at MSP (18.40 +/- 0.10): %.1f%%\n", pct_wheat_msp))

  # 4. Check for missing values in essential regression variables
  n_miss_fsu    <- sum(is.na(df_final_clean$fsu_id))
  n_miss_weight <- sum(is.na(df_final_clean$weight) | df_final_clean$weight <= 0)
  n_miss_caste  <- sum(is.na(df_final_clean$caste_cat))
  n_miss_dist   <- sum(is.na(df_final_clean$district))
  cat(sprintf(" [Assertion 4] Missing values: fsu_id = %d, weight = %d, caste_cat = %d, district = %d\n",
              n_miss_fsu, n_miss_weight, n_miss_caste, n_miss_dist))

  if (n_miss_fsu > 0 || n_miss_weight > 0 || n_miss_caste > 0 || n_miss_dist > 0) {
    stop("Assertion failed: critical regression identifiers have missing values!")
  }
  stopifnot(!anyNA(df_final_clean$social_group))
  stopifnot(!anyNA(df_final_clean$caste_cat))
  stopifnot(all(df_final_clean$social_group %in% c(1, 2, 3, 9)))

  cat("✅ All assertions passed successfully.\n")

  # Save clean dataset
  saveRDS(df_final_clean, file.path(RESULTS_DIR, "df_final.rds"))
  cat(sprintf("\n[SAVED] Analytic dataset saved to %s/df_final.rds (N = %d transactions)\n",
              RESULTS_DIR, nrow(df_final_clean)))

  return(df_final_clean)
}

df_final <- process_data(df_raw)
cat("\n✅ 03_cleaning.r complete.\n")
