# d8_build_frames.R -- Step 0: producer frame + household frame
#
# Why this exists: df_final is SELLER-ONLY. Cleaning drops Block 6 rows with no
# major disposal (qty_major blank), which removes ~40% of paddy/wheat producers.
# This script rebuilds a producer-level frame from the raw Block 6 files (both
# visits), keeping producers who did not sell, and joins household covariates
# (Block 1/4/5) and crop-specific MSP-module fields (Block 14, both visits).
#
# Conventions (Tasks 1-3 of the extension plan):
#   * producer denominator = qty_produced > 0 (rows with a sale but missing
#     production are sellers only and are reported separately);
#   * visits are reported separately (paddy V1 / V2, wheat V1 / V2);
#   * kg-only rows (b6q3 == 1), matching the df_final cleaning rule.
#
# Outputs (code/results/):
#   d8_crop_frame.rds            one row per household x crop x visit
#   d8_hh_frame.rds              one row per household (panel_id)
#   d8_variable_dictionary.csv   variable metadata
#   d8_sample_structure.csv      crop x visit x caste: producers/sellers/non-sellers
#   d8_block14_reconciliation.csv old household-any-crop flags vs new crop-specific
source("00_conventions.R", echo = FALSE)

suppressPackageStartupMessages(library(haven))

# ---- Locate raw data ---------------------------------------------------------
if (!exists("DATA_PATH", inherits = TRUE)) {
  cfg <- c(file.path("..", "cleaning", "00_config.R"),
           file.path("cleaning", "00_config.R"),
           "00_config.R")
  cfg <- cfg[file.exists(cfg)]
  if (length(cfg) == 0) stop("00_config.R not found; cannot locate DATA_PATH.")
  source(cfg[1])
}

read_clean <- function(filename) {
  path <- file.path(DATA_PATH, filename)
  if (!file.exists(path)) stop(paste("File missing:", filename))
  df <- read_sav(path)
  names(df) <- toupper(names(df))
  df
}
safe_num <- function(x) as.numeric(as.character(haven::zap_labels(x)))
pad2 <- function(x) stringr::str_pad(as.character(x), 2, pad = "0")

cat("\n==============================================================================\n")
cat(" D8: BUILDING PRODUCER FRAME AND HOUSEHOLD FRAME\n")
cat("==============================================================================\n")

# ===========================================================================
# 1. Household frame: Block 1 identification + Block 4 characteristics + Block 5 land
# ===========================================================================
cat("\n[1] Household frame (Visit 1 Block 1/4/5) ...\n")

b1 <- read_clean("Visit1  Level - 01 (Block 1) -identification of sample household.sav") %>%
  mutate(panel_id = substr(as.character(HHID), 1, 8)) %>%
  transmute(
    panel_id,
    state    = pad2(STATE),
    district = pad2(DISTRICT),
    sample   = { s <- as.character(SAMPLE); ifelse(is.na(s) | trimws(s) == "", "0", s) },
    fsu_slno = as.character(FSU_SLNO),
    stratum  = as.character(STRATUM),
    substratumno = as.character(SUBSTRATUMNO),
    sector   = as.character(SECTOR),
    nss_region = as.character(NSS_REGION),
    subround_v1 = as.character(SUBROUND)
  ) %>%
  distinct(panel_id, .keep_all = TRUE)

b4 <- read_clean("Visit1  Level - 03 (Block 4) - demographic and other particulars of household members  .sav") %>%
  mutate(
    panel_id = substr(as.character(HHID), 1, 8),
    social_group = safe_num(coalesce(
      if ("B4Q3" %in% names(.)) B4Q3 else NULL,
      if ("SOCIAL_GROUP" %in% names(.)) SOCIAL_GROUP else NULL
    )),
    mpce = safe_num(coalesce(
      if ("B4Q5" %in% names(.)) B4Q5 else NULL,
      if ("MPCE" %in% names(.)) MPCE else NULL
    )),
    hh_weight = safe_num(MLT) / WEIGHT_DIVISOR
  ) %>%
  select(panel_id, social_group, mpce, hh_weight) %>%
  distinct(panel_id, .keep_all = TRUE)

b5_raw <- read_clean("Visit1  Level - 04 (Block 5) - particulars of land of the household and its operation during the period July- December 2018.sav")
b5_r10 <- b5_raw %>% filter(safe_num(B5Q1) == 10) %>%
  mutate(panel_id = substr(as.character(HHID), 1, 8), total_possessed_acres = safe_num(B5Q3)) %>%
  select(panel_id, total_possessed_acres) %>% distinct(panel_id, .keep_all = TRUE)
b5_r6 <- b5_raw %>% filter(safe_num(B5Q1) == 6) %>%
  mutate(panel_id = substr(as.character(HHID), 1, 8), homestead_acres = safe_num(B5Q3)) %>%
  select(panel_id, homestead_acres) %>% distinct(panel_id, .keep_all = TRUE)
b5_lease <- b5_raw %>%
  mutate(panel_id = substr(as.character(HHID), 1, 8), lease_code = safe_num(B5Q16)) %>%
  group_by(panel_id) %>%
  summarise(is_sharecropper = as.integer(any(lease_code == 3, na.rm = TRUE)), .groups = "drop")
b5_r5 <- b5_raw %>%
  filter(safe_num(B5Q1) == 5) %>%
  mutate(panel_id = substr(as.character(HHID), 1, 8), leased_out_acres = safe_num(B5Q3)) %>%
  group_by(panel_id) %>%
  summarise(land_leased_out = sum(leased_out_acres, na.rm = TRUE), .groups = "drop")

b5 <- b5_r10 %>%
  left_join(b5_r6, by = "panel_id") %>%
  left_join(b5_lease, by = "panel_id") %>%
  left_join(b5_r5, by = "panel_id") %>%
  mutate(
    homestead_acres = coalesce(homestead_acres, 0),
    land_leased_out = coalesce(land_leased_out, 0),
    is_sharecropper = coalesce(is_sharecropper, 0L),
    total_land_acres = pmax(total_possessed_acres - homestead_acres, 0, na.rm = TRUE),
    land_ha = total_land_acres * 0.404686,
    land_class = factor(case_when(
      is.na(land_ha) ~ NA_character_,
      land_ha == 0 ~ "Zero",
      land_ha > 0 & land_ha < 0.25 ~ "<0.25 ha",
      land_ha >= 0.25 & land_ha < 1.00 ~ "0.25-1.00 ha",
      land_ha >= 1.00 & land_ha < 2.00 ~ "1.00-2.00 ha",
      land_ha >= 2.00 ~ "2.00+ ha",
      TRUE ~ NA_character_
    ), levels = c("Zero", "<0.25 ha", "0.25-1.00 ha", "1.00-2.00 ha", "2.00+ ha"))
  ) %>%
  select(panel_id, total_land_acres, land_ha, land_class, is_sharecropper, land_leased_out, homestead_acres)

# ---- Block 13 household debt flags (Visit 1, same aggregation as the pipeline) ----
b13_raw <- read_clean("Visit 1 Level 15 (Block 13) loans (cash and kind) payable as on the date of survey.sav")
b13 <- b13_raw %>%
  mutate(panel_id = substr(as.character(HHID), 1, 8),
         loan_source = safe_num(B13Q3), loan_amount = safe_num(B13Q7),
         is_institutional = as.integer(loan_source <= 13),
         is_informal_lender = as.integer(loan_source %in% c(15, 16, 17, 20)),
         is_trader_dealer_rev = as.integer(safe_num(B13Q4) == 2 & loan_source %in% c(17, 20))) %>%
  group_by(panel_id) %>%
  summarise(has_institutional = as.integer(any(is_institutional == 1, na.rm = TRUE)),
            has_informal_lender = as.integer(any(is_informal_lender == 1, na.rm = TRUE)),
            has_trader_debt_survey = as.integer(any(is_trader_dealer_rev == 1, na.rm = TRUE)),
            .groups = "drop")

hh_frame <- b1 %>%
  left_join(b4, by = "panel_id") %>%
  left_join(b5, by = "panel_id") %>%
  left_join(b13, by = "panel_id") %>%
  mutate(
    caste_cat = factor(case_when(
      social_group == 1 ~ "ST",
      social_group == 2 ~ "SC",
      social_group == 3 ~ "OBC",
      social_group == 9 ~ "General",
      TRUE ~ NA_character_
    ), levels = caste_levels),
    state_district = paste(state, district, sep = ""),
    log_mpce = log(pmax(mpce, 1, na.rm = TRUE))
  )

cat(sprintf("   Households in Block 1: %d | with caste: %d | with land: %d | with hh_weight>0: %d\n",
            nrow(hh_frame), sum(!is.na(hh_frame$caste_cat)),
            sum(!is.na(hh_frame$land_ha)), sum(hh_frame$hh_weight > 0, na.rm = TRUE)))

# ===========================================================================
# 2. Crop frame: Block 6 (both visits, all producer rows incl. non-sellers)
# ===========================================================================
cat("\n[2] Crop frame (Block 6 both visits, producers incl. non-sellers) ...\n")

load_blk6 <- function(f_l6, f_l7, visit_label) {
  l6 <- read_clean(f_l6)
  l7 <- read_clean(f_l7)
  keys <- c("HHID", "B6Q1", "B6Q2")
  l7u <- l7 %>% select(all_of(keys), matches("^B6Q1[5-9]|^B6Q2[0-2]"))
  left_join(l6, l7u, by = keys) %>% mutate(visit = visit_label)
}
b6 <- bind_rows(
  load_blk6("Visit 1 Level - 06 (Block 6) output of crops produced during the period July - December 2018.sav",
            "Visit 1 Level 07 (Block 6) output of crops produced during the period July - December 2018.sav", "1"),
  load_blk6("Visit 2 Level - 06 (Block 6) output of crops produced during the period July - December 2018.sav",
            "Visit 2 Level 07 (Block 6) output of crops produced during the period July - December 2018.sav", "2")
)

crop_frame <- b6 %>%
  mutate(
    panel_id   = substr(as.character(HHID), 1, 8),
    crop_code  = as.character(B6Q2),
    unit_code  = as.character(B6Q3),
    state      = pad2(STATE),
    district   = pad2(DISTRICT),
    sample     = { s <- as.character(SAMPLE); ifelse(is.na(s) | trimws(s) == "", "0", s) },
    fsu_slno   = as.character(FSU_SLNO),
    stratum    = as.character(STRATUM),
    substratumno = as.character(SUBSTRATUMNO),
    subround   = as.character(SUBROUND),
    fsu_id     = paste(state, district, sample, fsu_slno, sep = "_"),
    state_district = paste(state, district, sep = ""),
    weight     = as.numeric(MLT) / WEIGHT_DIVISOR,
    qty_produced = as.numeric(B6Q8),
    area_irrigated = as.numeric(B6Q4),
    area_unirrigated = as.numeric(B6Q6),
    preharvest_area = as.numeric(B6Q9),
    agency_raw = as.numeric(haven::zap_labels(B6Q10)),
    satisfaction_code = as.character(as.numeric(haven::zap_labels(B6Q11))),
    qty_major  = as.numeric(B6Q12),
    val_major  = as.numeric(B6Q13),
    qty_other  = as.numeric(B6Q14),
    val_other  = as.numeric(B6Q15),
    qty_all    = as.numeric(B6Q16),
    val_all    = as.numeric(B6Q17),
    rate_all   = as.numeric(B6Q18)
  ) %>%
  filter(crop_code %in% c(PADDY_CODE, WHEAT_CODE)) %>%
  mutate(
    produced = as.integer(!is.na(qty_produced) & qty_produced > 0),
    sold_any = as.integer(!is.na(qty_major) & qty_major > 0 &
                          !is.na(val_major) & val_major > 0),
    unit_price = if_else(sold_any == 1, val_major / qty_major, NA_real_),
    channel_grp3 = factor(channel_grp3(agency_raw), levels = CHANNEL_GRP3_LEVELS),
    channel_grp4 = factor(case_when(
      is.na(agency_raw) ~ NA_character_,
      as.numeric(agency_raw) %in% c(1, 3) ~ "Local market",
      as.numeric(agency_raw) %in% c(2, 7, 8) ~ "Formal market",
      as.numeric(agency_raw) %in% c(4, 5, 6) ~ "Institutional",
      as.numeric(agency_raw) == 9 ~ "Other (code 09)",
      TRUE ~ NA_character_
    ), levels = c(CHANNEL_GRP3_LEVELS, "Other (code 09)")),
    channel_6cat = factor(case_when(
      agency_raw == 1 ~ "Local Trader", agency_raw == 3 ~ "Input Dealer",
      agency_raw == 2 ~ "APMC Mandi", agency_raw == 5 ~ "Govt Procurement",
      agency_raw %in% c(4, 6) ~ "Cooperative/FPO",
      agency_raw %in% c(7, 8) ~ "Processor/Contract",
      TRUE ~ NA_character_
    ), levels = c("Local Trader", "Input Dealer", "APMC Mandi", "Govt Procurement",
                  "Cooperative/FPO", "Processor/Contract")),
    major_share = if_else(!is.na(qty_all) & qty_all > 0 & sold_any == 1, qty_major / qty_all, NA_real_),
    share_sold  = if_else(produced == 1 & !is.na(qty_all), qty_all / qty_produced, NA_real_),
    has_other_disposal = as.integer(!is.na(qty_all) & sold_any == 1 & qty_all > qty_major + 1e-9)
  )

# kg-only, matching the df_final cleaning rule
n_nonkg <- sum(crop_frame$unit_code != "1")
crop_frame <- crop_frame %>% filter(unit_code == "1")

# keep producers and sellers; drop rows that are neither
n_empty <- sum(crop_frame$produced == 0 & crop_frame$sold_any == 0)
crop_frame <- crop_frame %>% filter(produced == 1 | sold_any == 1)

cat(sprintf("   Paddy+wheat rows: %d | non-kg dropped: %d | empty dropped: %d\n",
            nrow(crop_frame), n_nonkg, n_empty))
cat(sprintf("   Producers (qty_produced>0): %d | sellers: %d | sellers w/o production: %d\n",
            sum(crop_frame$produced == 1), sum(crop_frame$sold_any == 1),
            sum(crop_frame$sold_any == 1 & crop_frame$produced == 0)))

# ===========================================================================
# 3. Attach household covariates and Block 14 (crop-specific, both visits)
# ===========================================================================
cat("\n[3] Joining household frame and Block 14 ...\n")

load_b14 <- function(file, visit_label) {
  x <- read_clean(file)
  x %>%
    mutate(panel_id = substr(as.character(HHID), 1, 8),
           crop_code = as.character(B14Q2),
           visit = visit_label,
           b14q4 = as.numeric(as.character(haven::zap_labels(B14Q4))),
           b14q5 = as.numeric(haven::zap_labels(B14Q5)),
           b14q6 = as.numeric(haven::zap_labels(B14Q6)),
           b14q9 = as.numeric(haven::zap_labels(B14Q9))) %>%
    transmute(panel_id, crop_code, visit,
              aware_c     = as.integer(b14q4 == 1),
              knows_c     = as.integer(!is.na(b14q5) & b14q5 != 9),
              sold_msp_c  = as.integer(!is.na(b14q6) & b14q6 != 9),
              reason_no_agency_c    = as.integer(b14q9 == 1),
              reason_no_purchaser_c = as.integer(b14q9 == 2),
              reason_poor_quality_c = as.integer(b14q9 == 3),
              reason_prepledged_c   = as.integer(b14q9 == 4),
              reason_better_price_c = as.integer(b14q9 == 5),
              reason_other_c        = as.integer(b14q9 == 9)) %>%
    distinct(panel_id, crop_code, visit, .keep_all = TRUE)
}
b14 <- bind_rows(
  load_b14("Visit 1 Level 16 (Block 14) awareness about Minimum Support Price (MSP).sav", "1"),
  load_b14("Visit 2 Level 16 (Block 14) awareness about Minimum Support Price (MSP).sav", "2")
)

crop_frame <- crop_frame %>%
  left_join(hh_frame %>% select(panel_id, caste_cat, mpce, log_mpce, hh_weight,
                               land_ha, land_class, is_sharecropper,
                               has_institutional, has_informal_lender, has_trader_debt_survey),
            by = "panel_id") %>%
  left_join(b14, by = c("panel_id", "crop_code", "visit")) %>%
  mutate(
    crop_unit = factor(if_else(crop_code == PADDY_CODE, "Paddy/rice", "Wheat"),
                       levels = c("Paddy/rice", "Wheat")),
    hh_id  = panel_id,
    hh_eff = if_else(!is.na(hh_weight) & hh_weight > 0, hh_weight, weight),
    agency_code = agency_raw
  )

# Block 14 coverage (NA = no record for that household x crop x visit)
crop_frame <- crop_frame %>%
  mutate(b14_present = as.integer(!is.na(aware_c) | !is.na(sold_msp_c) |
                                  !is.na(reason_other_c)))
cat(sprintf("   Block 14 coverage among producers: %.1f%% (paddy %.1f%%, wheat %.1f%%)\n",
            100 * mean(crop_frame$b14_present[crop_frame$produced == 1], na.rm = TRUE),
            100 * mean(crop_frame$b14_present[crop_frame$produced == 1 & crop_frame$crop_unit == "Paddy/rice"], na.rm = TRUE),
            100 * mean(crop_frame$b14_present[crop_frame$produced == 1 & crop_frame$crop_unit == "Wheat"], na.rm = TRUE)))

# ---- MSP and relative-price variables (same rules as 03_cleaning.r) ---------
msp_tab <- read.csv(file.path(RESULTS_DIR, "msp_schedule_2018_19.csv"),
                    stringsAsFactors = FALSE, colClasses = c(crop_code = "character"))
crop_frame <- crop_frame %>%
  left_join(msp_tab %>% select(crop_code, msp_v1, msp_v2), by = "crop_code") %>%
  mutate(
    msp_price = if_else(visit == "2", msp_v2, msp_v1),
    is_msp_crop = !is.na(msp_price),
    price_to_msp = if_else(is_msp_crop, unit_price / msp_price, NA_real_),
    msp_band = factor(case_when(
      !is_msp_crop ~ "Non-MSP Crop",
      unit_price < 0.98 * msp_price ~ "Below MSP",
      unit_price <= 1.02 * msp_price ~ "At MSP",
      unit_price > 1.02 * msp_price ~ "Above MSP"
    ), levels = c("Below MSP", "At MSP", "Above MSP", "Non-MSP Crop"))
  )
# State x crop x visit median on the df_final-equivalent rows (seller, valid channel)
med_price <- crop_frame %>%
  filter(sold_any == 1, !is.na(channel_grp3)) %>%
  group_by(state, crop_code, visit) %>%
  summarise(state_crop_med_price = median(unit_price, na.rm = TRUE), .groups = "drop")
crop_frame <- crop_frame %>%
  left_join(med_price, by = c("state", "crop_code", "visit")) %>%
  mutate(price_to_state_median = unit_price / state_crop_med_price)

# ---- Trim flags (same rule as 03_cleaning.r; rows are kept, only flagged) ----
trim_thr <- crop_frame %>%
  filter(sold_any == 1, !is.na(channel_grp3)) %>%
  group_by(crop_code) %>%
  summarise(p01 = quantile(unit_price, 0.01, na.rm = TRUE),
            p99 = quantile(unit_price, 0.99, na.rm = TRUE), .groups = "drop")
crop_frame <- crop_frame %>%
  left_join(trim_thr, by = "crop_code") %>%
  mutate(
    is_price_implausible = as.integer(is_msp_crop & (price_to_msp < 0.30 | price_to_msp > 3.00)),
    is_trimmed_1_99 = as.integer(coalesce(sold_any == 1 & (unit_price < p01 | unit_price > p99), FALSE)),
    trim_sample = as.integer(is_price_implausible == 0 & is_trimmed_1_99 == 0)
  ) %>%
  select(-p01, -p99)

# ===========================================================================
# 4. Assertions
# ===========================================================================
cat("\n[4] Assertions ...\n")
stopifnot(
  "no duplicate household x crop x visit" = !any(duplicated(crop_frame[c("panel_id", "crop_code", "visit")])),
  "every producer row has a caste" = all(!is.na(crop_frame$caste_cat[crop_frame$produced == 1])),
  "every row has an fsu_id" = all(!is.na(crop_frame$fsu_id)),
  "hh_eff positive" = all(crop_frame$hh_eff > 0, na.rm = TRUE),
  "unit_price equals val/qty where sold" = all(abs(crop_frame$unit_price[crop_frame$sold_any == 1] -
      crop_frame$val_major[crop_frame$sold_any == 1] / crop_frame$qty_major[crop_frame$sold_any == 1]) < 1e-8),
  "non-sellers have no unit price" = all(is.na(crop_frame$unit_price[crop_frame$sold_any == 0])),
  "sold rows have a positive qty" = all(crop_frame$qty_major[crop_frame$sold_any == 1] > 0)
)
cat("   All assertions passed.\n")

# ===========================================================================
# 5. Outputs
# ===========================================================================
cat("\n[5] Writing outputs ...\n")
saveRDS(crop_frame, file.path(RESULTS_DIR, "d8_crop_frame.rds"))
saveRDS(hh_frame,   file.path(RESULTS_DIR, "d8_hh_frame.rds"))

# --- sample structure -------------------------------------------------------
sample_structure <- crop_frame %>%
  group_by(crop_unit, visit, caste_cat) %>%
  summarise(
    n_rows = n(),
    n_producers = sum(produced == 1),
    n_sellers = sum(sold_any == 1),
    n_non_sellers = sum(produced == 1 & sold_any == 0),
    n_hh = n_distinct(panel_id),
    n_hh_producers = n_distinct(panel_id[produced == 1]),
    n_fsu = n_distinct(fsu_id),
    n_str = n_distinct(paste(state, stratum, substratumno)),
    .groups = "drop"
  ) %>%
  mutate(
    pct_sold_any = round(100 * n_sellers / pmax(n_producers, 1), 2),
    role = role_of(caste_cat),
    flag_n30 = n_producers < 30,
    flag_fsu30 = n_fsu < 30
  ) %>%
  arrange(crop_unit, visit, caste_cat)
write.csv(sample_structure, file.path(RESULTS_DIR, "d8_sample_structure.csv"), row.names = FALSE)

# --- Block 14 reconciliation: old household-any-crop vs new crop-specific ----
# The old aggregation (02_dataloading_FINAL.r) collapsed Block 14 Visit 1 across
# all crops to household-level "any" flags. Rebuild that aggregation here and
# compare it with the crop-specific flags on the same Visit 1 producer rows.
old_hh_flags <- b14 %>%
  filter(visit == "1") %>%
  group_by(panel_id) %>%
  summarise(old_any_aware = as.integer(any(aware_c == 1, na.rm = TRUE)),
            old_any_sold  = as.integer(any(sold_msp_c == 1, na.rm = TRUE)),
            .groups = "drop")
recon <- crop_frame %>%
  filter(produced == 1, visit == "1") %>%
  left_join(old_hh_flags, by = "panel_id") %>%
  mutate(old_any_aware = coalesce(old_any_aware, 0L),
         old_any_sold  = coalesce(old_any_sold, 0L)) %>%
  group_by(crop_unit) %>%
  summarise(
    n = n(),
    old_hh_any_aware_pct = round(100 * mean(old_any_aware, na.rm = TRUE), 2),
    new_crop_aware_pct   = round(100 * mean(aware_c == 1, na.rm = TRUE), 2),
    b14_missing_pct = round(100 * mean(b14_present == 0), 2),
    agreement_pct = round(100 * mean(old_any_aware == coalesce(aware_c, 0L), na.rm = TRUE), 2),
    old_ge_new_pct = round(100 * mean(old_any_aware >= coalesce(aware_c, 0L), na.rm = TRUE), 2),
    old_hh_any_sold_pct = round(100 * mean(old_any_sold, na.rm = TRUE), 2),
    new_crop_sold_pct   = round(100 * mean(sold_msp_c == 1, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(comparison = "old household-any-crop (V1) vs new crop-specific (V1)")
write.csv(recon, file.path(RESULTS_DIR, "d8_block14_reconciliation.csv"), row.names = FALSE)

# --- seller reconciliation: crop frame vs df_final --------------------------
# df_final excludes agency code 09; the producer frame keeps it as a seller.
seller_recon <- crop_frame %>%
  filter(sold_any == 1) %>%
  group_by(crop_unit, visit) %>%
  summarise(
    seller_rows = n(),
    valid_3way_channel = sum(!is.na(channel_grp3)),
    code09_rows = sum(agency_raw == 9, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    df_final %>%
      filter(crop_code %in% c(PADDY_CODE, WHEAT_CODE)) %>%
      mutate(crop_unit = factor(if_else(crop_code == PADDY_CODE, "Paddy/rice", "Wheat"),
                                levels = c("Paddy/rice", "Wheat"))) %>%
      group_by(crop_unit, visit) %>%
      summarise(df_final_rows = n(), .groups = "drop"),
    by = c("crop_unit", "visit")
  ) %>%
  mutate(match = valid_3way_channel == df_final_rows)
write.csv(seller_recon, file.path(RESULTS_DIR, "d8_seller_reconciliation.csv"), row.names = FALSE)
stopifnot("seller frame reconciles to df_final after code-09 exclusion" = all(seller_recon$match))

# --- trim-flag reconciliation ------------------------------------------------
# The frame rebuilds trim_sample from the same rule; it must flag the same rows.
df_tmp <- readRDS(file.path(RESULTS_DIR, "df_final.rds"))
n_trim_frame <- sum(crop_frame$trim_sample == 0 & crop_frame$sold_any == 1 & !is.na(crop_frame$channel_grp3))
n_trim_df <- sum(df_tmp$trim_sample == 0 & df_tmp$crop_code %in% c(PADDY_CODE, WHEAT_CODE))
cat(sprintf("   Trim-flagged rows: frame %d vs df_final %d\n", n_trim_frame, n_trim_df))
stopifnot("trim flags reconcile to df_final" = n_trim_frame == n_trim_df)

# --- variable dictionary ----------------------------------------------------
dict <- tibble::tribble(
  ~variable, ~definition, ~source, ~unit, ~transformation, ~caveat,
  "panel_id", "Household panel id (first 8 digits of HHID)", "Block 1/6/14 HHID", "-", "substr(HHID,1,8)", "9th digit is visit",
  "crop_code", "4-digit crop code", "Block 6 B6Q2 / Block 14 B14Q2", "code", "kept 0101 paddy, 0106 wheat", "other crops excluded",
  "visit", "NSS visit (reference half-year)", "Block 6 VISITNO", "1/2", "-", "V1 Jul-Dec 2018, V2 Jan-Jun 2019",
  "produced", "Producer indicator", "Block 6 B6Q8", "0/1", "qty_produced > 0", "NA production -> 0",
  "sold_any", "Seller indicator", "Block 6 B6Q12/B6Q13", "0/1", "qty_major>0 & val_major>0", "major disposal only",
  "qty_produced", "Quantity produced", "Block 6 B6Q8", "kg", "as reported", "unit code 1 only",
  "qty_major", "Quantity of major disposal", "Block 6 B6Q12", "kg", "as reported", "other disposals clubbed in B6Q16",
  "val_major", "Value of major disposal", "Block 6 B6Q13", "Rs", "as reported", "-",
  "qty_all", "Total quantity sold (major + other)", "Block 6 B6Q16", "kg", "as reported", "includes previous stock",
  "unit_price", "Realised unit value", "derived", "Rs/kg", "val_major/qty_major", "gross, not quality-adjusted",
  "channel_grp3", "3-way procurement channel", "Block 6 B6Q10", "category", "01+03 Local; 02+07+08 Formal; 04+05+06 Institutional", "code 09 excluded from 3-way",
  "channel_grp4", "4-way channel incl. code 09", "Block 6 B6Q10", "category", "as channel_grp3 plus Other (code 09)", "-",
  "agency_code", "Raw agency code 1-8", "Block 6 B6Q10", "code", "as reported", "-",
  "major_share", "Major disposal share of total sold", "derived", "ratio", "qty_major/qty_all", "NA if qty_all missing",
  "share_sold", "Marketed surplus ratio", "derived", "ratio", "qty_all/qty_produced", "may exceed 1 (previous stock)",
  "has_other_disposal", "Any non-major disposal", "derived", "0/1", "qty_all > qty_major", "-",
  "caste_cat", "Social group", "Block 4 B4Q3/SOCIAL_GROUP", "category", "ST=1, SC=2, OBC=3, General=9", "NA if other code",
  "land_ha", "Operational land excl. homestead", "Block 5 row10 - row6", "ha", "acres x 0.404686", "Visit 1 reference",
  "land_class", "Landholding class", "derived", "category", "SSS cutpoints 0.25/1/2 ha", "Zero is separate",
  "mpce", "Monthly per capita expenditure", "Block 4 B4Q5/MPCE", "Rs", "as reported", "-",
  "hh_weight", "Household multiplier", "Block 4 MLT", "weight", "MLT/100", "one zero -> hh_eff fallback",
  "hh_eff", "Effective household weight", "derived", "weight", "hh_weight if >0 else Block 6 weight", "-",
  "msp_price", "Statutory MSP for crop x visit", "msp_schedule_2018_19.csv", "Rs/kg", "msp_v1 (V1) or msp_v2 (V2)", "paddy 17.50; wheat 17.35 V1 / 18.40 V2",
  "price_to_msp", "Unit value relative to MSP", "derived", "ratio", "unit_price / msp_price", "gross price, no quality adjustment",
  "msp_band", "MSP band", "derived", "category", "below <0.98; at 0.98-1.02; above >1.02", "-",
  "state_crop_med_price", "State x crop x visit median unit value", "derived", "Rs/kg", "median over sellers with valid channel", "same rule as 03_cleaning.r",
  "price_to_state_median", "Unit value relative to state-crop median", "derived", "ratio", "unit_price / state_crop_med_price", "normalises local price level",
  "aware_c", "Aware of MSP for this crop", "Block 14 B14Q4", "0/1", "== 1", "crop-specific, both visits",
  "knows_c", "Knows the procuring agency", "Block 14 B14Q5", "0/1", "not missing and != 9", "crop-specific",
  "sold_msp_c", "Sold to an MSP procuring agency", "Block 14 B14Q6", "0/1", "not missing and != 9", "crop-specific",
  "reason_no_agency_c", "Did not sell: procurement agency not available", "Block 14 B14Q9 == 1", "0/1", "-", "first response only",
  "reason_no_purchaser_c", "Did not sell: no local purchaser", "Block 14 B14Q9 == 2", "0/1", "-", "first response only",
  "reason_poor_quality_c", "Did not sell: poor quality", "Block 14 B14Q9 == 3", "0/1", "-", "first response only",
  "reason_prepledged_c", "Did not sell: crop pre-pledged", "Block 14 B14Q9 == 4", "0/1", "-", "first response only",
  "reason_better_price_c", "Did not sell: better price than MSP", "Block 14 B14Q9 == 5", "0/1", "-", "first response only",
  "b14_present", "Block 14 record exists for this crop x visit", "derived", "0/1", "-", "0 = not administered/merged"
)
write.csv(dict, file.path(RESULTS_DIR, "d8_variable_dictionary.csv"), row.names = FALSE)

cat(sprintf("[OK] d8_crop_frame.rds     : %d rows x %d cols\n", nrow(crop_frame), ncol(crop_frame)))
cat(sprintf("[OK] d8_hh_frame.rds       : %d rows x %d cols\n", nrow(hh_frame), ncol(hh_frame)))
cat(sprintf("[OK] d8_sample_structure.csv, d8_block14_reconciliation.csv, d8_variable_dictionary.csv\n"))

cat("\nSample structure by crop x visit:\n")
print(as.data.frame(sample_structure %>%
  group_by(crop_unit, visit) %>%
  summarise(producers = sum(n_producers), sellers = sum(n_sellers),
            non_sellers = sum(n_non_sellers), .groups = "drop")))
cat("\n==============================================================================\n D8 FRAMES COMPLETE.\n==============================================================================\n")
