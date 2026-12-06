# d12_tests_and_summary.R -- Step 7: tests registry, dashboards, manifest, summary
#
# This script is the multiplicity authority. It:
#   1. Assembles the 8 pre-specified PRIMARY tests (SC vs General):
#        participation (paddy, wheat), Local price gap (paddy, wheat),
#        below-MSP share (paddy, wheat), institutional access (paddy, wheat).
#      Six come from upstream files; the below-MSP and access gap tests are
#      computed here with the same design-based LPM used upstream.
#   2. Imports every other gap/test produced in d6-d11 into one registry,
#      with Holm within family and BH across all as a sensitivity.
#   3. Writes the master contrast matrix, two dashboards, a manifest and an
#      auto-generated summary (every number is read from the CSVs).
#
# Outputs:
#   d12_tests.csv, d12_contrast_matrix.csv, d12_access_dashboard.csv,
#   d12_price_dashboard.csv, d12_output_manifest.csv, d12_summary.md
source("00_conventions.R", echo = FALSE)
suppressPackageStartupMessages(library(survey))
options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = TRUE)

R <- RESULTS_DIR
rd <- function(f) read.csv(file.path(R, f), stringsAsFactors = FALSE)
cf <- readRDS(file.path(R, "d8_crop_frame.rds"))

cat("\n==============================================================================\n")
cat(" D12: TESTS REGISTRY, DASHBOARDS, MANIFEST, SUMMARY\n")
cat("==============================================================================\n")

# ---- shared design helpers --------------------------------------------------
mk_prod <- function() {
  d <- cf %>% filter(produced == 1) %>%
    mutate(hh_w = hh_eff,
           use_Institutional = as.integer(!is.na(channel_grp3) & channel_grp3 == "Institutional"),
           use_Local = as.integer(!is.na(channel_grp3) & channel_grp3 == "Local market"))
  d$strat_id <- strat_id_of(d); d
}
prod <- mk_prod()

# household x crop level (any across visits)
hc <- prod %>%
  group_by(panel_id, crop_unit) %>%
  summarise(caste_cat = dplyr::first(caste_cat), fsu_id = dplyr::first(fsu_id),
            state = dplyr::first(state), stratum = dplyr::first(stratum),
            substratumno = dplyr::first(substratumno), hh_w = dplyr::first(hh_w),
            participation = as.integer(any(sold_any == 1)),
            institutional = as.integer(any(use_Institutional == 1)),
            .groups = "drop") %>%
  mutate(strat_id = strat_id_of(.))

lpm_gap <- function(d, outcome, caste, weight = "hh_w") {
  d <- d %>% mutate(caste_cat = factor(caste_cat, levels = caste_levels)) %>% droplevels()
  if (!"General" %in% levels(d$caste_cat) || sum(d$caste_cat == caste) < 10) return(NULL)
  des <- svydesign(ids = ~fsu_id, strata = ~strat_id, weights = as.formula(paste0("~", weight)),
                   data = d, nest = TRUE)
  mod <- tryCatch(svyglm(as.formula(paste(outcome, "~ caste_cat")), design = des),
                  error = function(e) NULL)
  if (is.null(mod)) return(NULL)
  co <- coef(mod); nm <- paste0("caste_cat", caste)
  if (!nm %in% names(co)) return(NULL)
  v <- setNames(rep(0, length(co)), names(co)); v[nm] <- 1
  ct <- tryCatch(svycontrast(mod, v), error = function(e) NULL)
  if (is.null(ct)) return(NULL)
  dfs <- domain_df(d, caste_cat)
  df_g <- max(1L, min(dfs$df_cell[dfs$caste_cat == caste], dfs$df_cell[dfs$caste_cat == "General"]))
  est <- as.numeric(coef(ct)); se <- as.numeric(SE(ct)); tc <- qt(0.975, df_g)
  tibble(estimate = est, ci_l = est - tc * se, ci_u = est + tc * se,
         p_value = 2 * pt(-abs(est / se), df_g), df = df_g,
         n_caste = sum(d$caste_cat == caste), n_general = sum(d$caste_cat == "General"),
         n_fsu = min(n_distinct(d$fsu_id[d$caste_cat == caste]),
                     n_distinct(d$fsu_id[d$caste_cat == "General"])))
}

# ===========================================================================
# 1. PRIMARY FAMILY (8 pre-specified SC vs General tests)
# ===========================================================================
cat("\n[1] Assembling the primary family ...\n")
part <- rd("d8_participation_gap.csv") %>%
  filter(family == "primary_8", level == "household_x_crop", caste_cat == "SC")
d6 <- rd("d6_gaps.csv")
tr <- rd("d6_triage.csv")

prim_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  pr <- part %>% filter(crop_unit == cr)
  prim_rows[[paste(cr, "part")]] <- tibble(
    test_id = paste(cr, "participation", sep = "_"), family = "primary_8",
    role = "primary", crop_unit = cr, channel_grp3 = "All channels",
    contrast = "SC vs General (primary)", outcome = "participation (pp)",
    estimate = pr$gap_pp, ci_l = pr$gap_ci_l, ci_u = pr$gap_ci_u,
    p_value = pr$p_value, df = pr$df_gap, n = pr$n_caste, n_fsu = NA_integer_,
    fragile = FALSE, source_file = "d8_participation_gap.csv")

  pg <- d6 %>% filter(crop_unit == cr, channel_grp3 == "Local market", caste_cat == "SC")
  prim_rows[[paste(cr, "price")]] <- tibble(
    test_id = paste(cr, "local_price_gap", sep = "_"), family = "primary_8",
    role = "primary", crop_unit = cr, channel_grp3 = "Local market",
    contrast = "SC vs General (primary)", outcome = "unit-value gap (%)",
    estimate = pg$gap_pct, ci_l = pg$gap_ci_l, ci_u = pg$gap_ci_u,
    p_value = pg$p_value, df = pg$df_gap, n = pg$n_txn, n_fsu = pg$n_fsu,
    fragile = tr$fragile[tr$crop_unit == cr & tr$channel_grp3 == "Local market" & tr$caste_cat == "SC"],
    source_file = "d6_gaps.csv")

  sl <- cf %>% filter(sold_any == 1, !is.na(channel_grp3), crop_unit == cr, channel_grp3 == "Local market")
  sl$strat_id <- strat_id_of(sl)
  sl <- sl %>% mutate(below_msp = as.integer(msp_band == "Below MSP"))
  bg <- lpm_gap(sl, "below_msp", "SC", weight = "weight")
  prim_rows[[paste(cr, "below")]] <- tibble(
    test_id = paste(cr, "below_msp", sep = "_"), family = "primary_8",
    role = "primary", crop_unit = cr, channel_grp3 = "Local market",
    contrast = "SC vs General (primary)", outcome = "below-MSP share (pp)",
    estimate = 100 * bg$estimate, ci_l = 100 * bg$ci_l, ci_u = 100 * bg$ci_u,
    p_value = bg$p_value, df = bg$df, n = bg$n_caste, n_fsu = bg$n_fsu,
    fragile = pmin(bg$n_caste, bg$n_general) < 30, source_file = "d12 (computed)")

  ag <- lpm_gap(hc %>% filter(crop_unit == cr), "institutional", "SC")
  prim_rows[[paste(cr, "inst")]] <- tibble(
    test_id = paste(cr, "institutional_access", sep = "_"), family = "primary_8",
    role = "primary", crop_unit = cr, channel_grp3 = "Institutional",
    contrast = "SC vs General (primary)", outcome = "institutional access (pp)",
    estimate = 100 * ag$estimate, ci_l = 100 * ag$ci_l, ci_u = 100 * ag$ci_u,
    p_value = ag$p_value, df = ag$df, n = ag$n_caste, n_fsu = ag$n_fsu,
    fragile = pmin(ag$n_caste, ag$n_general) < 30, source_file = "d12 (computed)")
}
primary <- bind_rows(prim_rows) %>%
  mutate(p_holm_family = p.adjust(p_value, "holm"))

cat("\nPrimary family (SC vs General):\n")
print(as.data.frame(primary %>% select(test_id, outcome, estimate, ci_l, ci_u, p_value, p_holm_family)))

# ===========================================================================
# 2. SECONDARY REGISTRY
# ===========================================================================
cat("\n[2] Assembling secondary families ...\n")
sec_rows <- list()

sec_rows[["part_visit"]] <- part %>% filter(level == "crop_x_visit") %>%
  transmute(test_id = paste(crop_unit, "participation", visit, caste_cat, sep = "_"),
            family = "participation_by_visit", role = role_of(caste_cat),
            crop_unit, channel_grp3 = "All channels", contrast = contrast_label(caste_cat),
            outcome = "participation (pp)", estimate = gap_pp, ci_l = gap_ci_l, ci_u = gap_ci_u,
            p_value, df = df_gap, n = n_caste, n_fsu = NA_integer_, fragile = FALSE,
            source_file = "d8_participation_gap.csv")

sec_rows[["d6"]] <- d6 %>%
  filter(!(channel_grp3 == "Local market" & caste_cat == "SC")) %>%
  transmute(test_id = paste(crop_unit, channel_grp3, caste_cat, "gap", sep = "_"),
            family = "price_within_channel", role = role_of(caste_cat),
            crop_unit, channel_grp3, contrast = contrast_label(caste_cat),
            outcome = "unit-value gap (%)", estimate = gap_pct, ci_l = gap_ci_l, ci_u = gap_ci_u,
            p_value, df = df_gap, n = n_txn, n_fsu, fragile = FALSE,
            source_file = "d6_gaps.csv")

sec_rows[["d6_trim"]] <- rd("d6_gaps_trim.csv") %>%
  transmute(test_id = paste(crop_unit, channel_grp3, caste_cat, "trim", sep = "_"),
            family = "price_trimmed", role = role_of(caste_cat),
            crop_unit, channel_grp3, contrast = contrast_label(caste_cat),
            outcome = "unit-value gap, trimmed (%)", estimate = gap_pct, ci_l = gap_ci_l,
            ci_u = gap_ci_u, p_value, df = df_gap, n = NA_integer_, n_fsu = NA_integer_,
            fragile = FALSE, source_file = "d6_gaps_trim.csv")

wv <- rd("d8_within_village_gap.csv")
sec_rows[["wv_fe"]] <- wv %>% filter(!is.na(fe_p)) %>%
  transmute(test_id = paste(crop_unit, channel_grp3, caste_cat, "fsufe", sep = "_"),
            family = "within_village", role = role_of(caste_cat),
            crop_unit, channel_grp3, contrast = contrast_label(caste_cat),
            outcome = "within-village gap (%)", estimate = fe_gap_pct, ci_l = fe_gap_ci_l,
            ci_u = fe_gap_ci_u, p_value = fe_p, df = fe_n, n = n_caste, n_fsu = n_fsu_caste,
            fragile, source_file = "d8_within_village_gap.csv")
sec_rows[["wv_sign"]] <- wv %>% filter(!is.na(sign_test_p)) %>%
  transmute(test_id = paste(crop_unit, channel_grp3, caste_cat, "signtest", sep = "_"),
            family = "within_village_sign", role = role_of(caste_cat),
            crop_unit, channel_grp3, contrast = contrast_label(caste_cat),
            outcome = "matched-pair sign test", estimate = matched_mean_gap_pct,
            ci_l = NA_real_, ci_u = NA_real_, p_value = sign_test_p, df = n_fsu_matched,
            n = n_caste, n_fsu = n_fsu_matched, fragile, source_file = "d8_within_village_gap.csv")

lg <- rd("d8_lot_gradient.csv")
sec_rows[["lot"]] <- lg %>% filter(!is.na(p_value)) %>%
  transmute(test_id = paste(crop_unit, channel_grp3, "q", lot_q, caste_cat, sep = "_"),
            family = "lot_quintile", role = role_of(caste_cat),
            crop_unit, channel_grp3, contrast = contrast_label(caste_cat),
            outcome = paste0("gap in lot quintile ", lot_q, " (%)"),
            estimate = gap_pct, ci_l = gap_ci_l, ci_u = gap_ci_u, p_value,
            df = df_gap, n = n_caste, n_fsu, fragile, source_file = "d8_lot_gradient.csv")

ls <- rd("d8_lot_gradient_slope.csv")
sec_rows[["slope"]] <- ls %>% filter(!is.na(p_diff)) %>%
  transmute(test_id = paste(crop_unit, channel_grp3, caste_cat, "slope", sep = "_"),
            family = "lot_slope", role = role_of(caste_cat),
            crop_unit, channel_grp3, contrast = contrast_label(caste_cat),
            outcome = "lot-size slope difference", estimate = slope_diff_vs_general,
            ci_l = slope_diff_vs_general - 1.96 * se_diff,
            ci_u = slope_diff_vs_general + 1.96 * se_diff, p_value = p_diff,
            df = NA_real_, n, n_fsu, fragile = n < 30, source_file = "d8_lot_gradient_slope.csv")

np <- rd("d11_nonprice_gap.csv")
sec_rows[["nonprice"]] <- np %>%
  transmute(test_id = paste(crop_unit, channel_grp3, caste_cat, outcome, sep = "_"),
            family = "nonprice", role = role_of(caste_cat),
            crop_unit, channel_grp3, contrast = contrast_label(caste_cat),
            outcome = paste0(outcome, " gap"), estimate = gap, ci_l = gap_ci_l, ci_u = gap_ci_u,
            p_value, df = df_gap, n = n_caste, n_fsu = NA_integer_, fragile = flag_n30,
            source_file = "d11_nonprice_gap.csv")

rs <- rd("d9_rao_scott.csv")
sec_rows[["rao"]] <- rs %>%
  transmute(test_id = paste(crop_unit, visit, table, sep = "_"),
            family = "omnibus", role = "all",
            crop_unit, channel_grp3 = table, contrast = "caste association",
            outcome = "Rao-Scott chi-square", estimate = statistic,
            ci_l = NA_real_, ci_u = NA_real_, p_value, df, n, n_fsu = NA_integer_,
            fragile = FALSE, source_file = "d9_rao_scott.csv")

# pooled participation for ST/OBC (SC is in the primary family)
sec_rows[["part_pool"]] <- part %>%
  filter(level == "household_x_crop", caste_cat != "SC") %>%
  transmute(test_id = paste(crop_unit, "participation", caste_cat, sep = "_"),
            family = "participation_pooled", role = role_of(caste_cat),
            crop_unit, channel_grp3 = "All channels", contrast = contrast_label(caste_cat),
            outcome = "participation (pp)", estimate = gap_pp, ci_l = gap_ci_l, ci_u = gap_ci_u,
            p_value, df = df_gap, n = n_caste, n_fsu = NA_integer_, fragile = FALSE,
            source_file = "d8_participation_gap.csv")

# ST/OBC counterparts of the below-MSP and institutional-access primary outcomes
sec_extra <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  sl <- cf %>% filter(sold_any == 1, !is.na(channel_grp3), crop_unit == cr, channel_grp3 == "Local market")
  sl$strat_id <- strat_id_of(sl)
  sl <- sl %>% mutate(below_msp = as.integer(msp_band == "Below MSP"))
  for (ca in c("ST", "OBC")) {
    bg <- lpm_gap(sl, "below_msp", ca, "weight")
    ag <- lpm_gap(hc %>% filter(crop_unit == cr), "institutional", ca)
    sec_extra[[paste(cr, ca, "below")]] <- tibble(
      test_id = paste(cr, "below_msp", ca, sep = "_"), family = "access_secondary",
      role = role_of(ca), crop_unit = cr, channel_grp3 = "Local market",
      contrast = contrast_label(ca), outcome = "below-MSP share (pp)",
      estimate = 100 * bg$estimate, ci_l = 100 * bg$ci_l, ci_u = 100 * bg$ci_u, p_value = bg$p_value,
      df = bg$df, n = bg$n_caste, n_fsu = bg$n_fsu,
      fragile = pmin(bg$n_caste, bg$n_general) < 30, source_file = "d12 (computed)")
    sec_extra[[paste(cr, ca, "inst")]] <- tibble(
      test_id = paste(cr, "institutional_access", ca, sep = "_"), family = "access_secondary",
      role = role_of(ca), crop_unit = cr, channel_grp3 = "Institutional",
      contrast = contrast_label(ca), outcome = "institutional access (pp)",
      estimate = 100 * ag$estimate, ci_l = 100 * ag$ci_l, ci_u = 100 * ag$ci_u, p_value = ag$p_value,
      df = ag$df, n = ag$n_caste, n_fsu = ag$n_fsu,
      fragile = pmin(ag$n_caste, ag$n_general) < 30, source_file = "d12 (computed)")
  }
}
sec_rows[["extra"]] <- bind_rows(sec_extra)

sec <- bind_rows(sec_rows) %>%
  mutate(p_holm_family = p.adjust(p_value, "holm"))

# ===========================================================================
# 3. COMBINE, BH ACROSS ALL, VERDICTS
# ===========================================================================
registry <- bind_rows(
  primary %>% mutate(p_holm_family = p_holm_family),
  sec %>% mutate(p_holm_family = p_holm_family)
) %>%
  mutate(
    caste_cat = case_when(
      contrast == "SC vs General (primary)"  ~ "SC",
      contrast == "ST vs General (contrast)" ~ "ST",
      contrast == "OBC vs General (second)"  ~ "OBC",
      TRUE ~ "All"
    ),
    p_bh_all = p.adjust(p_value, "BH"),
    # For these outcomes a HIGHER value is a worse outcome, so the sign of the
    # verdict must flip. Price/participation/access/satisfaction: higher better.
    polarity = case_when(
      grepl("below-MSP|problems|lot-size slope", outcome) ~ "higher_is_worse",
      TRUE ~ "higher_is_better"
    ),
    has_ci = !is.na(ci_l) & !is.na(ci_u),
    verdict = case_when(
      has_ci & p_holm_family < 0.05 & polarity == "higher_is_better" & ci_u < 0 ~ "disadvantage (survives Holm)",
      has_ci & p_holm_family < 0.05 & polarity == "higher_is_better" & ci_l > 0 ~ "advantage (survives Holm)",
      has_ci & p_holm_family < 0.05 & polarity == "higher_is_worse" & ci_l > 0 ~ "disadvantage (survives Holm)",
      has_ci & p_holm_family < 0.05 & polarity == "higher_is_worse" & ci_u < 0 ~ "advantage (survives Holm)",
      has_ci & p_value < 0.05 ~ "suggestive (fails Holm)",
      !has_ci & p_holm_family < 0.05 ~ "association (survives Holm)",
      !has_ci & p_value < 0.05 ~ "association (suggestive)",
      TRUE ~ "not distinguishable from zero"
    ),
    verdict = if_else(!is.na(fragile) & fragile, paste0(verdict, " [fragile]"), verdict)
  ) %>%
  arrange(family, crop_unit, channel_grp3, caste_cat, outcome)

write.csv(registry, file.path(R, "d12_tests.csv"), row.names = FALSE)
cat(sprintf("[OK] d12_tests.csv : %d rows\n", nrow(registry)))

# ---- master contrast matrix (rows with a directional estimate) --------------
matrix_out <- registry %>%
  filter(!is.na(estimate)) %>%
  select(family, role, crop_unit, channel_grp3, contrast, outcome, estimate, ci_l, ci_u,
         p_value, p_holm_family, p_bh_all, n, n_fsu, fragile, verdict, source_file)
write.csv(matrix_out, file.path(R, "d12_contrast_matrix.csv"), row.names = FALSE)
cat(sprintf("[OK] d12_contrast_matrix.csv : %d rows\n", nrow(matrix_out)))

# ===========================================================================
# 4. DASHBOARDS
# ===========================================================================
cat("\n[3] Dashboards ...\n")
# access dashboard: one row per crop x caste, household x crop pooled
acc_prof <- hc %>%
  group_by(crop_unit, caste_cat) %>%
  summarise(n_hh = n(), n_fsu = n_distinct(fsu_id), hh_w = sum(hh_w),
            participation = wpct(participation == 1, hh_w),
            institutional = wpct(institutional == 1, hh_w),
            .groups = "drop")
local_prof <- prod %>%
  group_by(crop_unit, caste_cat) %>%
  summarise(local = wpct(use_Local == 1, hh_w), did_not_sell = wpct(sold_any == 0, hh_w),
            aware = wpct(aware_c == 1, hh_w), knows = wpct(knows_c == 1, hh_w),
            sold_msp = wpct(sold_msp_c == 1, hh_w), .groups = "drop")
dep <- rd("d10_single_buyer_dependence.csv") %>%
  select(crop_unit, caste_cat, pct_any_other_disposal)
sat_l <- rd("d11_satisfaction.csv") %>% filter(channel_grp3 == "Local market") %>%
  select(crop_unit, caste_cat, pct_satisfied, problems_index_mean)
access_dash <- local_prof %>%
  left_join(acc_prof, by = c("crop_unit", "caste_cat")) %>%
  left_join(dep, by = c("crop_unit", "caste_cat")) %>%
  left_join(sat_l, by = c("crop_unit", "caste_cat")) %>%
  mutate(role = role_of(caste_cat)) %>%
  select(crop_unit, caste_cat, role, n_hh, n_fsu, participation, did_not_sell, local,
         institutional, aware, knows, sold_msp, pct_any_other_disposal,
         pct_satisfied, problems_index_mean)
write.csv(access_dash, file.path(R, "d12_access_dashboard.csv"), row.names = FALSE)

# price dashboard: crop x channel x caste
pd <- rd("d8_price_distribution.csv") %>%
  filter(caste_cat != "All castes") %>%
  select(crop_unit, channel_grp3, caste_cat, role, n_price, n_fsu, w_mean, w_median, w_p25, w_p75,
         ratio_of_sums, mean_of_ratios, pct_below_msp, med_price_to_msp,
         med_price_to_state_median, pct_bottom_decile, flag_n30, fragile)
wvg <- wv %>% select(crop_unit, channel_grp3, caste_cat, fe_gap_pct, matched_mean_gap_pct,
                    coverage_matched_pct)
slp <- ls %>% select(crop_unit, channel_grp3, caste_cat, slope, slope_diff_vs_general, p_diff)
price_dash <- pd %>%
  left_join(wvg, by = c("crop_unit", "channel_grp3", "caste_cat")) %>%
  left_join(slp, by = c("crop_unit", "channel_grp3", "caste_cat"))
write.csv(price_dash, file.path(R, "d12_price_dashboard.csv"), row.names = FALSE)
cat("[OK] d12_access_dashboard.csv + d12_price_dashboard.csv\n")

# ===========================================================================
# 5. MANIFEST
# ===========================================================================
cat("[4] Manifest ...\n")
manifest_spec <- tribble(
  ~file, ~grain, ~description, ~source_script,
  "d8_crop_frame.rds", "household x crop x visit", "Producer frame incl. non-sellers", "d8_build_frames.R",
  "d8_hh_frame.rds", "household", "Household covariates", "d8_build_frames.R",
  "d8_variable_dictionary.csv", "variable", "Codebook for the extension", "d8_build_frames.R",
  "d8_sample_structure.csv", "crop x visit x caste", "Producers/sellers/non-sellers", "d8_build_frames.R",
  "d8_block14_reconciliation.csv", "crop", "Old vs new Block 14 aggregation", "d8_build_frames.R",
  "d8_seller_reconciliation.csv", "crop x visit", "Frame vs df_final after code-09 exclusion", "d8_build_frames.R",
  "d8_participation.csv", "crop x visit x caste", "Participation and marketed surplus", "d8_participation.R",
  "d8_participation_gap.csv", "crop x visit x contrast", "Participation gaps (pp)", "d8_participation.R",
  "d8_price_distribution.csv", "crop x channel x caste", "Full price distribution, 2 estimands", "d8_price_distribution.R",
  "d8_price_distribution_by_visit.csv", "crop x visit x channel x caste", "Season robustness", "d8_price_distribution.R",
  "d8_price_distribution_trim.csv", "crop x channel x caste", "Trimmed robustness", "d8_price_distribution.R",
  "d8_within_village_gap.csv", "crop x channel x contrast", "FSU-FE and matched-pair gaps", "d8_price_distribution.R",
  "d8_village_price_exposure.csv", "crop x caste", "Own vs faced village price", "d8_price_distribution.R",
  "d8_lot_gradient.csv", "crop x channel x quintile x caste", "Price by lot size", "d8_lot_and_heterogeneity.R",
  "d8_lot_gradient_slope.csv", "crop x channel x caste", "Lot-size slope", "d8_lot_and_heterogeneity.R",
  "d8_gap_by_state.csv", "crop x channel x state x contrast", "State heterogeneity", "d8_lot_and_heterogeneity.R",
  "d8_gap_by_land.csv", "crop x channel x land x contrast", "Land-class heterogeneity", "d8_lot_and_heterogeneity.R",
  "d9_access_by_denominator.csv", "crop x visit x caste x channel x denom", "Conditional vs unconditional access", "d9_access_supply.R",
  "d9_msp_access_ladder.csv", "crop x visit x caste", "Aware -> knows -> sold at MSP", "d9_access_supply.R",
  "d9_msp_skip_reasons.csv", "crop x visit x caste", "Why not sold at MSP", "d9_access_supply.R",
  "d9_access_conditional_supply.csv", "crop x supply status x caste", "Access where procurement exists", "d9_access_supply.R",
  "d9_supply_status_assignments.csv", "crop x supply status x caste", "Status distribution", "d9_access_supply.R",
  "d9_access_supply_sensitivity.csv", "crop x present x caste x cutoff", "Presence-threshold sensitivity", "d9_access_supply.R",
  "d9_access_standardisation.csv", "crop x group x outcome x mix", "Composition vs within-district", "d9_access_supply.R",
  "d9_access_by_subround.csv", "crop x visit x subround x caste", "Timing robustness", "d9_access_supply.R",
  "d9_agency_access.csv", "crop x agency x caste", "Which institution", "d9_access_supply.R",
  "d9_representation.csv", "crop x channel x caste", "Representation ratio", "d9_access_supply.R",
  "d9_rao_scott.csv", "crop x visit", "Design-based independence tests", "d9_access_supply.R",
  "d10_buyer_competition.csv", "crop x fsu", "Buyer-type concentration", "d10_buyer_structure.R",
  "d10_competition_by_caste.csv", "crop x caste", "Who faces thin markets", "d10_buyer_structure.R",
  "d10_within_village_sorting.csv", "crop x fsu x caste x channel", "Same-village sorting", "d10_buyer_structure.R",
  "d10_segregation_index.csv", "crop x contrast", "Duncan D + matched institutional gap", "d10_buyer_structure.R",
  "d10_single_buyer_dependence.csv", "crop x caste", "Major-share dependence", "d10_buyer_structure.R",
  "d11_satisfaction.csv", "crop x channel x caste", "Non-price terms", "d11_nonprice.R",
  "d11_nonprice_gap.csv", "crop x channel x contrast x outcome", "Non-price gaps", "d11_nonprice.R",
  "d11_debt_interlinkage.csv", "crop x channel x caste", "Loan deduction / trader debt", "d11_nonprice.R",
  "d12_tests.csv", "test", "Full tests registry", "d12_tests_and_summary.R",
  "d12_contrast_matrix.csv", "outcome x crop x channel x contrast", "Master contrast table", "d12_tests_and_summary.R",
  "d12_access_dashboard.csv", "crop x caste", "Access profile", "d12_tests_and_summary.R",
  "d12_price_dashboard.csv", "crop x channel x caste", "Price profile", "d12_tests_and_summary.R"
)
manifest <- manifest_spec %>%
  rowwise() %>%
  mutate(
    exists = file.exists(file.path(R, file)),
    rows = if (exists && grepl("\\.csv$", file)) nrow(rd(file)) else if (exists) NA_integer_ else 0L,
    min_cell_n = {
      f <- file.path(R, file); v <- NA_real_
      if (exists && grepl("\\.csv$", file)) {
        x <- rd(file); cand <- intersect(c("n","n_hh","n_txn","n_price","n_producers","n_caste","n_eligible","n_using"), names(x))
        if (length(cand)) v <- suppressWarnings(min(x[[cand[1]]], na.rm = TRUE))
      }
      v
    },
    flag_share = {
      f <- file.path(R, file); v <- NA_real_
      if (exists && grepl("\\.csv$", file)) {
        x <- rd(file); cand <- intersect(c("fragile","flag_n30","flag_fsu30"), names(x))
        if (length(cand)) v <- round(mean(x[[cand[1]]], na.rm = TRUE), 3)
      }
      v
    }
  ) %>% ungroup() %>%
  mutate(min_cell_n = if_else(is.infinite(min_cell_n), NA_real_, min_cell_n))
write.csv(manifest, file.path(R, "d12_output_manifest.csv"), row.names = FALSE)
cat(sprintf("[OK] d12_output_manifest.csv : %d files, %d exist\n", nrow(manifest), sum(manifest$exists)))

# ===========================================================================
# 6. AUTO-GENERATED SUMMARY (no hand-typed numbers)
# ===========================================================================
cat("[5] Summary ...\n")
f1 <- function(x) formatC(x, format = "f", digits = 1)
f2 <- function(x) formatC(x, format = "f", digits = 2)
fp <- function(x) ifelse(!is.na(x) & x < 0.001,
                         formatC(x, format = "e", digits = 2),
                         formatC(x, format = "f", digits = 3))
part_all <- rd("d8_participation_gap.csv") %>% filter(level == "household_x_crop")
gv <- function(fam, cr, ch = NULL, ca = "SC", oc = NULL) {
  x <- registry %>% filter(family == fam, crop_unit == cr, caste_cat == ca)
  if (!is.null(ch)) x <- x %>% filter(channel_grp3 == ch)
  if (!is.null(oc)) x <- x %>% filter(outcome == oc)
  x
}
pad <- function(cr) ifelse(cr == "Paddy/rice", "Paddy", "Wheat")

lines <- c(
  "# D12 summary: market access and realised price by social group",
  "",
  "Groups: SC = primary, ST = contrast, General = reference, OBC = second comparison.",
  "All estimates are descriptive; no causal claim is made.",
  "",
  "## 1. Participation (producer denominator)",
  ""
)
for (cr in c("Paddy/rice", "Wheat")) {
  p <- rd("d8_participation.csv") %>% filter(level == "household_x_crop", crop_unit == cr)
  g <- part_all %>% filter(crop_unit == cr)
  lines <- c(lines, sprintf(
    "- %s: sold-any rate General %s%%, OBC %s%%, SC %s%%, ST %s%%. Gaps vs General: SC %s pp (p %s), ST %s pp (p %s), OBC %s pp (p %s).",
    pad(cr),
    f1(p$pct_sold_any[p$caste_cat == "General"]), f1(p$pct_sold_any[p$caste_cat == "OBC"]),
    f1(p$pct_sold_any[p$caste_cat == "SC"]), f1(p$pct_sold_any[p$caste_cat == "ST"]),
    f1(g$gap_pp[g$caste_cat == "SC"]), fp(g$p_value[g$caste_cat == "SC"]),
    f1(g$gap_pp[g$caste_cat == "ST"]), fp(g$p_value[g$caste_cat == "ST"]),
    f1(g$gap_pp[g$caste_cat == "OBC"]), fp(g$p_value[g$caste_cat == "OBC"])))
}
lines <- c(lines, "", "## 2. Realised price, Local market", "")
for (cr in c("Paddy/rice", "Wheat")) {
  for (ca in c("SC", "ST", "OBC")) {
    g <- d6 %>% filter(crop_unit == cr, channel_grp3 == "Local market", caste_cat == ca)
    v <- wv %>% filter(crop_unit == cr, channel_grp3 == "Local market", caste_cat == ca)
    lines <- c(lines, sprintf(
      "- %s, %s: within-channel gap %s%% [%s, %s], p %s. Same-village (FSU FE) gap %s%% [%s, %s], p %s; matched villages %d.",
      pad(cr), ca, f2(g$gap_pct), f2(g$gap_ci_l), f2(g$gap_ci_u), fp(g$p_value),
      f2(v$fe_gap_pct), f2(v$fe_gap_ci_l), f2(v$fe_gap_ci_u), fp(v$fe_p), v$n_fsu_matched))
  }
}
lines <- c(lines, "", "## 3. MSP margin and access ladder", "")
for (cr in c("Paddy/rice", "Wheat")) {
  l <- rd("d9_msp_access_ladder.csv") %>% filter(crop_unit == cr, visit == ifelse(cr == "Paddy/rice", "1", "2"))
  for (ca in c("SC", "ST", "OBC")) {
    x <- l %>% filter(caste_cat == ca)
    lines <- c(lines, sprintf(
      "- %s, %s: aware %s%%, knows agency %s%%, sold at MSP %s%% (sold | aware %s%%).",
      pad(cr), ca, f1(x$pct_aware), f1(x$pct_knows), f1(x$pct_sold_msp), f1(x$pct_sold_given_aware)))
  }
}
lines <- c(lines, "", "## 4. Access conditional on procurement", "")
s <- rd("d9_access_conditional_supply.csv")
for (cr in c("Paddy/rice", "Wheat")) {
  x <- s %>% filter(crop_unit == cr)
  for (ca in c("SC", "ST", "OBC")) {
    a <- x %>% filter(caste_cat == ca, supply_status == "absent")
    h <- x %>% filter(caste_cat == ca, supply_status == "high")
    lines <- c(lines, sprintf(
      "- %s, %s: institutional access %s%% where procurement absent, %s%% where high (n %d and %d).",
      pad(cr), ca, f1(a$pct_institutional), f1(h$pct_institutional), a$n, h$n))
  }
}
lines <- c(lines, "", "## 5. Composition vs within-district", "")
st <- rd("d9_access_standardisation.csv") %>% filter(mix_level == "district")
for (cr in c("Paddy/rice", "Wheat")) for (oc in c("participation", "institutional")) for (ca in c("SC", "ST")) {
  x <- st %>% filter(crop_unit == cr, outcome == oc, group == ca)
  lines <- c(lines, sprintf(
    "- %s, %s, %s: total %s pp = composition %s pp + within-district %s pp.",
    pad(cr), ca, oc, f1(x$total_pp), f1(x$composition_pp), f1(x$within_pp)))
}
lines <- c(lines, "", "## 6. Non-price terms, Local market", "")
npx <- np %>% filter(channel_grp3 == "Local market", outcome == "is_satisfied")
for (cr in c("Paddy/rice", "Wheat")) for (ca in c("SC", "ST", "OBC")) {
  x <- npx %>% filter(crop_unit == cr, caste_cat == ca)
  if (nrow(x) == 0) next
  lines <- c(lines, sprintf("- %s, %s: satisfaction gap %s pp (p %s, Holm %s).",
                            pad(cr), ca, f1(100 * x$gap), fp(x$p_value), fp(x$p_holm_crop)))
}
lines <- c(lines, "", "## 7. Within-village segregation and matched institutional shares", "")
sg <- rd("d10_segregation_index.csv")
for (i in seq_len(nrow(sg))) {
  lines <- c(lines, sprintf("- %s, %s: Duncan D %s [%s, %s]; matched institutional share gap %s pp [%s, %s].",
                            pad(sg$crop_unit[i]), sg$caste_cat[i], f2(sg$duncan_D[i]), f2(sg$D_ci_l[i]),
                            f2(sg$D_ci_u[i]), f1(100 * sg$inst_gap_matched[i]),
                            f1(100 * sg$inst_gap_ci_l[i]), f1(100 * sg$inst_gap_ci_u[i])))
}
lines <- c(lines, "", "## 8. What is not identified", "",
  "- No distance-to-market: Schedule 0.0 Block 7 is not in the data release, so supply is realised procurement presence, not exogenous access.",
  "- Major disposal only: channel refers to the agency receiving the major share; other disposals are clubbed.",
  "- Prices are gross unit values, not quality-adjusted.",
  "- Agency codes are broad buyer types; HHI is buyer-type concentration.",
  "- Within-village comparisons condition on both groups selling in the same village; coverage is reported in d8_within_village_gap.csv.",
  "- Descriptive decompositions are accounting identities, not causal identification.")
writeLines(lines, file.path(R, "d12_summary.md"))
cat("[OK] d12_summary.md\n")

cat("\n==============================================================================\n D12 COMPLETE.\n==============================================================================\n")
