# d9_access_supply.R -- Step 4: access ladder and supply-conditional access
#
# The access story has four layers:
#   1. Access by denominator: unconditional (all producers, non-sellers count as
#      0) versus conditional (sellers only).
#   2. The MSP ladder: aware -> knows the agency -> sold to it, crop-specific.
#   3. Supply-conditional access: is institutional access low where procurement
#      is absent (geography) or low even where it exists (exclusion)? Supply is
#      measured as realised district procurement, leaving the household's own
#      FSU out. Distance to market (Schedule 0.0 Block 7) is not in the release.
#   4. Standardisation: how much of a group's access gap is district
#      composition versus within-district difference.
#
# Outputs:
#   d9_access_by_denominator.csv
#   d9_msp_access_ladder.csv
#   d9_msp_skip_reasons.csv
#   d9_access_conditional_supply.csv
#   d9_access_supply_sensitivity.csv
#   d9_access_standardisation.csv
#   d9_access_by_subround.csv
#   d9_agency_access.csv
#   d9_representation.csv
#   d9_rao_scott.csv
source("00_conventions.R", echo = FALSE)
suppressPackageStartupMessages(library(survey))
options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = TRUE)

cf <- readRDS(file.path(RESULTS_DIR, "d8_crop_frame.rds"))
prod <- cf %>% filter(produced == 1) %>%
  mutate(
    hh_w = hh_eff,
    use_Local = as.integer(!is.na(channel_grp3) & channel_grp3 == "Local market"),
    use_Formal = as.integer(!is.na(channel_grp3) & channel_grp3 == "Formal market"),
    use_Institutional = as.integer(!is.na(channel_grp3) & channel_grp3 == "Institutional"),
    use_Other09 = as.integer(!is.na(agency_raw) & agency_raw == 9),
    use_None = as.integer(sold_any == 0),
    channel_access = factor(case_when(
      sold_any == 0 ~ "Did not sell",
      agency_raw == 9 ~ "Other (code 09)",
      TRUE ~ as.character(channel_grp3)
    ), levels = c(CHANNEL_GRP3_LEVELS, "Other (code 09)", "Did not sell"))
  ) %>%
  mutate(strat_id = strat_id_of(.))

cat("\n==============================================================================\n")
cat(" D9: ACCESS LADDER AND SUPPLY-CONDITIONAL ACCESS\n")
cat("==============================================================================\n")

# ---- generic weighted proportion with PSU-based CI --------------------------
prop_ci <- function(d, var, by) {
  des <- svydesign(ids = ~fsu_id, strata = ~strat_id, weights = ~hh_w, data = d, nest = TRUE)
  m <- svyby(as.formula(paste0("~", var)), as.formula(paste0("~", by)), des,
             svymean, na.rm = TRUE, vartype = "se")
  mdf <- as.data.frame(m); names(mdf)[2] <- "pct"
  mdf$pct <- 100 * mdf$pct; mdf$se <- 100 * mdf$se
  cnt <- d %>% count(!!sym(by)) %>% rename(n_hh = n)
  mdf %>% left_join(cnt, by = by) %>%
    left_join(domain_df(d, !!sym(by)), by = by) %>%
    mutate(tcrit = qt(0.975, df_cell), ci_l = pct - tcrit * se, ci_u = pct + tcrit * se)
}
safe_prop <- function(...) tryCatch(prop_ci(...), error = function(e) NULL)

# ===========================================================================
# 1. Access by denominator
# ===========================================================================
cat("\n[1] Access by denominator (producers vs sellers) ...\n")
acc_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) for (v in c("1", "2")) {
  d <- prod %>% filter(crop_unit == cr, visit == v)
  if (nrow(d) == 0) next
  for (ch in c("use_Local", "use_Formal", "use_Institutional", "use_Other09", "use_None")) {
    r <- safe_prop(d, ch, "caste_cat")
    if (!is.null(r)) acc_rows[[paste(cr, v, ch, "prod")]] <- r %>%
      mutate(crop_unit = cr, visit = v, channel = sub("use_", "", ch),
             denominator = "producers")
  }
  ds <- d %>% filter(sold_any == 1)
  for (ch in c("use_Local", "use_Formal", "use_Institutional", "use_Other09")) {
    r <- safe_prop(ds, ch, "caste_cat")
    if (!is.null(r)) acc_rows[[paste(cr, v, ch, "sell")]] <- r %>%
      mutate(crop_unit = cr, visit = v, channel = sub("use_", "", ch),
             denominator = "sellers")
  }
}
acc <- bind_rows(acc_rows) %>%
  mutate(role = role_of(caste_cat),
         flag_n30 = n_hh < 30, flag_fsu30 = n_fsu < 30,
         fragile = flag_n30 | flag_fsu30 | df_cell < 30) %>%
  select(crop_unit, visit, caste_cat, role, denominator, channel, n_hh, n_fsu, n_str, df_cell,
         pct, se, ci_l, ci_u, flag_n30, flag_fsu30, fragile)
write.csv(acc, file.path(RESULTS_DIR, "d9_access_by_denominator.csv"), row.names = FALSE)
cat(sprintf("[OK] d9_access_by_denominator.csv : %d rows\n", nrow(acc)))

# ===========================================================================
# 2. MSP access ladder (crop-specific Block 14)
# ===========================================================================
cat("\n[2] MSP access ladder ...\n")
ladder_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) for (v in c("1", "2")) {
  d <- prod %>% filter(crop_unit == cr, visit == v)
  if (nrow(d) == 0) next
  for (ca in caste_levels) {
    dc <- d %>% filter(caste_cat == ca)
    n <- nrow(dc)
    if (n == 0) next
    pr <- function(x, den) {
      ok <- !is.na(x) & !is.na(den) & den > 0 & dc$hh_w > 0
      if (sum(ok) == 0) NA_real_ else 100 * weighted.mean(x[ok], dc$hh_w[ok])
    }
    ladder_rows[[paste(cr, v, ca)]] <- tibble(
      crop_unit = cr, visit = v, caste_cat = ca, role = role_of(ca),
      n_producers = n, n_fsu = n_distinct(dc$fsu_id),
      pct_aware = pr(as.integer(dc$aware_c == 1), rep(1, n)),
      pct_knows = pr(as.integer(dc$knows_c == 1), rep(1, n)),
      pct_sold_msp = pr(as.integer(dc$sold_msp_c == 1), rep(1, n)),
      pct_knows_given_aware = pr(as.integer(dc$knows_c == 1), as.integer(dc$aware_c == 1)),
      pct_sold_given_knows = pr(as.integer(dc$sold_msp_c == 1), as.integer(dc$knows_c == 1)),
      pct_sold_given_aware = pr(as.integer(dc$sold_msp_c == 1), as.integer(dc$aware_c == 1)),
      n_aware = sum(dc$aware_c == 1, na.rm = TRUE),
      n_knows = sum(dc$knows_c == 1, na.rm = TRUE)
    )
  }
}
ladder <- bind_rows(ladder_rows) %>%
  mutate(flag_n30 = n_producers < 30, flag_fsu30 = n_fsu < 30,
         fragile = flag_n30 | flag_fsu30)
write.csv(ladder, file.path(RESULTS_DIR, "d9_msp_access_ladder.csv"), row.names = FALSE)
cat(sprintf("[OK] d9_msp_access_ladder.csv : %d rows\n", nrow(ladder)))

# ===========================================================================
# 3. MSP skip reasons (among producers where col 6 == 9 / a reason exists)
# ===========================================================================
cat("\n[3] MSP skip reasons ...\n")
reasons <- prod %>%
  filter(!is.na(reason_other_c) | !is.na(reason_no_agency_c)) %>%
  group_by(crop_unit, visit, caste_cat) %>%
  summarise(
    n_eligible = n(),
    pct_no_agency = wpct(reason_no_agency_c == 1, hh_w),
    pct_no_purchaser = wpct(reason_no_purchaser_c == 1, hh_w),
    pct_poor_quality = wpct(reason_poor_quality_c == 1, hh_w),
    pct_prepledged = wpct(reason_prepledged_c == 1, hh_w),
    pct_better_price = wpct(reason_better_price_c == 1, hh_w),
    pct_other = wpct(reason_other_c == 1, hh_w),
    .groups = "drop"
  ) %>%
  mutate(role = role_of(caste_cat), flag_n30 = n_eligible < 30)
write.csv(reasons, file.path(RESULTS_DIR, "d9_msp_skip_reasons.csv"), row.names = FALSE)
cat(sprintf("[OK] d9_msp_skip_reasons.csv : %d rows\n", nrow(reasons)))

# ===========================================================================
# 4. Supply-conditional access
# ===========================================================================
cat("\n[4] Supply-conditional access ...\n")
sel <- cf %>% filter(sold_any == 1, !is.na(channel_grp3))
sel$strat_id <- strat_id_of(sel)
inst <- sel %>%
  mutate(is_inst = as.integer(channel_grp3 == "Institutional"), qty_inst = qty_major * is_inst)
dist_tot <- inst %>% group_by(crop_unit, state_district) %>%
  summarise(D = sum(qty_major), I = sum(qty_inst), .groups = "drop")
fsu_tot <- inst %>% group_by(crop_unit, state_district, fsu_id) %>%
  summarise(d = sum(qty_major), i = sum(qty_inst), .groups = "drop")
loo <- fsu_tot %>%
  left_join(dist_tot, by = c("crop_unit", "state_district")) %>%
  mutate(share_loo = if_else(D - d > 0, (I - i) / (D - d), NA_real_),
         single_fsu = (D - d) <= 0)
dist_share <- dist_tot %>% mutate(share_dist = if_else(D > 0, I / D, 0))

prod_supply <- prod %>%
  left_join(loo %>% select(crop_unit, state_district, fsu_id, share_loo, single_fsu),
            by = c("crop_unit", "state_district", "fsu_id")) %>%
  left_join(dist_share %>% select(crop_unit, state_district, share_dist),
            by = c("crop_unit", "state_district")) %>%
  mutate(share_supply = coalesce(share_loo, share_dist),
         single_fsu = coalesce(single_fsu, FALSE))

supply_med <- prod_supply %>%
  filter(share_supply > 0) %>%
  group_by(crop_unit) %>%
  summarise(med_pos = median(share_supply), .groups = "drop")

main_cut <- 0.005
supply_cond <- prod_supply %>%
  left_join(supply_med, by = "crop_unit") %>%
  mutate(supply_status = case_when(
    is.na(share_dist) ~ "no_district_match",
    single_fsu ~ "single_fsu_district",
    share_dist <= main_cut ~ "absent",
    share_loo == 0 ~ "only_own_fsu",
    share_supply <= med_pos ~ "low",
    TRUE ~ "high"
  ))

supply_rows <- supply_cond %>%
  group_by(crop_unit, supply_status, caste_cat) %>%
  summarise(
    n = n(), n_fsu = n_distinct(fsu_id), n_district = n_distinct(state_district),
    pct_institutional = wpct(use_Institutional == 1, hh_w),
    pct_formal = wpct(use_Formal == 1, hh_w),
    pct_local = wpct(use_Local == 1, hh_w),
    pct_did_not_sell = wpct(use_None == 1, hh_w),
    pct_aware = wpct(aware_c == 1, hh_w),
    pct_knows = wpct(knows_c == 1, hh_w),
    pct_sold_msp = wpct(sold_msp_c == 1, hh_w),
    .groups = "drop"
  ) %>%
  mutate(role = role_of(caste_cat), flag_n30 = n < 30, flag_fsu30 = n_fsu < 30)
supply_status_tab <- supply_cond %>%
  count(crop_unit, supply_status, caste_cat) %>%
  group_by(crop_unit, caste_cat) %>% mutate(pct = 100 * n / sum(n)) %>% ungroup()
write.csv(supply_status_tab, file.path(RESULTS_DIR, "d9_supply_status_assignments.csv"), row.names = FALSE)

# sensitivity to the presence cutoff
sens_rows <- list()
for (cut in c(0, 0.005, 0.01, 0.05)) {
  tmp <- prod_supply %>%
    mutate(present = as.integer(!is.na(share_supply) & share_supply > cut)) %>%
    group_by(crop_unit, present, caste_cat) %>%
    summarise(n = n(), n_fsu = n_distinct(fsu_id),
              pct_institutional = wpct(use_Institutional == 1, hh_w),
              pct_did_not_sell = wpct(use_None == 1, hh_w),
              .groups = "drop") %>%
    mutate(cutoff = cut, role = role_of(caste_cat))
  sens_rows[[as.character(cut)]] <- tmp
}
supply_sens <- bind_rows(sens_rows)
write.csv(supply_sens, file.path(RESULTS_DIR, "d9_access_supply_sensitivity.csv"), row.names = FALSE)
cat(sprintf("[OK] d9_supply_status_assignments.csv + d9_access_supply_sensitivity.csv\n"))

# main table: caste x supply status, institutional access + ladder
supply_main <- supply_rows %>%
  select(crop_unit, supply_status, caste_cat, role, n, n_fsu, n_district,
         pct_institutional, pct_formal, pct_local, pct_did_not_sell,
         pct_aware, pct_knows, pct_sold_msp, flag_n30, flag_fsu30)
write.csv(supply_main, file.path(RESULTS_DIR, "d9_access_conditional_supply.csv"), row.names = FALSE)

# ===========================================================================
# 5. Direct standardisation: district composition vs within-district
# ===========================================================================
cat("\n[5] Direct standardisation (district mix) ...\n")
hc <- prod %>%
  group_by(panel_id, crop_unit) %>%
  summarise(
    caste_cat = dplyr::first(caste_cat),
    state = dplyr::first(state), district = dplyr::first(district),
    state_district = dplyr::first(state_district),
    hh_w = dplyr::first(hh_w),
    participation = as.integer(any(sold_any == 1)),
    institutional = as.integer(any(use_Institutional == 1)),
    formal = as.integer(any(use_Formal == 1)),
    aware = as.integer(any(aware_c == 1, na.rm = TRUE)),
    knows = as.integer(any(knows_c == 1, na.rm = TRUE)),
    sold_msp = as.integer(any(sold_msp_c == 1, na.rm = TRUE)),
    .groups = "drop"
  )

standardise <- function(d, outcome, group, ref = "General", mix_level = "district") {
  d <- d %>% mutate(mix_var = if (mix_level == "district") state_district else state)
  dm <- d %>%
    group_by(mix_var, caste_cat) %>%
    summarise(w = sum(hh_w), y = weighted.mean(.data[[outcome]], hh_w), .groups = "drop")
  wg <- dm %>% filter(caste_cat == group) %>% mutate(omega = w / sum(w))
  wr <- dm %>% filter(caste_cat == ref)
  raw_g <- sum(wg$omega * wg$y)
  raw_r <- sum(wr$w * wr$y) / sum(wr$w)
  mix <- wg %>% select(mix_var, omega) %>% left_join(wr %>% select(mix_var, y_ref = y), by = "mix_var")
  ref_mix <- sum(mix$omega * coalesce(mix$y_ref, 0))
  tibble(outcome = outcome, group = group, reference = ref, mix_level = mix_level,
         crop_unit = d$crop_unit[1],
         raw_group = 100 * raw_g, raw_reference = 100 * raw_r,
         reference_at_group_mix = 100 * ref_mix,
         composition_pp = 100 * (ref_mix - raw_r),
         within_pp = 100 * (raw_g - ref_mix),
         total_pp = 100 * (raw_g - raw_r),
         n_districts_group = sum(wg$w > 0),
         n_districts_ref = nrow(wr),
         n_districts_ref_missing = sum(is.na(mix$y_ref)),
         share_weight_ref_missing = sum(mix$omega[is.na(mix$y_ref)]))
}

std_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  d <- hc %>% filter(crop_unit == cr)
  for (oc in c("participation", "institutional", "formal", "aware", "knows", "sold_msp")) {
    for (g in c("SC", "ST", "OBC")) {
      std_rows[[paste(cr, oc, g)]] <- standardise(d, oc, g, mix_level = "district")
      std_rows[[paste(cr, oc, g, "state")]] <- standardise(d, oc, g, mix_level = "state")
    }
  }
}
std <- bind_rows(std_rows) %>%
  mutate(role = role_of(group),
         family = if_else(outcome == "participation", "primary_8", "secondary"))
write.csv(std, file.path(RESULTS_DIR, "d9_access_standardisation.csv"), row.names = FALSE)
cat(sprintf("[OK] d9_access_standardisation.csv : %d rows\n", nrow(std)))

# ===========================================================================
# 6. Sub-round robustness
# ===========================================================================
cat("\n[6] By sub-round ...\n")
sub_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) for (v in c("1", "2")) for (sr in c("1", "2")) for (ca in caste_levels) {
  d <- prod %>% filter(crop_unit == cr, visit == v, subround == sr, caste_cat == ca)
  if (nrow(d) < 5) next
  sub_rows[[paste(cr, v, sr, ca)]] <- tibble(
    crop_unit = cr, visit = v, subround = sr, caste_cat = ca, role = role_of(ca),
    n = nrow(d), n_fsu = n_distinct(d$fsu_id),
    pct_local = wpct(d$use_Local == 1, d$hh_w),
    pct_formal = wpct(d$use_Formal == 1, d$hh_w),
    pct_institutional = wpct(d$use_Institutional == 1, d$hh_w),
    pct_did_not_sell = wpct(d$use_None == 1, d$hh_w),
    pct_aware = wpct(d$aware_c == 1, d$hh_w),
    pct_sold_msp = wpct(d$sold_msp_c == 1, d$hh_w))
}
subround <- bind_rows(sub_rows) %>% mutate(flag_n30 = n < 30, flag_fsu30 = n_fsu < 30)
write.csv(subround, file.path(RESULTS_DIR, "d9_access_by_subround.csv"), row.names = FALSE)
cat(sprintf("[OK] d9_access_by_subround.csv : %d rows\n", nrow(subround)))

# ===========================================================================
# 7. Agency-level access (which institution?)
# ===========================================================================
cat("\n[7] Agency-level access ...\n")
agency <- prod %>%
  group_by(crop_unit, agency_code, caste_cat) %>%
  summarise(n_using = n(), qty_using = sum(qty_major, na.rm = TRUE),
            hh_w_using = sum(hh_w, na.rm = TRUE), .groups = "drop") %>%
  right_join(expand.grid(crop_unit = c("Paddy/rice", "Wheat"),
                         agency_code = 1:8, caste_cat = factor(caste_levels, levels = caste_levels),
                         stringsAsFactors = FALSE) %>%
               mutate(caste_cat = factor(caste_cat, levels = caste_levels)),
             by = c("crop_unit", "agency_code", "caste_cat")) %>%
  mutate(across(c(n_using, qty_using, hh_w_using), ~ coalesce(.x, 0))) %>%
  group_by(crop_unit, caste_cat) %>%
  mutate(total_hh_w = sum(hh_w_using),
         agency_label = unname(AGENCY_LABELS[as.character(agency_code)]),
         pct_hh = 100 * hh_w_using / total_hh_w) %>%
  ungroup() %>%
  group_by(crop_unit, agency_code) %>%
  mutate(share_of_agency_qty = 100 * qty_using / sum(qty_using)) %>%
  ungroup() %>%
  mutate(role = role_of(caste_cat), flag_n30 = n_using < 30)
write.csv(agency, file.path(RESULTS_DIR, "d9_agency_access.csv"), row.names = FALSE)
cat(sprintf("[OK] d9_agency_access.csv : %d rows\n", nrow(agency)))

# ===========================================================================
# 8. Representation ratio (share of channel quantity / share of crop quantity)
# ===========================================================================
cat("\n[8] Representation ratios ...\n")
rep_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  dcr <- sel %>% filter(crop_unit == cr)
  des <- svydesign(ids = ~fsu_id, strata = ~strat_id, weights = ~weight, data = dcr, nest = TRUE)
  for (ch in CHANNEL_GRP3_LEVELS) for (ca in caste_levels) {
    d <- dcr %>% filter(channel_grp3 == ch, caste_cat == ca)
    if (nrow(d) < 10) next
    # caste share OF channel quantity (denominator = channel quantity)
    r <- tryCatch(svyratio(~I(caste_cat == ca), ~ qty_major, des,
                          subset = channel_grp3 == ch, vartype = "se"),
                  error = function(e) NULL)
    if (is.null(r)) next
    dcrop <- dcr %>% filter(caste_cat == ca)
    share_crop <- sum(dcrop$qty_major * dcrop$weight, na.rm = TRUE) /
      sum(dcr$qty_major * dcr$weight, na.rm = TRUE)
    est <- as.numeric(coef(r)); se <- as.numeric(SE(r))
    rep_rows[[paste(cr, ch, ca)]] <- tibble(
      crop_unit = cr, channel_grp3 = ch, caste_cat = ca, role = role_of(ca),
      share_channel_qty = 100 * est, se_share = 100 * se,
      share_crop_qty = 100 * share_crop,
      representation_ratio = est / share_crop,
      n = nrow(d), n_fsu = n_distinct(d$fsu_id))
  }
}
rep_out <- bind_rows(rep_rows) %>%
  mutate(flag_n30 = n < 30, flag_fsu30 = n_fsu < 30)
write.csv(rep_out, file.path(RESULTS_DIR, "d9_representation.csv"), row.names = FALSE)
cat(sprintf("[OK] d9_representation.csv : %d rows\n", nrow(rep_out)))

# ===========================================================================
# 9. Rao-Scott tests of independence
# ===========================================================================
cat("\n[9] Rao-Scott tests ...\n")
rs_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) for (v in c("1", "2")) {
  d <- prod %>% filter(crop_unit == cr, visit == v)
  if (nrow(d) < 30) next
  des <- svydesign(ids = ~fsu_id, strata = ~strat_id, weights = ~hh_w, data = d, nest = TRUE)
  t1 <- tryCatch(svychisq(~ caste_cat + channel_access, des, statistic = "Chisq"), error = function(e) NULL)
  if (!is.null(t1)) rs_rows[[paste(cr, v, "access")]] <- tibble(
    crop_unit = cr, visit = v, table = "caste x channel_access (producers)",
    statistic = as.numeric(t1$statistic), df = as.numeric(t1$parameter),
    p_value = as.numeric(t1$p.value), design_effect = if (is.null(t1$deff)) NA_real_ else as.numeric(t1$deff)[1],
    n = nrow(d))
  ds <- d %>% filter(sold_any == 1, agency_raw %in% 1:8) %>% mutate(agency_f = factor(agency_raw))
  if (nrow(ds) > 30) {
    des2 <- svydesign(ids = ~fsu_id, strata = ~strat_id, weights = ~hh_w, data = ds, nest = TRUE)
    t2 <- tryCatch(svychisq(~ caste_cat + agency_f, des2, statistic = "Chisq"), error = function(e) NULL)
    if (!is.null(t2)) rs_rows[[paste(cr, v, "agency")]] <- tibble(
      crop_unit = cr, visit = v, table = "caste x agency_code (sellers)",
      statistic = as.numeric(t2$statistic), df = as.numeric(t2$parameter),
      p_value = as.numeric(t2$p.value), design_effect = if (is.null(t2$deff)) NA_real_ else as.numeric(t2$deff)[1],
      n = nrow(ds))
  }
}
rs <- bind_rows(rs_rows)
write.csv(rs, file.path(RESULTS_DIR, "d9_rao_scott.csv"), row.names = FALSE)
cat(sprintf("[OK] d9_rao_scott.csv : %d rows\n", nrow(rs)))

cat("\nAccess by caste, producer denominator, pooled paddy (Local/Formal/Inst/None):\n")
print(as.data.frame(acc %>% filter(crop_unit == "Paddy/rice", visit == "1", denominator == "producers") %>%
  select(caste_cat, channel, pct, ci_l, ci_u) %>% tidyr::pivot_wider(names_from = channel, values_from = c(pct, ci_l, ci_u))))
cat("\nInstitutional access by supply status (paddy):\n")
print(as.data.frame(supply_main %>% filter(crop_unit == "Paddy/rice") %>%
  select(supply_status, caste_cat, n, pct_institutional, pct_did_not_sell, pct_aware)))
cat("\nStandardisation, participation (district mix):\n")
print(as.data.frame(std %>% filter(outcome == "participation", mix_level == "district") %>%
  select(crop_unit, group, raw_group, raw_reference, reference_at_group_mix, composition_pp, within_pp, total_pp)))
cat("\nStandardisation, institutional access (district mix):\n")
print(as.data.frame(std %>% filter(outcome == "institutional", mix_level == "district") %>%
  select(crop_unit, group, raw_group, raw_reference, reference_at_group_mix, composition_pp, within_pp, total_pp)))
cat("\n==============================================================================\n D9 ACCESS SUPPLY COMPLETE.\n==============================================================================\n")
