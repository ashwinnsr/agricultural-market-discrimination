# d10_buyer_structure.R -- Step 5: buyer structure and within-village sorting
#
# Does a group sell into thinner buyer markets, or use different channels than
# its neighbours in the same village?
#
# Caveat: agency codes are 8 broad buyer TYPES, so HHI is buyer-type
# concentration, not firm concentration.
#
# Outputs:
#   d10_buyer_competition.csv      crop x fsu
#   d10_competition_by_caste.csv   crop x caste
#   d10_within_village_sorting.csv crop x fsu x caste x channel
#   d10_segregation_index.csv      crop x contrast (Duncan D + matched institutional shares)
#   d10_single_buyer_dependence.csv crop x caste
source("00_conventions.R", echo = FALSE)

cf <- readRDS(file.path(RESULTS_DIR, "d8_crop_frame.rds"))
sel <- cf %>% filter(sold_any == 1, !is.na(channel_grp3), agency_raw %in% 1:8)
sel$strat_id <- strat_id_of(sel)

cat("\n==============================================================================\n")
cat(" D10: BUYER STRUCTURE AND WITHIN-VILLAGE SORTING\n")
cat("==============================================================================\n")

# ===========================================================================
# 1. FSU-level buyer competition
# ===========================================================================
cat("\n[1] FSU buyer-type competition ...\n")
fsu_comp <- sel %>%
  group_by(crop_unit, fsu_id, state_district) %>%
  summarise(
    n_sellers = n(), n_hh = n_distinct(panel_id),
    n_agency_types = n_distinct(agency_raw),
    hhi_agency_qty = { t <- tapply(qty_major, agency_raw, sum); sum((t / sum(t))^2) },
    hhi_agency_txn = sum((as.numeric(table(agency_raw)) / n())^2),
    top_agency_share = {
      t <- tapply(qty_major, agency_raw, sum); max(t) / sum(t)
    },
    fsu_has_institutional = as.integer(any(channel_grp3 == "Institutional")),
    fsu_has_formal = as.integer(any(channel_grp3 == "Formal market")),
    fsu_has_local = as.integer(any(channel_grp3 == "Local market")),
    .groups = "drop"
  ) %>%
  mutate(hhi_agency_qty = pmin(hhi_agency_qty, 1))
write.csv(fsu_comp, file.path(RESULTS_DIR, "d10_buyer_competition.csv"), row.names = FALSE)
cat(sprintf("[OK] d10_buyer_competition.csv : %d rows\n", nrow(fsu_comp)))

# ===========================================================================
# 2. Competition faced, by caste
# ===========================================================================
cat("[2] Competition by caste ...\n")
seller_comp <- sel %>% left_join(fsu_comp, by = c("crop_unit", "fsu_id", "state_district"))
comp_caste <- seller_comp %>%
  group_by(crop_unit, caste_cat) %>%
  summarise(
    n = n(), n_fsu = n_distinct(fsu_id),
    w_mean_agency_types = wmean(n_agency_types, weight),
    w_mean_hhi = wmean(hhi_agency_qty, weight),
    pct_single_agency_fsu = wpct(n_agency_types == 1, weight),
    pct_fsu_with_institutional = wpct(fsu_has_institutional == 1, weight),
    pct_fsu_with_formal = wpct(fsu_has_formal == 1, weight),
    pct_fsu_with_local = wpct(fsu_has_local == 1, weight),
    .groups = "drop"
  ) %>%
  mutate(role = role_of(caste_cat), flag_n30 = n < 30, flag_fsu30 = n_fsu < 30)
write.csv(comp_caste, file.path(RESULTS_DIR, "d10_competition_by_caste.csv"), row.names = FALSE)
cat(sprintf("[OK] d10_competition_by_caste.csv : %d rows\n", nrow(comp_caste)))

# ===========================================================================
# 3. Within-village sorting raw cells
# ===========================================================================
cat("[3] Within-village sorting cells ...\n")
sorting <- sel %>%
  group_by(crop_unit, fsu_id, caste_cat, channel_grp3) %>%
  summarise(n_hh = n_distinct(panel_id), qty = sum(qty_major), .groups = "drop") %>%
  group_by(crop_unit, fsu_id, caste_cat) %>%
  mutate(qty_share_of_caste = qty / sum(qty),
         hh_share_of_caste = n_hh / sum(n_hh)) %>%
  ungroup() %>%
  mutate(role = role_of(caste_cat))
write.csv(sorting, file.path(RESULTS_DIR, "d10_within_village_sorting.csv"), row.names = FALSE)
cat(sprintf("[OK] d10_within_village_sorting.csv : %d rows\n", nrow(sorting)))

# ===========================================================================
# 4. Segregation index (Duncan D) + matched institutional shares
# ===========================================================================
cat("[4] Segregation index ...\n")
fsu_D <- function(d, caste) {
  # d: one FSU x crop; returns D for caste vs General and matched institutional shares
  ca <- d %>% filter(caste_cat == caste)
  ge <- d %>% filter(caste_cat == "General")
  if (nrow(ca) == 0 || nrow(ge) == 0) return(NULL)
  ca_s <- ca %>% group_by(channel_grp3) %>% summarise(q = sum(qty_major), .groups = "drop") %>%
    mutate(s = q / sum(q))
  ge_s <- ge %>% group_by(channel_grp3) %>% summarise(q = sum(qty_major), .groups = "drop") %>%
    mutate(s = q / sum(q))
  chs <- union(ca_s$channel_grp3, ge_s$channel_grp3)
  sa <- setNames(ca_s$s[match(chs, ca_s$channel_grp3)], chs); sa[is.na(sa)] <- 0
  sg <- setNames(ge_s$s[match(chs, ge_s$channel_grp3)], chs); sg[is.na(sg)] <- 0
  tibble(crop_unit = d$crop_unit[1], fsu_id = d$fsu_id[1],
         caste = caste, n_caste = nrow(ca), n_general = nrow(ge),
         D_fsu = 0.5 * sum(abs(sa - sg)),
         inst_caste = { z <- ca_s$s[ca_s$channel_grp3 == "Institutional"]; if (length(z) == 0) 0 else z },
         inst_general = { z <- ge_s$s[ge_s$channel_grp3 == "Institutional"]; if (length(z) == 0) 0 else z })
}
fsu_cells <- sel %>%
  group_by(crop_unit, fsu_id) %>%
  group_modify(~ {
    out <- bind_rows(lapply(c("SC", "ST", "OBC"), function(ca) fsu_D(.x, ca)))
    if (is.null(out) || nrow(out) == 0) tibble() else out
  }) %>%
  ungroup()

seg_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) for (ca in c("SC", "ST", "OBC")) {
  d <- fsu_cells %>% filter(crop_unit == cr, caste == ca)
  if (nrow(d) < 10) next
  w <- d$n_caste + d$n_general
  D <- weighted.mean(d$D_fsu, w)
  inst_gap <- weighted.mean(d$inst_caste - d$inst_general, w)
  # FSU bootstrap
  boot <- replicate(200, {
    idx <- sample.int(nrow(d), nrow(d), replace = TRUE)
    c(D = weighted.mean(d$D_fsu[idx], w[idx]), inst = weighted.mean(d$inst_caste[idx] - d$inst_general[idx], w[idx]))
  })
  seg_rows[[paste(cr, ca)]] <- tibble(
    crop_unit = cr, caste_cat = ca, contrast = contrast_label(ca), role = role_of(ca),
    n_fsu_matched = nrow(d), n_txn_caste = sum(d$n_caste), n_txn_general = sum(d$n_general),
    duncan_D = D, D_ci_l = unname(quantile(boot["D", ], 0.025)), D_ci_u = unname(quantile(boot["D", ], 0.975)),
    inst_share_caste = weighted.mean(d$inst_caste, w),
    inst_share_general = weighted.mean(d$inst_general, w),
    inst_gap_matched = inst_gap,
    inst_gap_ci_l = unname(quantile(boot["inst", ], 0.025)),
    inst_gap_ci_u = unname(quantile(boot["inst", ], 0.975)),
    flag_fsu30 = nrow(d) < 30
  )
}
seg <- bind_rows(seg_rows)
write.csv(seg, file.path(RESULTS_DIR, "d10_segregation_index.csv"), row.names = FALSE)
cat(sprintf("[OK] d10_segregation_index.csv : %d rows\n", nrow(seg)))

# ===========================================================================
# 5. Single-buyer dependence
# ===========================================================================
cat("[5] Single-buyer dependence ...\n")
dep <- cf %>%
  filter(produced == 1, sold_any == 1) %>%
  group_by(crop_unit, caste_cat) %>%
  summarise(
    n = n(), n_fsu = n_distinct(fsu_id),
    mean_major_share = wmean(major_share, weight),
    median_major_share = wmed(major_share, weight),
    pct_any_other_disposal = wpct(has_other_disposal == 1, weight),
    pct_major_share_lt90 = wpct(major_share < 0.90, weight),
    .groups = "drop"
  ) %>%
  mutate(role = role_of(caste_cat), flag_n30 = n < 30, flag_fsu30 = n_fsu < 30)
write.csv(dep, file.path(RESULTS_DIR, "d10_single_buyer_dependence.csv"), row.names = FALSE)
cat(sprintf("[OK] d10_single_buyer_dependence.csv : %d rows\n", nrow(dep)))

cat("\nCompetition by caste, paddy:\n")
print(as.data.frame(comp_caste %>% filter(crop_unit == "Paddy/rice") %>%
  select(caste_cat, n, w_mean_agency_types, w_mean_hhi, pct_single_agency_fsu, pct_fsu_with_institutional)))
cat("\nSegregation index:\n")
print(as.data.frame(seg %>% select(crop_unit, caste_cat, n_fsu_matched, duncan_D, D_ci_l, D_ci_u,
                                   inst_share_caste, inst_share_general, inst_gap_matched, inst_gap_ci_l, inst_gap_ci_u)))
cat("\nSingle-buyer dependence, paddy:\n")
print(as.data.frame(dep %>% filter(crop_unit == "Paddy/rice") %>%
  select(caste_cat, n, mean_major_share, pct_any_other_disposal, pct_major_share_lt90)))
cat("\n==============================================================================\n D10 BUYER STRUCTURE COMPLETE.\n==============================================================================\n")
