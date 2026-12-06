# d8_price_distribution.R -- Step 2: price distribution and same-market comparisons
#
# Three questions about realised unit values:
#   1. Full distribution by crop x channel x caste (not just the mean), with
#      both price estimands kept side by side.
#   2. Same-market gap: within-village (FSU fixed effect) and matched-pair
#      comparisons, so between-village price levels cannot masquerade as a
#      caste gap.
#   3. Between-village exposure: does a group systematically sell in villages
#      with lower price levels?
#
# Outputs:
#   d8_price_distribution.csv          crop x channel x caste, pooled visits
#   d8_price_distribution_by_visit.csv crop x visit x channel x caste
#   d8_price_distribution_trim.csv     1%-99% trimmed robustness
#   d8_within_village_gap.csv          FSU-FE gap + matched pairs + coverage
#   d8_village_price_exposure.csv      own vs faced village price level
source("00_conventions.R", echo = FALSE)
suppressPackageStartupMessages({library(survey); library(fixest)})
options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = TRUE)

cf <- readRDS(file.path(RESULTS_DIR, "d8_crop_frame.rds"))
`%||%` <- function(a, b) if (is.null(a)) b else a
sel <- cf %>% filter(sold_any == 1, !is.na(channel_grp3))
sel$strat_id <- strat_id_of(sel)

cat("\n==============================================================================\n")
cat(" D8-2: PRICE DISTRIBUTION, WITHIN-VILLAGE GAPS, VILLAGE EXPOSURE\n")
cat("==============================================================================\n")

# ---- cell distribution statistics -------------------------------------------
dist_stats <- function(d) {
  ok <- !is.na(d$unit_price)
  x <- d$unit_price[ok]; w <- d$weight[ok]
  q <- function(p) as.numeric(Hmisc::wtd.quantile(x, weights = w, probs = p))[1]
  tibble(
    n_txn = nrow(d), n_price = length(x),
    n_hh = n_distinct(d$hh_id), n_fsu = n_distinct(d$fsu_id),
    qty_kg = sum(d$qty_major, na.rm = TRUE), value_rs = sum(d$val_major, na.rm = TRUE),
    qty_wtd = sum(d$qty_major * d$weight, na.rm = TRUE),
    value_wtd = sum(d$val_major * d$weight, na.rm = TRUE),
    w_mean = wmean(x, w), w_sd = wsd(x, w),
    w_p10 = q(0.10), w_p25 = q(0.25), w_median = q(0.50), w_p75 = q(0.75), w_p90 = q(0.90),
    w_iqr = q(0.75) - q(0.25), w_p90_p10 = q(0.90) - q(0.10),
    ratio_of_sums = sum(d$val_major * d$weight, na.rm = TRUE) / sum(d$qty_major * d$weight, na.rm = TRUE),
    mean_of_ratios = wmean(x, w),
    unweighted_mean = mean(x), unweighted_median = median(x),
    pct_below_msp = wpct(d$msp_band == "Below MSP", d$weight),
    pct_at_msp    = wpct(d$msp_band == "At MSP", d$weight),
    pct_above_msp = wpct(d$msp_band == "Above MSP", d$weight),
    med_price_to_msp = wmed(d$price_to_msp, d$weight),
    p25_price_to_msp = as.numeric(Hmisc::wtd.quantile(d$price_to_msp, weights = d$weight, probs = 0.25))[1],
    p75_price_to_msp = as.numeric(Hmisc::wtd.quantile(d$price_to_msp, weights = d$weight, probs = 0.75))[1],
    med_price_to_state_median = wmed(d$price_to_state_median, d$weight),
    p25_price_to_state_median = as.numeric(Hmisc::wtd.quantile(d$price_to_state_median, weights = d$weight, probs = 0.25))[1],
    p75_price_to_state_median = as.numeric(Hmisc::wtd.quantile(d$price_to_state_median, weights = d$weight, probs = 0.75))[1]
  )
}

# crop-level price deciles (transaction-weighted, all sellers)
deciles <- sel %>%
  group_by(crop_unit) %>%
  summarise(p10 = as.numeric(Hmisc::wtd.quantile(unit_price, weights = weight, probs = 0.10))[1],
            p20 = as.numeric(Hmisc::wtd.quantile(unit_price, weights = weight, probs = 0.20))[1],
            .groups = "drop")

build_dist <- function(d, group_vars) {
  dec_shares <- d %>%
    left_join(deciles, by = "crop_unit") %>%
    group_by(across(all_of(group_vars))) %>%
    summarise(pct_bottom_decile = 100 * wmean(unit_price < p10, weight),
              pct_bottom_quintile = 100 * wmean(unit_price < p20, weight),
              .groups = "drop")
  out <- d %>%
    group_by(across(all_of(group_vars))) %>%
    group_modify(~ dist_stats(.x)) %>%
    ungroup() %>%
    left_join(dec_shares, by = group_vars) %>%
    left_join(domain_df(d, across(all_of(group_vars))) %>%
                select(all_of(group_vars), n_str, df_cell), by = group_vars) %>%
    mutate(
      role = role_of(caste_cat),
      flag_n30 = n_price < 30, flag_fsu30 = n_fsu < 30,
      fragile = flag_n30 | flag_fsu30 | df_cell < 30
    )
  out
}

# All-castes totals get their own rows
add_totals <- function(out, group_vars) {
  tot_chan <- sel %>% group_by(crop_unit, channel_grp3) %>%
    group_modify(~ dist_stats(.x)) %>% ungroup() %>%
    mutate(caste_cat = "All castes") %>%
    left_join(domain_df(sel, crop_unit, channel_grp3) %>% select(crop_unit, channel_grp3, n_str, df_cell),
              by = c("crop_unit", "channel_grp3"))
  tot_all <- sel %>% group_by(crop_unit) %>% group_modify(~ dist_stats(.x)) %>% ungroup() %>%
    mutate(caste_cat = "All castes", channel_grp3 = "All channels") %>%
    left_join(domain_df(sel, crop_unit) %>% select(crop_unit, n_str, df_cell), by = "crop_unit")
  bind_rows(out, tot_chan, tot_all) %>%
    mutate(role = if_else(caste_cat == "All castes", "total", role),
           flag_n30 = n_price < 30, flag_fsu30 = n_fsu < 30,
           fragile = flag_n30 | flag_fsu30 | df_cell < 30)
}

cat("\n[1] Distribution by crop x channel x caste ...\n")
dist_main <- build_dist(sel, c("crop_unit", "channel_grp3", "caste_cat")) %>%
  add_totals(c("crop_unit", "channel_grp3")) %>%
  mutate(estimand = "transaction-weighted distribution",
         trim = "untrimmed", visits = "pooled")
write.csv(dist_main, file.path(RESULTS_DIR, "d8_price_distribution.csv"), row.names = FALSE)

cat("[2] By visit ...\n")
dist_visit <- build_dist(sel, c("crop_unit", "visit", "channel_grp3", "caste_cat")) %>%
  mutate(estimand = "transaction-weighted distribution", trim = "untrimmed")
write.csv(dist_visit, file.path(RESULTS_DIR, "d8_price_distribution_by_visit.csv"), row.names = FALSE)

cat("[3] Trimmed robustness ...\n")
sel_trim <- sel %>% filter(trim_sample == 1)
dist_trim <- build_dist(sel_trim, c("crop_unit", "channel_grp3", "caste_cat")) %>%
  mutate(estimand = "transaction-weighted distribution", trim = "trimmed_1_99", visits = "pooled")
write.csv(dist_trim, file.path(RESULTS_DIR, "d8_price_distribution_trim.csv"), row.names = FALSE)

cat(sprintf("[OK] distribution files: %d / %d / %d rows\n", nrow(dist_main), nrow(dist_visit), nrow(dist_trim)))

# ===========================================================================
# Within-village gaps
# ===========================================================================
cat("\n[4] Within-village gaps (FSU FE + matched pairs) ...\n")

fe_gap <- function(d, caste) {
  dd <- d %>% mutate(caste_cat = factor(caste_cat, levels = caste_levels))
  if (sum(dd$caste_cat == caste) < 10 || sum(dd$caste_cat == "General") < 10) return(NULL)
  mod <- tryCatch(feols(log(unit_price) ~ caste_cat | fsu_id, data = dd,
                       weights = ~weight, cluster = ~state_district), error = function(e) NULL)
  if (is.null(mod)) return(NULL)
  cn <- paste0("caste_cat", caste)
  if (!cn %in% names(coef(mod))) return(NULL)
  est <- unname(coef(mod)[cn]); se <- unname(sqrt(vcov(mod)[cn, cn]))
  tibble(fe_gap_pct = 100 * (exp(est) - 1),
         fe_gap_ci_l = 100 * (exp(est - 1.96 * se) - 1),
         fe_gap_ci_u = 100 * (exp(est + 1.96 * se) - 1),
         fe_p = 2 * pnorm(-abs(est / se)), fe_n = nobs(mod))
}

pair_gap <- function(d, caste) {
  pp <- d %>% filter(caste_cat %in% c(caste, "General"), !is.na(channel_grp3)) %>%
    group_by(fsu_id, caste_cat) %>%
    summarise(p = wmean(unit_price, weight), n = n(), .groups = "drop") %>%
    tidyr::pivot_wider(names_from = caste_cat, values_from = c(p, n), values_fill = list(p = NA_real_, n = 0L))
  pa <- paste0("p_", caste); pg <- "p_General"
  if (!pa %in% names(pp)) return(NULL)
  m <- pp %>% filter(!is.na(.data[[pa]]), !is.na(.data[[pg]]), .data[[pa]] > 0, .data[[pg]] > 0)
  if (nrow(m) < 3) return(NULL)
  lr <- log(m[[pa]] / m[[pg]])
  tibble(
    n_fsu_matched = nrow(m),
    matched_mean_gap_pct = 100 * (exp(mean(lr)) - 1),
    matched_median_gap_pct = 100 * (exp(median(lr)) - 1),
    pct_fsu_lower = 100 * mean(lr < 0),
    sign_test_p = binom.test(sum(lr < 0), length(lr))$p.value,
    wilcoxon_p = suppressWarnings(wilcox.test(lr)$p.value)
  )
}

wv_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  dcr <- sel %>% filter(crop_unit == cr)
  for (ch in CHANNEL_GRP3_LEVELS) {
    d <- dcr %>% filter(channel_grp3 == ch)
    if (nrow(d) < 10) next
    for (ca in setdiff(caste_levels, "General")) {
      fg <- fe_gap(d, ca); mp <- pair_gap(d, ca)
      matched_ids <- d %>% filter(caste_cat %in% c(ca, "General")) %>%
        group_by(fsu_id) %>% summarise(k = n_distinct(caste_cat), .groups = "drop") %>%
        filter(k == 2) %>% pull(fsu_id)
      cov <- d %>% filter(caste_cat == ca) %>%
        mutate(matched = fsu_id %in% matched_ids)
      wv_rows[[paste(cr, ch, ca)]] <- bind_cols(
        tibble(crop_unit = cr, channel_grp3 = ch, caste_cat = ca,
               contrast = contrast_label(ca), role = role_of(ca),
               n_caste = sum(d$caste_cat == ca), n_general = sum(d$caste_cat == "General"),
               n_fsu_caste = n_distinct(d$fsu_id[d$caste_cat == ca]),
               coverage_matched_pct = 100 * sum(cov$weight[cov$matched], na.rm = TRUE) / sum(cov$weight, na.rm = TRUE)),
        fg %||% tibble(), mp %||% tibble()
      )
    }
  }
}
wv_out <- bind_rows(wv_rows) %>%
  mutate(flag_n30 = pmin(n_caste, n_general, na.rm = TRUE) < 30,
         flag_fsu30 = n_fsu_matched < 30,
         fragile = flag_n30 | flag_fsu30 | (!is.na(fe_n) & fe_n < 30))
write.csv(wv_out, file.path(RESULTS_DIR, "d8_within_village_gap.csv"), row.names = FALSE)
cat(sprintf("[OK] d8_within_village_gap.csv : %d rows\n", nrow(wv_out)))

# ===========================================================================
# Village price exposure
# ===========================================================================
cat("\n[5] Village price exposure ...\n")
fsu_price <- sel %>% group_by(crop_unit, fsu_id) %>%
  summarise(fsu_price = wmean(unit_price, weight), n = n(), .groups = "drop") %>%
  group_by(crop_unit) %>%
  mutate(tercile = ntile(fsu_price, 3)) %>%
  ungroup()
dd <- sel %>% left_join(fsu_price, by = c("crop_unit", "fsu_id"))
exposure <- dd %>%
  group_by(crop_unit, caste_cat) %>%
  summarise(
    n = n(), n_fsu = n_distinct(fsu_id),
    own_price = wmean(unit_price, weight),
    faced_village_price = wmean(fsu_price, weight),
    difference = own_price - faced_village_price,
    pct_in_bottom_tercile = wpct(tercile == 1, weight),
    pct_in_top_tercile = wpct(tercile == 3, weight),
    .groups = "drop"
  ) %>%
  mutate(role = role_of(caste_cat))
write.csv(exposure, file.path(RESULTS_DIR, "d8_village_price_exposure.csv"), row.names = FALSE)
cat(sprintf("[OK] d8_village_price_exposure.csv : %d rows\n", nrow(exposure)))

cat("\nWithin-village gaps (%), Local market:\n")
print(as.data.frame(wv_out %>% filter(channel_grp3 == "Local market") %>%
  select(crop_unit, caste_cat, fe_gap_pct, fe_gap_ci_l, fe_gap_ci_u, fe_p,
         n_fsu_matched, matched_mean_gap_pct, pct_fsu_lower, sign_test_p, coverage_matched_pct)))
cat("\nVillage price exposure:\n")
print(as.data.frame(exposure %>% select(crop_unit, caste_cat, own_price, faced_village_price, difference, pct_in_bottom_tercile)))

cat("\n==============================================================================\n D8-2 PRICE DISTRIBUTION COMPLETE.\n==============================================================================\n")
