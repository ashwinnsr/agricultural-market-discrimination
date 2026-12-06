# d8_participation.R -- Step 1: participation and marketed surplus
#
# Question: are SC/ST/OBC households less likely to sell paddy/wheat at all?
# Denominator = PRODUCERS (qty_produced > 0), not sellers. This is the access
# margin that the seller-only df_final cannot see.
#
# Design: one svydesign per crop on household x crop rows (hh_eff weights);
# crop x visit and visit-specific estimates are domains via subset().
# Gaps: linear probability model svyglm(sold_any ~ caste_cat) + svycontrast,
# so the coefficient is directly a percentage-point gap (the logit would give
# an odds-ratio change, which is not a pp gap). Proportion CIs come from
# svymean with PSU-based degrees of freedom.
#
# Outputs:
#   d8_participation.csv       crop x visit x caste (+ pooled household level)
#   d8_participation_gap.csv   gap in percentage points vs General, by contrast
source("00_conventions.R", echo = FALSE)
suppressPackageStartupMessages(library(survey))
options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = TRUE)

cf <- readRDS(file.path(RESULTS_DIR, "d8_crop_frame.rds"))

cat("\n==============================================================================\n")
cat(" D8-1: PARTICIPATION AND MARKETED SURPLUS (producer denominator)\n")
cat("==============================================================================\n")

# ---- household x crop level: any sale across visits -------------------------
hc <- cf %>%
  filter(produced == 1) %>%
  group_by(panel_id, crop_unit) %>%
  summarise(
    caste_cat = dplyr::first(caste_cat),
    fsu_id = dplyr::first(fsu_id),
    state = dplyr::first(state), stratum = dplyr::first(stratum),
    substratumno = dplyr::first(substratumno),
    hh_w = dplyr::first(hh_eff),
    sold_any_hh = as.integer(any(sold_any == 1)),
    n_visits_produced = n_distinct(visit),
    share_sold_mean = mean(share_sold, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(strat_id = strat_id_of(.))

# ---- weighted mean (%) + PSU-based CI for a binary variable ------------------
wmean_ci <- function(d, var, by) {
  des <- svydesign(ids = ~fsu_id, strata = ~strat_id, weights = ~hh_w, data = d, nest = TRUE)
  m <- svyby(as.formula(paste0("~", var)), as.formula(paste0("~", by)), des,
             svymean, na.rm = TRUE, vartype = "se")
  mdf <- as.data.frame(m); names(mdf)[2] <- "pct"
  mdf$pct <- 100 * mdf$pct; mdf$se <- 100 * mdf$se
  mdf %>% left_join(domain_df(d, !!sym(by)), by = by) %>%
    mutate(tcrit = qt(0.975, df_cell),
           ci_l = pct - tcrit * se, ci_u = pct + tcrit * se)
}

# ---- pp gap vs General (LPM + svycontrast) -----------------------------------
gap_fun <- function(d) {
  d <- d %>% mutate(caste_cat = factor(caste_cat, levels = caste_levels)) %>% droplevels()
  if (!"General" %in% levels(d$caste_cat)) return(tibble())
  des <- svydesign(ids = ~fsu_id, strata = ~strat_id, weights = ~hh_w, data = d, nest = TRUE)
  mod <- tryCatch(svyglm(sold_any_hh ~ caste_cat, design = des), error = function(e) NULL)
  if (is.null(mod)) return(tibble())
  co <- coef(mod); dfs <- domain_df(d, caste_cat)
  purrr::map_dfr(setdiff(levels(d$caste_cat), "General"), function(ca) {
    nm <- paste0("caste_cat", ca)
    if (!nm %in% names(co)) return(tibble())
    v <- setNames(rep(0, length(co)), names(co)); v[nm] <- 1
    ct <- tryCatch(svycontrast(mod, v), error = function(e) NULL)
    if (is.null(ct)) return(tibble())
    est <- as.numeric(coef(ct)); se <- as.numeric(SE(ct))
    df_g <- max(1L, min(dfs$df_cell[dfs$caste_cat == ca], dfs$df_cell[dfs$caste_cat == "General"]))
    tc <- qt(0.975, df_g)
    tibble(caste_cat = ca, gap_pp = 100 * est,
           gap_ci_l = 100 * (est - tc * se), gap_ci_u = 100 * (est + tc * se),
           se_pp = 100 * se, p_value = 2 * pt(-abs(est / se), df_g), df_gap = df_g,
           n_caste = sum(d$caste_cat == ca), n_general = sum(d$caste_cat == "General"))
  })
}

# ===========================================================================
# A. By crop x visit (descriptive detail)
# ===========================================================================
cat("\n[A] Crop x visit participation ...\n")
by_cv <- cf %>% filter(produced == 1) %>% mutate(hh_w = hh_eff, strat_id = strat_id_of(.))

cv_cells <- bind_rows(lapply(c("Paddy/rice", "Wheat"), function(cr) {
  bind_rows(lapply(c("1", "2"), function(v) {
    d <- by_cv %>% filter(crop_unit == cr, visit == v)
    if (nrow(d) == 0) return(NULL)
    wmean_ci(d %>% mutate(cell = caste_cat), "sold_any", "cell") %>%
      mutate(crop_unit = cr, visit = v)
  }))
})) %>% rename(caste_cat = cell)

seller_stats <- cf %>%
  filter(produced == 1, sold_any == 1) %>%
  group_by(crop_unit, visit, caste_cat) %>%
  summarise(
    n_sellers = n(),
    share_sold_mean = wmean(share_sold, weight),
    share_sold_median = wmed(share_sold, weight),
    pct_share_sold_gt1 = wpct(share_sold > 1, weight),
    major_share_mean = wmean(major_share, weight),
    pct_any_other_disposal = wpct(has_other_disposal == 1, weight),
    .groups = "drop"
  )

cv_counts <- by_cv %>% group_by(crop_unit, visit, caste_cat) %>%
  summarise(n_producers = n(), n_hh = n_distinct(panel_id), .groups = "drop")

part_cv_out <- cv_cells %>%
  left_join(seller_stats, by = c("crop_unit", "visit", "caste_cat")) %>%
  left_join(cv_counts, by = c("crop_unit", "visit", "caste_cat")) %>%
  mutate(level = "crop_x_visit", role = role_of(caste_cat),
         flag_n30 = n_producers < 30, flag_fsu30 = n_fsu < 30,
         fragile = flag_n30 | flag_fsu30 | df_cell < 30)

# ===========================================================================
# B. Pooled household x crop level (participation across the year)
# ===========================================================================
cat("[B] Household x crop participation (both visits pooled) ...\n")
pool_cells <- bind_rows(lapply(c("Paddy/rice", "Wheat"), function(cr) {
  wmean_ci(hc %>% filter(crop_unit == cr), "sold_any_hh", "caste_cat") %>%
    mutate(crop_unit = cr, visit = "Pooled")
}))

pool_seller <- hc %>%
  filter(sold_any_hh == 1) %>%
  group_by(crop_unit, caste_cat) %>%
  summarise(n_sellers = n(),
            share_sold_mean = wmean(share_sold_mean, hh_w),
            share_sold_median = wmed(share_sold_mean, hh_w),
            .groups = "drop")

pool_counts <- hc %>% group_by(crop_unit, caste_cat) %>%
  summarise(n_producers = n(), n_hh = n(), .groups = "drop")

pool_out <- pool_cells %>%
  left_join(pool_seller, by = c("crop_unit", "caste_cat")) %>%
  left_join(pool_counts, by = c("crop_unit", "caste_cat")) %>%
  mutate(level = "household_x_crop", role = role_of(caste_cat),
         pct_share_sold_gt1 = NA_real_, major_share_mean = NA_real_,
         pct_any_other_disposal = NA_real_,
         flag_n30 = n_producers < 30, flag_fsu30 = n_fsu < 30,
         fragile = flag_n30 | flag_fsu30 | df_cell < 30)

part_all <- bind_rows(
  part_cv_out %>% select(level, crop_unit, visit, caste_cat, role, n_producers, n_hh, n_fsu,
                         pct, se, df_cell, ci_l, ci_u, n_sellers, share_sold_mean,
                         share_sold_median, pct_share_sold_gt1, major_share_mean,
                         pct_any_other_disposal, flag_n30, flag_fsu30, fragile),
  pool_out %>% select(level, crop_unit, visit, caste_cat, role, n_producers, n_hh, n_fsu,
                      pct, se, df_cell, ci_l, ci_u, n_sellers, share_sold_mean,
                      share_sold_median, pct_share_sold_gt1, major_share_mean,
                      pct_any_other_disposal, flag_n30, flag_fsu30, fragile)
) %>% rename(pct_sold_any = pct)

write.csv(part_all, file.path(RESULTS_DIR, "d8_participation.csv"), row.names = FALSE)
cat(sprintf("[OK] d8_participation.csv : %d rows\n", nrow(part_all)))

# ===========================================================================
# C. Gaps vs General
# ===========================================================================
cat("[C] Participation gaps vs General ...\n")
gap_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  for (v in c("1", "2")) {
    g <- gap_fun(by_cv %>% filter(crop_unit == cr, visit == v))
    if (nrow(g) > 0) gap_rows[[paste(cr, v)]] <- g %>%
      mutate(crop_unit = cr, visit = v, level = "crop_x_visit", family = "participation_by_visit")
  }
  g <- gap_fun(hc %>% filter(crop_unit == cr))
  if (nrow(g) > 0) gap_rows[[paste(cr, "pooled")]] <- g %>%
    mutate(crop_unit = cr, visit = "Pooled", level = "household_x_crop",
           family = if_else(caste_cat == "SC", "primary_8", "participation_pooled"))
}
gaps <- bind_rows(gap_rows) %>%
  mutate(contrast = contrast_label(caste_cat), role = role_of(caste_cat)) %>%
  group_by(family) %>%
  mutate(p_holm = p.adjust(p_value, "holm")) %>%
  ungroup() %>%
  arrange(family, crop_unit, visit, caste_cat)
write.csv(gaps, file.path(RESULTS_DIR, "d8_participation_gap.csv"), row.names = FALSE)
cat(sprintf("[OK] d8_participation_gap.csv : %d rows\n", nrow(gaps)))

cat("\nParticipation (%), household x crop pooled:\n")
print(as.data.frame(pool_out %>% select(crop_unit, caste_cat, n_producers, pct, ci_l, ci_u, fragile)))
cat("\nGaps (pp) vs General, household x crop pooled:\n")
print(as.data.frame(gaps %>% filter(level == "household_x_crop") %>%
  select(crop_unit, caste_cat, gap_pp, gap_ci_l, gap_ci_u, p_value, p_holm, n_caste, n_general)))

cat("\n==============================================================================\n D8-1 PARTICIPATION COMPLETE.\n==============================================================================\n")
