# d8_lot_and_heterogeneity.R -- Step 3: is the caste gap a small-lot artefact?
#
# Three cuts of the same question:
#   A. unit value by lot-size quintile x caste, with a within-quintile gap;
#   B. lot-premium slope by caste (does a group get less from selling more?);
#   C. the Local-market gap re-estimated within each state and land class.
#
# Outputs:
#   d8_lot_gradient.csv        crop x channel x lot quintile x caste
#   d8_lot_gradient_slope.csv  crop x channel x caste slope of log price on log lot
#   d8_gap_by_state.csv        crop x channel x state x contrast
#   d8_gap_by_land.csv         crop x channel x land class x contrast (+ design-based CI)
source("00_conventions.R", echo = FALSE)
suppressPackageStartupMessages({library(survey); library(fixest)})
options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = TRUE)

cf <- readRDS(file.path(RESULTS_DIR, "d8_crop_frame.rds"))
sel <- cf %>% filter(sold_any == 1, !is.na(channel_grp3)) %>%
  mutate(log_qty = log(qty_major), visit_f = factor(visit))
sel$strat_id <- strat_id_of(sel)

cat("\n==============================================================================\n")
cat(" D8-3: LOT-SIZE GRADIENT AND HETEROGENEITY\n")
cat("==============================================================================\n")

# ===========================================================================
# A. Lot-size quintiles (weighted cut points within crop x channel)
# ===========================================================================
cat("\n[A] Lot-size quintile cells ...\n")
lot_cuts <- sel %>%
  group_by(crop_unit, channel_grp3) %>%
  summarise(c1 = as.numeric(Hmisc::wtd.quantile(qty_major, weight, 0.20))[1],
            c2 = as.numeric(Hmisc::wtd.quantile(qty_major, weight, 0.40))[1],
            c3 = as.numeric(Hmisc::wtd.quantile(qty_major, weight, 0.60))[1],
            c4 = as.numeric(Hmisc::wtd.quantile(qty_major, weight, 0.80))[1],
            .groups = "drop")
sel <- sel %>%
  left_join(lot_cuts, by = c("crop_unit", "channel_grp3")) %>%
  mutate(lot_q = case_when(
    qty_major <= c1 ~ 1L, qty_major <= c2 ~ 2L, qty_major <= c3 ~ 3L,
    qty_major <= c4 ~ 4L, TRUE ~ 5L
  ))

lot_cells <- sel %>%
  group_by(crop_unit, channel_grp3, lot_q, caste_cat) %>%
  summarise(
    n = n(), n_fsu = n_distinct(fsu_id),
    median_qty = median(qty_major),
    w_mean_price = wmean(unit_price, weight),
    w_mean_price_to_msp = wmean(price_to_msp, weight),
    pct_below_msp = wpct(msp_band == "Below MSP", weight),
    .groups = "drop"
  ) %>%
  mutate(role = role_of(caste_cat))

# within-quintile gap vs General (design-based, one crop design + subset)
lot_gaps <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  dcr <- sel %>% filter(crop_unit == cr)
  des <- svydesign(ids = ~fsu_id, strata = ~strat_id, weights = ~weight, data = dcr, nest = TRUE)
  for (ch in CHANNEL_GRP3_LEVELS) for (q in 1:5) {
    d <- dcr %>% filter(channel_grp3 == ch, lot_q == q)
    if (nrow(d) < 10 || !"General" %in% d$caste_cat) next
    dd <- d %>% mutate(caste_cat = droplevels(factor(caste_cat, levels = caste_levels)))
    mod <- tryCatch(svyglm(log(unit_price) ~ caste_cat, design = subset(des, channel_grp3 == ch & lot_q == q)),
                    error = function(e) NULL)
    if (is.null(mod)) next
    co <- coef(mod); dfs <- domain_df(d, caste_cat)
    for (ca in setdiff(levels(dd$caste_cat), "General")) {
      nm <- paste0("caste_cat", ca)
      if (!nm %in% names(co)) next
      v <- setNames(rep(0, length(co)), names(co)); v[nm] <- 1
      ct <- tryCatch(svycontrast(mod, v), error = function(e) NULL)
      if (is.null(ct)) next
      est <- as.numeric(coef(ct)); se <- as.numeric(SE(ct))
      df_g <- max(1L, min(dfs$df_cell[dfs$caste_cat == ca], dfs$df_cell[dfs$caste_cat == "General"]))
      tc <- qt(0.975, df_g)
      lot_gaps[[paste(cr, ch, q, ca)]] <- tibble(
        crop_unit = cr, channel_grp3 = ch, lot_q = q, caste_cat = ca,
        gap_pct = 100 * (exp(est) - 1),
        gap_ci_l = 100 * (exp(est - tc * se) - 1),
        gap_ci_u = 100 * (exp(est + tc * se) - 1),
        p_value = 2 * pt(-abs(est / se), df_g), df_gap = df_g,
        n_caste = sum(d$caste_cat == ca), n_general = sum(d$caste_cat == "General")
      )
    }
  }
}
lot_gap_df <- bind_rows(lot_gaps)
lot_out <- lot_cells %>%
  left_join(lot_gap_df, by = c("crop_unit", "channel_grp3", "lot_q", "caste_cat")) %>%
  mutate(flag_n30 = n < 30, flag_fsu30 = n_fsu < 30,
         fragile = flag_n30 | flag_fsu30 | (!is.na(df_gap) & df_gap < 30)) %>%
  arrange(crop_unit, channel_grp3, lot_q, caste_cat)
write.csv(lot_out, file.path(RESULTS_DIR, "d8_lot_gradient.csv"), row.names = FALSE)
cat(sprintf("[OK] d8_lot_gradient.csv : %d rows\n", nrow(lot_out)))

# ===========================================================================
# B. Lot-premium slope by caste
# ===========================================================================
cat("\n[B] Lot-size slope by caste ...\n")
slope_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) for (ch in CHANNEL_GRP3_LEVELS) {
  d <- sel %>% filter(crop_unit == cr, channel_grp3 == ch) %>%
    mutate(caste_cat = factor(caste_cat, levels = caste_levels))
  if (nrow(d) < 50 || sum(d$caste_cat == "General") < 10) next
  mod <- tryCatch(feols(log(unit_price) ~ log_qty * caste_cat | visit_f + state_district,
                       data = d, weights = ~weight, cluster = ~fsu_id), error = function(e) NULL)
  if (is.null(mod)) next
  co <- coef(mod); V <- vcov(mod)
  base <- unname(co["log_qty"])
  for (ca in caste_levels) {
    int_nm <- paste0("log_qty:caste_cat", ca)
    if (ca == "General") {
      slope <- base; se_slope <- unname(sqrt(V["log_qty", "log_qty"])); diff <- 0; se_diff <- NA_real_
    } else if (int_nm %in% names(co)) {
      slope <- base + unname(co[int_nm])
      se_slope <- sqrt(V["log_qty", "log_qty"] + V[int_nm, int_nm] + 2 * V["log_qty", int_nm])
      diff <- unname(co[int_nm]); se_diff <- unname(sqrt(V[int_nm, int_nm]))
    } else next
    slope_rows[[paste(cr, ch, ca)]] <- tibble(
      crop_unit = cr, channel_grp3 = ch, caste_cat = ca,
      n = sum(d$caste_cat == ca), n_fsu = n_distinct(d$fsu_id[d$caste_cat == ca]),
      slope = slope, se_slope = se_slope,
      slope_diff_vs_general = diff, se_diff = se_diff,
      p_diff = if (is.na(se_diff)) NA_real_ else 2 * pnorm(-abs(diff / se_diff)),
      n_model = nobs(mod))
  }
}
slope_out <- bind_rows(slope_rows) %>% mutate(role = role_of(caste_cat))
write.csv(slope_out, file.path(RESULTS_DIR, "d8_lot_gradient_slope.csv"), row.names = FALSE)
cat(sprintf("[OK] d8_lot_gradient_slope.csv : %d rows\n", nrow(slope_out)))

# ===========================================================================
# C. Heterogeneity: by state and by land class
# ===========================================================================
cat("\n[C] Gap heterogeneity by state and land class ...\n")
het_gap <- function(d) {
  g <- d %>% filter(caste_cat == "General")
  if (nrow(g) < 10) return(NULL)
  tg <- wmean(g$unit_price, g$weight)
  bind_rows(lapply(setdiff(caste_levels, "General"), function(ca) {
    a <- d %>% filter(caste_cat == ca)
    if (nrow(a) < 10) return(NULL)
    ta <- wmean(a$unit_price, a$weight)
    tibble(caste_cat = ca, gap_pct = 100 * (ta / tg - 1),
           n_caste = nrow(a), n_general = nrow(g),
           n_fsu_caste = n_distinct(a$fsu_id), n_fsu_general = n_distinct(g$fsu_id),
           wmean_caste = ta, wmean_general = tg)
  }))
}
state_rows <- sel %>%
  group_by(crop_unit, channel_grp3, state) %>%
  group_modify(~ { h <- het_gap(.x); if (is.null(h)) return(tibble()); h }) %>%
  ungroup() %>%
  mutate(contrast = contrast_label(caste_cat), role = role_of(caste_cat),
         flag_n30 = pmin(n_caste, n_general) < 30,
         flag_fsu30 = pmin(n_fsu_caste, n_fsu_general) < 30)
write.csv(state_rows, file.path(RESULTS_DIR, "d8_gap_by_state.csv"), row.names = FALSE)

land_rows <- sel %>%
  group_by(crop_unit, channel_grp3, land_class) %>%
  group_modify(~ { h <- het_gap(.x); if (is.null(h)) return(tibble()); h }) %>%
  ungroup() %>%
  mutate(contrast = contrast_label(caste_cat), role = role_of(caste_cat),
         flag_n30 = pmin(n_caste, n_general) < 30,
         flag_fsu30 = pmin(n_fsu_caste, n_fsu_general) < 30)

# Design-based intervals for the land-class gaps. Point estimates are the
# weighted mean ratios above; the interval comes from a domain svyglm of the
# price level on a caste indicator, with the ratio's variance from the delta
# method. Domains are taken by subsetting the full crop design.
des_by_crop <- lapply(split(sel, sel$crop_unit), function(d) svy_design(d))

land_gap_ci <- function(cr, ch, lc) {
  dom <- tryCatch(subset(des_by_crop[[cr]], channel_grp3 == ch & land_class == lc),
                  error = function(e) NULL)
  if (is.null(dom)) return(tibble())
  d <- dom$variables
  rows <- list()
  for (ca in setdiff(caste_levels, "General")) {
    if (sum(d$caste_cat == "General") < 10 || sum(d$caste_cat == ca) < 10) next
    # Two-group domain: intercept is the General mean, slope is caste minus General.
    dom2 <- tryCatch(subset(dom, caste_cat %in% c("General", ca)),
                     error = function(e) NULL)
    if (is.null(dom2)) next
    dom2$variables$caste_cat <- droplevels(factor(dom2$variables$caste_cat,
                                                  levels = c("General", ca)))
    m <- tryCatch(svyglm(unit_price ~ caste_cat, design = dom2),
                  error = function(e) NULL)
    if (is.null(m)) next
    co <- coef(m)
    if (length(co) < 2 || anyNA(co)) next
    a <- unname(co[2]); b <- unname(co[1]); V <- vcov(m)
    g <- 100 * a / b
    se <- (100 / b) * sqrt(V[2, 2] + (a / b)^2 * V[1, 1] - 2 * (a / b) * V[1, 2])
    df_g <- max(1L, degf(dom2))
    tq <- qt(0.975, df_g)
    rows[[ca]] <- tibble(
      crop_unit = cr, channel_grp3 = ch, land_class = lc, caste_cat = ca,
      se_pct = se, ci_l = g - tq * se, ci_u = g + tq * se,
      p_value = 2 * pt(-abs(g / se), df_g), df_gap = df_g)
  }
  bind_rows(rows)
}

land_keys <- land_rows %>% distinct(crop_unit, channel_grp3, land_class)
land_ci_rows <- bind_rows(lapply(seq_len(nrow(land_keys)), function(i) {
  land_gap_ci(land_keys$crop_unit[i], land_keys$channel_grp3[i], land_keys$land_class[i])
}))

land_rows <- land_rows %>%
  left_join(land_ci_rows, by = c("crop_unit", "channel_grp3", "land_class", "caste_cat")) %>%
  mutate(flag_df30 = !is.na(df_gap) & df_gap < 30,
         fragile = flag_n30 | flag_fsu30 | flag_df30)

write.csv(land_rows, file.path(RESULTS_DIR, "d8_gap_by_land.csv"), row.names = FALSE)
cat(sprintf("[OK] d8_gap_by_state.csv (%d rows), d8_gap_by_land.csv (%d rows)\n",
            nrow(state_rows), nrow(land_rows)))

cat("\nLot gradient, Local market (weighted mean price):\n")
print(as.data.frame(lot_out %>% filter(channel_grp3 == "Local market") %>%
  select(crop_unit, lot_q, caste_cat, n, median_qty, w_mean_price, gap_pct)))
cat("\nLot slope by caste, Local market:\n")
print(as.data.frame(slope_out %>% filter(channel_grp3 == "Local market") %>%
  select(crop_unit, caste_cat, n, slope, se_slope, slope_diff_vs_general, p_diff)))
cat("\n==============================================================================\n D8-3 LOT GRADIENT COMPLETE.\n==============================================================================\n")
