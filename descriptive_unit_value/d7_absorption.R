# d7_absorption.R  (T7)  -- what absorbs the raw caste gap?
#
# Descriptive, not causal. Four diagnostics:
#   A. Absorption ladder: refit the within-channel caste gap adding controls one
#      at a time (visit -> state -> district -> land class -> lot size). If the
#      gap collapses, it was sorting, not a within-market penalty.
#   B. Agency-level gaps BEFORE collapsing to the 3 groups, so a "Local market"
#      gap cannot hide offsetting local-trader vs input-dealer gaps.
#   C. Leave-one-state-out: re-estimate the Local-market gaps dropping each
#      state in turn, to show no single state drives the headline.
#   D. Price-to-MSP: weighted distribution of price relative to the statutory
#      MSP by caste x channel (the policy anchor).
#
# Method: weighted least squares (weights = NSS multiplier/100) with
# FSU-clustered standard errors (fixest::feols). The ladder is a decomposition
# diagnostic; the headline gaps and their design-based intervals are in
# d6_uncertainty.R (svyglm + svycontrast). District FE is feasible here because
# feols handles high-dimensional fixed effects natively.
source("00_conventions.R", echo = FALSE)
if (!exists("df_pw")) source("d0_sample.R", echo = FALSE)

suppressPackageStartupMessages(library(fixest))

cat("\n==============================================================================\n")
cat(" T7: GAP ABSORPTION, AGENCY GAPS, LEAVE-ONE-STATE-OUT, PRICE-TO-MSP\n")
cat("==============================================================================\n")

# ---- Shared prep -------------------------------------------------------------
prep <- function(d) {
  d %>%
    mutate(
      caste_cat = factor(caste_cat, levels = caste_levels),
      channel_grp3 = factor(channel_grp3, levels = CHANNEL_GRP3_LEVELS),
      state_district = paste(state, district, sep = "_"),
      visit_f = factor(visit)
    )
}

# Within-channel gap of `caste` vs General, from an feols model.
# gap = b_caste + b_caste:channel (channel = Local is the omitted base).
fe_gap <- function(mod, caste, channel) {
  cf <- coef(mod)
  nm_main <- paste0("caste_cat", caste)
  est <- unname(cf[nm_main])
  if (channel != CHANNEL_GRP3_LEVELS[1]) {
    nm_int <- paste0("caste_cat", caste, ":channel_grp3", channel)
    est <- est + unname(cf[nm_int])
  }
  V <- vcov(mod)
  idx_main <- match(nm_main, names(cf))
  if (channel != CHANNEL_GRP3_LEVELS[1]) {
    nm_int <- paste0("caste_cat", caste, ":channel_grp3", channel)
    idx_int <- match(nm_int, names(cf))
    se <- sqrt(V[idx_main, idx_main] + V[idx_int, idx_int] + 2 * V[idx_main, idx_int])
  } else {
    se <- sqrt(V[idx_main, idx_main])
  }
  list(est = est, se = se)
}

# ---------------------------------------------------------------------------
# A. Absorption ladder
# ---------------------------------------------------------------------------
cat("\n[A] Absorption ladder (within-channel caste gap, controls added) ...\n")

ladder_specs <- list(
  list(step = "L0_raw",      label = "Raw (caste x channel)", fml = log(unit_price) ~ caste_cat * channel_grp3),
  list(step = "L1_visit",    label = "+ Visit FE",            fml = log(unit_price) ~ caste_cat * channel_grp3 | visit_f),
  list(step = "L2_state",    label = "+ State FE",            fml = log(unit_price) ~ caste_cat * channel_grp3 | visit_f + state),
  list(step = "L3_district", label = "+ District FE",         fml = log(unit_price) ~ caste_cat * channel_grp3 | visit_f + state_district),
  list(step = "L4_land",     label = "+ Land class FE",       fml = log(unit_price) ~ caste_cat * channel_grp3 | visit_f + state_district + land_class),
  list(step = "L5_lot_size", label = "+ Lot size (log kg)",   fml = log(unit_price) ~ caste_cat * channel_grp3 + log_qty_sold | visit_f + state_district + land_class)
)

ladder_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  d <- prep(df_pw %>% filter(crop_unit == cr))
  for (spec in ladder_specs) {
    mod <- tryCatch(
      feols(spec$fml, data = d, weights = ~weight, cluster = ~fsu_id),
      error = function(e) NULL
    )
    if (is.null(mod)) {
      cat(sprintf("   [skip] %s / %s\n", cr, spec$step))
      next
    }
    for (ch in CHANNEL_GRP3_LEVELS) {
      for (ca in setdiff(caste_levels, "General")) {
        g <- fe_gap(mod, ca, ch)
        ladder_rows[[length(ladder_rows) + 1]] <- tibble(
          crop_unit = cr, step = spec$step, step_label = spec$label,
          channel_grp3 = ch, caste_cat = ca,
          gap_pct  = 100 * (exp(g$est) - 1),
          gap_ci_l = 100 * (exp(g$est - 1.96 * g$se) - 1),
          gap_ci_u = 100 * (exp(g$est + 1.96 * g$se) - 1),
          se_log = g$se
        )
      }
    }
    cat(sprintf("   %s / %s done\n", cr, spec$step))
  }
}
ladder <- bind_rows(ladder_rows) %>% arrange(crop_unit, channel_grp3, caste_cat, step)
write.csv(ladder, file.path(RESULTS_DIR, "d7_absorption_ladder.csv"), row.names = FALSE)
cat(sprintf("[OK] d7_absorption_ladder.csv : %d rows\n", nrow(ladder)))

cat("\nLocal-market gap by ladder step (%):\n")
print(as.data.frame(ladder %>%
  filter(channel_grp3 == "Local market") %>%
  select(crop_unit, caste_cat, step, gap_pct) %>%
  tidyr::pivot_wider(names_from = step, values_from = gap_pct)))

# ---------------------------------------------------------------------------
# B. Agency-level gaps BEFORE collapsing to 3 groups
# ---------------------------------------------------------------------------
cat("\n[B] Agency-level gaps (8 agency codes, caste vs General) ...\n")

agency_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  d <- prep(df_pw %>% filter(crop_unit == cr)) %>%
    mutate(agency_f = factor(agency_code))
  mod <- tryCatch(
    feols(log(unit_price) ~ caste_cat * agency_f | visit_f, data = d,
          weights = ~weight, cluster = ~fsu_id),
    error = function(e) NULL
  )
  if (is.null(mod)) next
  cf <- coef(mod); V <- vcov(mod)
  base_ag <- levels(d$agency_f)[1]
  for (ag in levels(d$agency_f)) {
    for (ca in setdiff(caste_levels, "General")) {
      nm_main <- paste0("caste_cat", ca)
      est <- unname(cf[nm_main]); idx_main <- match(nm_main, names(cf))
      if (ag != base_ag) {
        nm_int <- paste0("caste_cat", ca, ":agency_f", ag)
        if (nm_int %in% names(cf)) {
          est <- est + unname(cf[nm_int]); idx_int <- match(nm_int, names(cf))
          se <- sqrt(V[idx_main, idx_main] + V[idx_int, idx_int] + 2 * V[idx_main, idx_int])
        } else {
          se <- sqrt(V[idx_main, idx_main])
        }
      } else {
        se <- sqrt(V[idx_main, idx_main])
      }
      n_cell <- sum(d$caste_cat == ca & d$agency_f == ag, na.rm = TRUE)
      agency_rows[[length(agency_rows) + 1]] <- tibble(
        crop_unit = cr, agency_code = as.numeric(as.character(ag)),
        agency_label = unname(AGENCY_LABELS[as.character(ag)]),
        caste_cat = ca, n_txn = n_cell,
        gap_pct = 100 * (exp(est) - 1),
        gap_ci_l = 100 * (exp(est - 1.96 * se) - 1),
        gap_ci_u = 100 * (exp(est + 1.96 * se) - 1)
      )
    }
  }
}
agency <- bind_rows(agency_rows)
write.csv(agency, file.path(RESULTS_DIR, "d7_agency_gaps.csv"), row.names = FALSE)
cat(sprintf("[OK] d7_agency_gaps.csv : %d rows\n", nrow(agency)))

# ---------------------------------------------------------------------------
# C. Leave-one-state-out (Local-market gaps)
# ---------------------------------------------------------------------------
cat("\n[C] Leave-one-state-out on Local-market gaps ...\n")

loso_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  d_all <- prep(df_pw %>% filter(crop_unit == cr))
  states <- sort(unique(d_all$state))
  for (st in c("__FULL__", states)) {
    d <- if (st == "__FULL__") d_all else d_all %>% filter(state != st)
    mod <- tryCatch(
      feols(log(unit_price) ~ caste_cat * channel_grp3 | visit_f,
            data = d, weights = ~weight, cluster = ~fsu_id),
      error = function(e) NULL
    )
    if (is.null(mod)) next
    for (ca in setdiff(caste_levels, "General")) {
      g <- fe_gap(mod, ca, "Local market")
      loso_rows[[length(loso_rows) + 1]] <- tibble(
        crop_unit = cr, dropped_state = st, caste_cat = ca,
        gap_pct = 100 * (exp(g$est) - 1)
      )
    }
  }
}
loso <- bind_rows(loso_rows)
write.csv(loso, file.path(RESULTS_DIR, "d7_loso_local_gap.csv"), row.names = FALSE)
cat(sprintf("[OK] d7_loso_local_gap.csv : %d rows\n", nrow(loso)))

cat("\nLocal-market gap: full sample vs leave-one-state-out range (%):\n")
print(as.data.frame(loso %>%
  group_by(crop_unit, caste_cat) %>%
  summarise(full = gap_pct[dropped_state == "__FULL__"],
            min  = min(gap_pct[dropped_state != "__FULL__"]),
            max  = max(gap_pct[dropped_state != "__FULL__"]),
            .groups = "drop")))

# ---------------------------------------------------------------------------
# D. Price-to-MSP by caste x channel
# ---------------------------------------------------------------------------
cat("\n[D] Price-to-MSP distribution by caste x channel ...\n")

msp_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) {
  d <- df_pw %>% filter(crop_unit == cr, is_msp_crop)
  if (nrow(d) == 0) next
  for (ch in CHANNEL_GRP3_LEVELS) {
    for (ca in caste_levels) {
      dc <- d %>% filter(channel_grp3 == ch, caste_cat == ca)
      if (nrow(dc) == 0) next
      msp_rows[[length(msp_rows) + 1]] <- tibble(
        crop_unit = cr, channel_grp3 = ch, caste_cat = ca,
        n_txn = nrow(dc),
        mean_ratio   = wmean(dc$price_to_msp, dc$weight),
        median_ratio = wmed(dc$price_to_msp, dc$weight),
        pct_below_msp = wpct(dc$msp_band == "Below MSP", dc$weight),
        pct_at_msp    = wpct(dc$msp_band == "At MSP", dc$weight),
        pct_above_msp = wpct(dc$msp_band == "Above MSP", dc$weight)
      )
    }
  }
}
msp_out <- bind_rows(msp_rows)
write.csv(msp_out, file.path(RESULTS_DIR, "d7_price_to_msp.csv"), row.names = FALSE)
cat(sprintf("[OK] d7_price_to_msp.csv : %d rows\n", nrow(msp_out)))

cat("\nWeighted mean price / MSP, Local market:\n")
print(as.data.frame(msp_out %>%
  filter(channel_grp3 == "Local market") %>%
  select(crop_unit, caste_cat, n_txn, mean_ratio, median_ratio,
         pct_below_msp, pct_at_msp, pct_above_msp)))

cat("\n==============================================================================\n")
cat(" D7 COMPLETE.\n")
cat("==============================================================================\n")
