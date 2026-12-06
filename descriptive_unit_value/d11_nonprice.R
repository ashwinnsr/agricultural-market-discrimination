# d11_nonprice.R -- Step 6: non-price terms and debt interlinkage
#
# Block 6 column 11 records overall satisfaction with the sale:
#   1 satisfactory, 2 lower price, 3 delayed payment, 4 loan deduction,
#   5 faulty weighing, 9 others.
# Debt interlinkage is proxied by loan deduction at sale plus Block 13
# trader/dealer debt and the Block 14 "crop pre-pledged" reason.
#
# Outputs:
#   d11_satisfaction.csv     crop x channel x caste
#   d11_nonprice_gap.csv     crop x channel x contrast (pp gap vs General)
#   d11_debt_interlinkage.csv crop x channel x caste
source("00_conventions.R", echo = FALSE)
suppressPackageStartupMessages(library(survey))
options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = TRUE)

cf <- readRDS(file.path(RESULTS_DIR, "d8_crop_frame.rds"))
sel <- cf %>% filter(sold_any == 1, !is.na(channel_grp3))
sel$strat_id <- strat_id_of(sel)
sel <- sel %>% mutate(
  is_satisfied = as.integer(satisfaction_code == "1"),
  dissat_lower_price = as.integer(satisfaction_code == "2"),
  dissat_delayed_pay = as.integer(satisfaction_code == "3"),
  dissat_loan_deduct = as.integer(satisfaction_code == "4"),
  dissat_faulty_weigh = as.integer(satisfaction_code == "5")
)
sel$problems_index <- sel$dissat_lower_price + sel$dissat_delayed_pay +
  sel$dissat_faulty_weigh + sel$dissat_loan_deduct

cat("\n==============================================================================\n")
cat(" D11: NON-PRICE TERMS AND DEBT INTERLINKAGE\n")
cat("==============================================================================\n")

# ===========================================================================
# 1. Satisfaction profile
# ===========================================================================
cat("\n[1] Satisfaction by crop x channel x caste ...\n")
sat <- sel %>%
  group_by(crop_unit, channel_grp3, caste_cat) %>%
  summarise(
    n = n(), n_fsu = n_distinct(fsu_id),
    pct_satisfied = wpct(is_satisfied == 1, weight),
    pct_lower_price = wpct(dissat_lower_price == 1, weight),
    pct_delayed_pay = wpct(dissat_delayed_pay == 1, weight),
    pct_loan_deduct = wpct(dissat_loan_deduct == 1, weight),
    pct_faulty_weigh = wpct(dissat_faulty_weigh == 1, weight),
    problems_index_mean = wmean(problems_index, weight),
    .groups = "drop"
  ) %>%
  mutate(role = role_of(caste_cat), flag_n30 = n < 30, flag_fsu30 = n_fsu < 30)
write.csv(sat, file.path(RESULTS_DIR, "d11_satisfaction.csv"), row.names = FALSE)
cat(sprintf("[OK] d11_satisfaction.csv : %d rows\n", nrow(sat)))

# ===========================================================================
# 2. Design-based gaps vs General (LPM for pp, linear for the index)
# ===========================================================================
cat("[2] Non-price gaps vs General ...\n")
np_gap <- function(d, outcome, caste) {
  dd <- d %>% mutate(caste_cat = factor(caste_cat, levels = caste_levels)) %>% droplevels()
  if (!"General" %in% levels(dd$caste_cat) || sum(dd$caste_cat == caste) < 10) return(NULL)
  des <- svydesign(ids = ~fsu_id, strata = ~strat_id, weights = ~weight, data = dd, nest = TRUE)
  f <- as.formula(paste(outcome, "~ caste_cat"))
  mod <- tryCatch(svyglm(f, design = des), error = function(e) NULL)
  if (is.null(mod)) return(NULL)
  co <- coef(mod); nm <- paste0("caste_cat", caste)
  if (!nm %in% names(co)) return(NULL)
  v <- setNames(rep(0, length(co)), names(co)); v[nm] <- 1
  ct <- tryCatch(svycontrast(mod, v), error = function(e) NULL)
  if (is.null(ct)) return(NULL)
  dfs <- domain_df(dd, caste_cat)
  df_g <- max(1L, min(dfs$df_cell[dfs$caste_cat == caste], dfs$df_cell[dfs$caste_cat == "General"]))
  est <- as.numeric(coef(ct)); se <- as.numeric(SE(ct)); tc <- qt(0.975, df_g)
  tibble(outcome = outcome, gap = est, gap_ci_l = est - tc * se, gap_ci_u = est + tc * se,
         p_value = 2 * pt(-abs(est / se), df_g), df_gap = df_g,
         n_caste = sum(dd$caste_cat == caste), n_general = sum(dd$caste_cat == "General"))
}
gap_rows <- list()
for (cr in c("Paddy/rice", "Wheat")) for (ch in CHANNEL_GRP3_LEVELS) {
  d <- sel %>% filter(crop_unit == cr, channel_grp3 == ch)
  if (nrow(d) < 30) next
  for (ca in setdiff(caste_levels, "General")) for (oc in c("is_satisfied", "problems_index")) {
    g <- np_gap(d, oc, ca)
    if (!is.null(g)) gap_rows[[paste(cr, ch, ca, oc)]] <- g %>%
      mutate(crop_unit = cr, channel_grp3 = ch, caste_cat = ca,
             contrast = contrast_label(ca), role = role_of(ca))
  }
}
np_gaps <- bind_rows(gap_rows) %>%
  group_by(crop_unit) %>% mutate(p_holm_crop = p.adjust(p_value, "holm")) %>% ungroup() %>%
  mutate(flag_n30 = pmin(n_caste, n_general) < 30)
write.csv(np_gaps, file.path(RESULTS_DIR, "d11_nonprice_gap.csv"), row.names = FALSE)
cat(sprintf("[OK] d11_nonprice_gap.csv : %d rows\n", nrow(np_gaps)))

# ===========================================================================
# 3. Debt interlinkage
# ===========================================================================
cat("[3] Debt interlinkage ...\n")
debt <- sel %>%
  group_by(crop_unit, channel_grp3, caste_cat) %>%
  summarise(
    n = n(), n_fsu = n_distinct(fsu_id),
    pct_loan_deduct = wpct(dissat_loan_deduct == 1, weight),
    pct_trader_debt_survey = wpct(has_trader_debt_survey == 1, weight),
    pct_institutional_borrower = wpct(has_institutional == 1, weight),
    pct_informal_lender = wpct(has_informal_lender == 1, weight),
    pct_prepledged_reason = wpct(coalesce(reason_prepledged_c, 0L) == 1, weight),
    n_loan_deduct = sum(dissat_loan_deduct == 1),
    n_trader_debt = sum(has_trader_debt_survey == 1),
    n_both = sum(dissat_loan_deduct == 1 & has_trader_debt_survey == 1),
    .groups = "drop"
  ) %>%
  mutate(role = role_of(caste_cat), flag_n30 = n < 30, flag_fsu30 = n_fsu < 30,
         flag_small_events = n_both < 10)
write.csv(debt, file.path(RESULTS_DIR, "d11_debt_interlinkage.csv"), row.names = FALSE)
cat(sprintf("[OK] d11_debt_interlinkage.csv : %d rows\n", nrow(debt)))

cat("\nSatisfaction, paddy Local:\n")
print(as.data.frame(sat %>% filter(crop_unit == "Paddy/rice", channel_grp3 == "Local market") %>%
  select(caste_cat, n, pct_satisfied, pct_lower_price, pct_delayed_pay, pct_loan_deduct, pct_faulty_weigh, problems_index_mean)))
cat("\nNon-price gaps, paddy Local:\n")
print(as.data.frame(np_gaps %>% filter(crop_unit == "Paddy/rice", channel_grp3 == "Local market") %>%
  select(outcome, caste_cat, gap, gap_ci_l, gap_ci_u, p_value, p_holm_crop)))
cat("\n==============================================================================\n D11 NON-PRICE COMPLETE.\n==============================================================================\n")
