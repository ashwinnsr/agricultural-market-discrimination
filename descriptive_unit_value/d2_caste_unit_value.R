# d2_caste_unit_value.R
# Q2: Is there unit-value variation across caste groups, by crop?
# Descriptive only.

source("00_conventions.R", echo = FALSE)
if (!exists("df_d")) source("d0_crop_selection.R", echo = FALSE)

library(dplyr)
library(tidyr)
library(dunn.test)

cat("\n==============================================================================\n")
cat(" D2: CASTE x CROP UNIT-VALUE VARIATION (Q2)\n")
cat("==============================================================================\n")

df2 <- df_d %>%
  filter(!is.na(caste_cat), !is.na(unit_price), !is.na(weight), weight > 0)

# ---- Panel A: caste x crop unit-value distribution (raw) ---------------------
cat("\n[Panel A] Caste x crop unit-value distribution (survey-weighted, raw)\n")

panel_a <- df2 %>%
  group_by(crop_unit, caste_cat) %>%
  summarise(
    n       = n(),
    wmean   = round(wmean(unit_price, weight), 2),
    wmedian = round(wmed(unit_price, weight), 2),
    p10     = round(wquant(unit_price, weight, 0.10), 2),
    p90     = round(wquant(unit_price, weight, 0.90), 2),
    wsd     = round(wsd(unit_price, weight), 2),
    .groups = "drop"
  ) %>%
  mutate(cell_ok = adequate_cell(n, 30))

# Gap vs General per crop
panel_a <- panel_a %>%
  group_by(crop_unit) %>%
  mutate(
    gen_mean = wmean[match("General", caste_cat)],
    gap_vs_general_pct = round(100 * (wmean / gen_mean - 1), 1)
  ) %>%
  ungroup()

print(as.data.frame(panel_a %>% filter(crop_unit %in% c("Wheat", "Paddy/rice"))), row.names = FALSE)
write.csv(panel_a, file.path(RESULTS_DIR, "d2_caste_crop_unitvalue.csv"), row.names = FALSE)

# ---- Panel B: within-state (strips geography, incl. ST reversal) -------------
cat("\n[Panel B] Caste x crop gap, within-state demeaned\n")

gen_raw <- df2 %>%
  filter(caste_cat == "General") %>%
  group_by(crop_unit) %>%
  summarise(gen_raw_mean = wmean(unit_price, weight), .groups = "drop")

panel_b <- df2 %>%
  group_by(crop_unit, state) %>%
  mutate(state_mean = mean(unit_price, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(up_dm = unit_price - state_mean) %>%
  group_by(crop_unit, caste_cat) %>%
  summarise(n = n(), wmean_dm = wmean(up_dm, weight), .groups = "drop") %>%
  left_join(gen_raw, by = "crop_unit") %>%
  group_by(crop_unit) %>%
  mutate(
    gen_dm = wmean_dm[match("General", caste_cat)],
    gap_dm_pct = round(100 * (wmean_dm - gen_dm) / gen_raw_mean, 1)
  ) %>%
  ungroup() %>%
  mutate(wmean_dm = round(wmean_dm, 2), gap_dm_pct = round(gap_dm_pct, 1))

write.csv(panel_b, file.path(RESULTS_DIR, "d2_caste_gap_within_state.csv"), row.names = FALSE)
print(as.data.frame(panel_b %>% filter(crop_unit %in% c("Wheat", "Paddy/rice"))), row.names = FALSE)

# ---- Gap summary across crops (figure input) ---------------------------------
cat("\n[Summary] SC vs General gap across the 11 crops\n")

gap_summary <- panel_a %>%
  filter(caste_cat == "SC") %>%
  select(crop_unit, n, wmean, gen_mean, gap_vs_general_pct) %>%
  arrange(gap_vs_general_pct)

write.csv(gap_summary, file.path(RESULTS_DIR, "d2_sc_gap_across_crops.csv"), row.names = FALSE)
print(as.data.frame(gap_summary), row.names = FALSE)

# ---- Tests -------------------------------------------------------------------
cat("\n[Tests] KW + Dunn vs General + Mann-Whitney SC vs General, by crop\n")

kw_caste <- lapply(levels(df2$crop_unit), function(cu) {
  d <- df2 %>% filter(crop_unit == cu, !is.na(unit_price), !is.na(caste_cat))
  if (nrow(d) < 50 || n_distinct(d$caste_cat) < 2) return(NULL)
  kw <- kruskal.test(unit_price ~ caste_cat, data = d)
  data.frame(crop_unit = cu, n = nrow(d), chi2 = round(kw$statistic, 2),
             p = round(kw$p.value, 6),
             sig = ifelse(kw$p.value < 0.001, "***", ifelse(kw$p.value < 0.01, "**",
                   ifelse(kw$p.value < 0.05, "*", "n.s."))))
}) %>% bind_rows()

write.csv(kw_caste, file.path(RESULTS_DIR, "d2_caste_kw.csv"), row.names = FALSE)
print(as.data.frame(kw_caste), row.names = FALSE)

# Mann-Whitney SC vs General, rank-biserial
mw_sc <- lapply(levels(df2$crop_unit), function(cu) {
  d <- df2 %>% filter(crop_unit == cu, caste_cat %in% c("General", "SC"), !is.na(unit_price))
  n_gen <- sum(d$caste_cat == "General"); n_sc <- sum(d$caste_cat == "SC")
  if (n_gen < 2 || n_sc < 2) return(NULL)
  wt <- wilcox.test(unit_price ~ caste_cat, data = d, exact = FALSE)
  r  <- round(1 - (2 * wt$statistic) / (n_gen * n_sc), 3)
  data.frame(crop_unit = cu, n_Gen = n_gen, n_SC = n_sc,
             W = round(wt$statistic, 0), p = round(wt$p.value, 6), r_rb = r,
             effect = ifelse(abs(r) < 0.10, "negligible", ifelse(abs(r) < 0.30, "small",
                     ifelse(abs(r) < 0.50, "medium", "large"))),
             sig = ifelse(wt$p.value < 0.001, "***", ifelse(wt$p.value < 0.01, "**",
                   ifelse(wt$p.value < 0.05, "*", "n.s."))))
}) %>% bind_rows()

write.csv(mw_sc, file.path(RESULTS_DIR, "d2_caste_mw_sc.csv"), row.names = FALSE)
print(as.data.frame(mw_sc), row.names = FALSE)

cat(sprintf("\n[OK] D2 outputs saved to %s/d2_*.csv\n", RESULTS_DIR))
