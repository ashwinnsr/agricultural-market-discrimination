# d4_robustness.R
# Robustness of the descriptive unit-value claims: weighting, trimming, geography, support.

source("00_conventions.R", echo = FALSE)
if (!exists("df_d")) source("d0_crop_selection.R", echo = FALSE)

library(dplyr)
library(tidyr)

cat("\n==============================================================================\n")
cat(" D4: ROBUSTNESS OF DESCRIPTIVE CLAIMS\n")
cat("==============================================================================\n")

# ---- 1. Weighted vs unweighted gap (Wheat & Paddy, SC vs General, trader) ----
cat("\n[1] Weighted vs unweighted SC gap, Local Trader channel\n")

rob1 <- df_d %>%
  filter(channel_6cat == "Local Trader", caste_cat %in% c("General", "SC"),
         crop_unit %in% c("Wheat", "Paddy/rice"), !is.na(unit_price)) %>%
  group_by(crop_unit) %>%
  summarise(
    n        = n(),
    n_sc     = sum(caste_cat == "SC"),
    gap_wtd  = unit_value_gap(unit_price[caste_cat == "SC"], weight[caste_cat == "SC"],
                              unit_price[caste_cat == "General"], weight[caste_cat == "General"]),
    gap_unwtd = 100 * (mean(unit_price[caste_cat == "SC"]) / mean(unit_price[caste_cat == "General"]) - 1),
    .groups = "drop"
  )

write.csv(rob1, file.path(RESULTS_DIR, "d4_weighted_vs_unweighted.csv"), row.names = FALSE)
print(as.data.frame(rob1), row.names = FALSE)

# ---- 2. Trimmed (1-99 pct within crop) vs untrimmed -------------------------
cat("\n[2] Trimmed vs untrimmed unit-value gaps\n")

df_trim <- df_d %>%
  group_by(crop_unit) %>%
  mutate(
    p01 = quantile(unit_price, 0.01, na.rm = TRUE),
    p99 = quantile(unit_price, 0.99, na.rm = TRUE),
    keep = unit_price >= p01 & unit_price <= p99
  ) %>%
  ungroup()

rob2 <- df_trim %>%
  filter(keep, crop_unit %in% c("Wheat", "Paddy/rice"), channel_6cat == "Local Trader",
         caste_cat %in% c("General", "SC"), !is.na(unit_price)) %>%
  group_by(crop_unit) %>%
  summarise(
    n = n(),
    gap_trimmed = unit_value_gap(unit_price[caste_cat == "SC"], weight[caste_cat == "SC"],
                                 unit_price[caste_cat == "General"], weight[caste_cat == "General"]),
    .groups = "drop"
  ) %>%
  left_join(rob1 %>% select(crop_unit, gap_wtd), by = "crop_unit") %>%
  rename(gap_untrimmed = gap_wtd)

write.csv(rob2, file.path(RESULTS_DIR, "d4_trimmed_vs_untrimmed.csv"), row.names = FALSE)
print(as.data.frame(rob2), row.names = FALSE)

# ---- 3. Common support: n>=30 in both groups, by channel --------------------
cat("\n[3] Common-support cell counts (n>=30 both groups) by channel\n")

rob3 <- df_d %>%
  filter(crop_unit %in% c("Wheat", "Paddy/rice"), !is.na(channel_6cat)) %>%
  group_by(crop_unit, channel_6cat) %>%
  summarise(
    n_gen = sum(caste_cat == "General"),
    n_sc  = sum(caste_cat == "SC"),
    ok    = (n_gen >= 30 & n_sc >= 30),
    .groups = "drop"
  )

write.csv(rob3, file.path(RESULTS_DIR, "d4_common_support.csv"), row.names = FALSE)
print(as.data.frame(rob3), row.names = FALSE)

# ---- 4. Non-kg attrition note ------------------------------------------------
cat("\n[4] Non-kg filter attrition (from cleaning step 3) - selection margin\n")
nonkg_path <- file.path(RESULTS_DIR, "non_kg_filter_drops_by_state_caste.csv")
if (file.exists(nonkg_path)) {
  nonkg <- read.csv(nonkg_path)
  cat("Total non-kg rows dropped (all states):", sum(nonkg[, -1], na.rm = TRUE), "\n")
  cat("States with >100 dropped rows:\n")
  print(nonkg[rowSums(nonkg[, -1], na.rm = TRUE) > 100, ])
} else {
  cat("non_kg_filter_drops_by_state_caste.csv not found; skip.\n")
}

cat(sprintf("\n[OK] D4 outputs saved to %s/d4_*.csv\n", RESULTS_DIR))
