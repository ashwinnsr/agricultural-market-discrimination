# d13_below_median.R
#
# Simple first-pass cross-tab for paddy and wheat:
#   * share of sellers (and, separately, cultivators) in each crop x season
#   * share of each social group whose major-disposal unit value is below the
#     crop x season weighted median
#
# Conventions:
#   * major disposal only (df_final is already the major-disposal seller file)
#   * weighted median from the seller file (transaction weights)
#   * sellers panel: denominator = paddy/wheat seller households in the season
#   * cultivators panel: denominator = paddy/wheat cultivator households in the
#     season (positive production, including non-sellers); price shares condition
#     on sale
#   * "Others" = General (NSS social group 9)
#   * thin cells are flagged, never dropped

source("00_conventions.R", echo = FALSE)
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(tidyr))

season_of <- function(v) {
  if_else(as.character(v) == "1", "Kharif", "Rabi")
}

# ---------------------------------------------------------------------------
# 1. Seller frame (df_final is seller-only, one major disposal per hh x crop x visit)
# ---------------------------------------------------------------------------
seller <- df_final %>%
  filter(crop_code %in% c(PADDY_CODE, WHEAT_CODE)) %>%
  mutate(
    crop_unit = factor(if_else(crop_code == PADDY_CODE, "Paddy/rice", "Wheat"),
                       levels = c("Paddy/rice", "Wheat")),
    visit = as.character(visit),
    season = factor(season_of(visit), levels = c("Kharif", "Rabi")),
    hh_eff = hh_weight_eff(hh_weight, weight),
    strat_id = strat_id_of(cur_data())
  )

stopifnot(!any(duplicated(seller[c("panel_id", "crop_unit", "visit")])))

# Weighted median of the major-disposal unit value, by crop x visit.
# Household weights are used throughout this table so that the median and the
# below-median shares rest on the same basis as the household shares.
med <- seller %>%
  group_by(crop_unit, visit) %>%
  summarise(median_price = wmed(unit_price, hh_eff), .groups = "drop")

seller <- seller %>%
  left_join(med, by = c("crop_unit", "visit")) %>%
  mutate(below_median = as.integer(unit_price < median_price))

# Share of sellers: distinct paddy/wheat seller households in the season.
den_s <- seller %>%
  distinct(season, visit, panel_id, .keep_all = TRUE) %>%
  group_by(season, visit) %>%
  summarise(total_hh_w = sum(hh_eff), .groups = "drop")

num_s <- seller %>%
  distinct(season, visit, crop_unit, panel_id, .keep_all = TRUE) %>%
  group_by(season, visit, crop_unit) %>%
  summarise(crop_hh_w = sum(hh_eff), .groups = "drop")

share_s <- num_s %>%
  left_join(den_s, by = c("season", "visit")) %>%
  mutate(panel = "Sellers", share_pct = 100 * crop_hh_w / total_hh_w)

cell_s <- seller %>%
  group_by(panel = "Sellers", season, visit, crop_unit, caste_cat) %>%
  summarise(
    share_below = wpct(below_median, hh_eff),
    n = n(),
    n_fsu = n_distinct(fsu_id),
    n_str = n_distinct(strat_id),
    .groups = "drop"
  )

# ---------------------------------------------------------------------------
# 2. Cultivator frame (producer denominator, includes non-sellers)
# ---------------------------------------------------------------------------
cf <- readRDS(file.path(RESULTS_DIR, "d8_crop_frame.rds")) %>%
  filter(produced == 1) %>%
  mutate(
    crop_unit = factor(crop_unit, levels = c("Paddy/rice", "Wheat")),
    visit = as.character(visit),
    season = factor(season_of(visit), levels = c("Kharif", "Rabi")),
    hh_eff = hh_weight_eff(hh_weight, weight),
    strat_id = strat_id_of(cur_data())
  )

stopifnot(!any(duplicated(cf[c("panel_id", "crop_unit", "visit")])))

cf <- cf %>%
  left_join(med, by = c("crop_unit", "visit")) %>%
  mutate(
    sold_with_price = as.integer(sold_any == 1 & !is.na(unit_price)),
    below_median = if_else(sold_with_price == 1,
                           as.integer(unit_price < median_price),
                           NA_integer_)
  )

den_c <- cf %>%
  distinct(season, visit, panel_id, .keep_all = TRUE) %>%
  group_by(season, visit) %>%
  summarise(total_hh_w = sum(hh_eff), .groups = "drop")

num_c <- cf %>%
  distinct(season, visit, crop_unit, panel_id, .keep_all = TRUE) %>%
  group_by(season, visit, crop_unit) %>%
  summarise(crop_hh_w = sum(hh_eff), .groups = "drop")

share_c <- num_c %>%
  left_join(den_c, by = c("season", "visit")) %>%
  mutate(panel = "Cultivators", share_pct = 100 * crop_hh_w / total_hh_w)

cell_c <- cf %>%
  filter(sold_with_price == 1) %>%
  group_by(panel = "Cultivators", season, visit, crop_unit, caste_cat) %>%
  summarise(
    share_below = wpct(below_median, hh_eff),
    n = n(),
    n_fsu = n_distinct(fsu_id),
    n_str = n_distinct(strat_id),
    .groups = "drop"
  )

# ---------------------------------------------------------------------------
# 3. Assemble long and wide outputs
# ---------------------------------------------------------------------------
cells <- bind_rows(cell_s, cell_c) %>%
  mutate(
    contrast = contrast_label(caste_cat),
    role = role_of(caste_cat),
    df_cell = pmax(n_fsu - n_str, 1L),
    flag_n30 = n < 30,
    flag_fsu30 = n_fsu < 30,
    flag_df30 = df_cell < 30,
    fragile = flag_n30 | flag_fsu30 | flag_df30
  ) %>%
  arrange(panel, season, crop_unit, factor(caste_cat, levels = caste_levels))

shares <- bind_rows(share_s, share_c) %>%
  select(panel, season, visit, crop_unit, share_pct)

long <- cells %>%
  left_join(shares, by = c("panel", "season", "visit", "crop_unit")) %>%
  left_join(med, by = c("crop_unit", "visit")) %>%
  select(panel, season, visit, crop_unit, caste_cat, role, contrast,
         share_pct, median_price, share_below, n, n_fsu, n_str, df_cell,
         flag_n30, flag_fsu30, flag_df30, fragile)

write.csv(long, file.path(RESULTS_DIR, "d13_below_median_long.csv"),
          row.names = FALSE)

wide <- long %>%
  select(panel, season, visit, crop_unit, caste_cat, share_pct, median_price,
         share_below, n, n_fsu, df_cell, fragile) %>%
  pivot_wider(
    names_from = caste_cat,
    values_from = c(share_below, n, n_fsu, df_cell, fragile),
    names_glue = "{caste_cat}_{.value}"
  ) %>%
  arrange(panel, season, crop_unit)

write.csv(wide, file.path(RESULTS_DIR, "d13_below_median_wide.csv"),
          row.names = FALSE)

cat("\n[d13] Wrote d13_below_median_long.csv and d13_below_median_wide.csv\n")
cat("\nWide table:\n")
print(as.data.frame(wide), digits = 3)
