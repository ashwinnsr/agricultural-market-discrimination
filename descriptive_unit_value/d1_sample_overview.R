# d1_sample_overview.R  (T1)
# Basic sample overview for Paddy and Wheat: counts, households, quantity, value,
# unit values, and a small state-concentration panel.
# Basis: MAJOR disposal only (qty_major / val_major). All-disposal reconciliation
# lives in T2 (d2_disposal_composition.R).
source("00_conventions.R", echo = FALSE)
if (!exists("df_pw")) source("d0_sample.R", echo = FALSE)

cat("\n==============================================================================\n")
cat(" T1: SAMPLE OVERVIEW (Paddy + Wheat, major disposal)\n")
cat("==============================================================================\n")

# Household weight table (one row per panel_id x crop)
hh_w <- df_pw %>%
  group_by(crop_unit, hh_id) %>%
  summarise(hh_w = dplyr::first(hh_eff[!is.na(hh_eff)]), .groups = "drop")

# Panel A: crop x visit
t1_visit <- df_pw %>%
  group_by(crop_unit, visit) %>%
  summarise(
    transactions = n(),
    households   = n_distinct(hh_id),
    qty_kg       = sum(qty_sold, na.rm = TRUE),
    value_rs     = sum(val_major, na.rm = TRUE),
    mean_rs_kg   = wmean(unit_price, weight),
    median_rs_kg = wmed(unit_price, weight),
    rs_kg_ratio_sums_w   = sum(val_major * weight, na.rm = TRUE) / sum(qty_sold * weight, na.rm = TRUE),
    rs_kg_ratio_sums_unw = sum(val_major, na.rm = TRUE) / sum(qty_sold, na.rm = TRUE),
    .groups = "drop"
  )

hh_w_visit <- df_pw %>%
  distinct(crop_unit, hh_id, visit) %>%
  left_join(hh_w, by = c("crop_unit", "hh_id")) %>%
  group_by(crop_unit, visit) %>%
  summarise(households_wtd = sum(hh_w, na.rm = TRUE), .groups = "drop")

t1_visit <- t1_visit %>%
  left_join(hh_w_visit, by = c("crop_unit", "visit")) %>%
  mutate(panel = "A_visit", visit = as.character(visit))

# Panel B: crop totals
t1_crop <- df_pw %>%
  group_by(crop_unit) %>%
  summarise(
    transactions = n(),
    households   = n_distinct(hh_id),
    qty_kg       = sum(qty_sold, na.rm = TRUE),
    value_rs     = sum(val_major, na.rm = TRUE),
    mean_rs_kg   = wmean(unit_price, weight),
    median_rs_kg = wmed(unit_price, weight),
    rs_kg_ratio_sums_w   = sum(val_major * weight, na.rm = TRUE) / sum(qty_sold * weight, na.rm = TRUE),
    rs_kg_ratio_sums_unw = sum(val_major, na.rm = TRUE) / sum(qty_sold, na.rm = TRUE),
    .groups = "drop"
  )

hh_w_crop <- hh_w %>%
  group_by(crop_unit) %>%
  summarise(households_wtd = sum(hh_w, na.rm = TRUE), .groups = "drop")

t1_crop <- t1_crop %>%
  left_join(hh_w_crop, by = "crop_unit") %>%
  mutate(panel = "B_crop_total", visit = "All",
         pct_of_all_qty = round(100 * qty_kg / sum(qty_kg), 2))

# Panel C: top-5 states by quantity
t1_state <- df_pw %>%
  group_by(crop_unit, state) %>%
  summarise(
    transactions = n(),
    households   = n_distinct(hh_id),
    qty_kg       = sum(qty_sold, na.rm = TRUE),
    value_rs     = sum(val_major, na.rm = TRUE),
    mean_rs_kg   = wmean(unit_price, weight),
    .groups = "drop"
  ) %>%
  group_by(crop_unit) %>%
  arrange(desc(qty_kg), .by_group = TRUE) %>%
  mutate(rank = row_number()) %>%
  filter(rank <= 5) %>%
  ungroup() %>%
  mutate(panel = "C_top5_states", visit = NA_character_,
         households_wtd = NA_real_, median_rs_kg = NA_real_,
         rs_kg_ratio_sums_w = NA_real_, rs_kg_ratio_sums_unw = NA_real_)

# Harmonise and write
cols <- c("panel", "crop_unit", "visit", "transactions", "households", "households_wtd",
          "qty_kg", "value_rs", "mean_rs_kg", "median_rs_kg",
          "rs_kg_ratio_sums_w", "rs_kg_ratio_sums_unw", "pct_of_all_qty")

t1_all <- bind_rows(
  t1_visit %>% select(any_of(cols)),
  t1_crop  %>% select(any_of(cols)),
  t1_state %>% select(any_of(cols))
)

write.csv(t1_all, file.path(RESULTS_DIR, "d1_sample_overview.csv"), row.names = FALSE)
cat(sprintf("\n[OK] T1 saved: %d rows -> d1_sample_overview.csv\n", nrow(t1_all)))
print(as.data.frame(t1_crop %>% select(crop_unit, transactions, households, households_wtd,
                                       qty_kg, value_rs, mean_rs_kg,
                                       rs_kg_ratio_sums_w, rs_kg_ratio_sums_unw, pct_of_all_qty)))
