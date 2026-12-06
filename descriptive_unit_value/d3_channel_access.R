# d3_channel_access.R  (T3)  -- table (b)
# Channel access for Paddy and Wheat: transaction shares, household reach
# (non-exclusive), intensity, plus a raw agency-code appendix panel.
# Exports BOTH unweighted and survey-weighted shares.
source("00_conventions.R", echo = FALSE)
if (!exists("df_pw")) source("d0_sample.R", echo = FALSE)

cat("\n==============================================================================\n")
cat(" T3: CHANNEL ACCESS (Paddy + Wheat)\n")
cat("==============================================================================\n")

# Panel A: disposal-record shares (unweighted + weighted)
t3_txn <- df_pw %>%
  group_by(crop_unit, channel_grp3) %>%
  summarise(
    n_txn    = n(),
    n_fsu    = n_distinct(fsu_id),
    qty_kg   = sum(qty_sold, na.rm = TRUE),
    value_rs = sum(val_major, na.rm = TRUE),
    qty_wtd  = sum(qty_sold * weight, na.rm = TRUE),
    value_wtd = sum(val_major * weight, na.rm = TRUE),
    txn_wtd  = sum(weight, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(crop_unit) %>%
  mutate(
    pct_txn   = round(100 * n_txn / sum(n_txn), 2),
    pct_qty   = round(100 * qty_kg / sum(qty_kg), 2),
    pct_value = round(100 * value_rs / sum(value_rs), 2),
    pct_txn_wtd   = round(100 * txn_wtd / sum(txn_wtd), 2),
    pct_qty_wtd   = round(100 * qty_wtd / sum(qty_wtd), 2),
    pct_value_wtd = round(100 * value_wtd / sum(value_wtd), 2)
  ) %>%
  ungroup() %>%
  mutate(panel = "A_transactions")

# Panel B: household reach (non-exclusive)
hh_w <- df_pw %>%
  group_by(crop_unit, hh_id) %>%
  summarise(hh_w = dplyr::first(hh_eff[!is.na(hh_eff)]), .groups = "drop")

hh_chan <- df_pw %>%
  distinct(crop_unit, hh_id, channel_grp3) %>%
  left_join(hh_w, by = c("crop_unit", "hh_id")) %>%
  group_by(crop_unit, channel_grp3) %>%
  summarise(n_hh = n_distinct(hh_id), hh_wtd = sum(hh_w, na.rm = TRUE), .groups = "drop")

hh_totals <- hh_w %>%
  group_by(crop_unit) %>%
  summarise(n_hh_total = n_distinct(hh_id),
            hh_wtd_total = sum(hh_w, na.rm = TRUE), .groups = "drop")

t3_hh <- hh_chan %>%
  left_join(hh_totals, by = "crop_unit") %>%
  mutate(
    pct_hh     = round(100 * n_hh / n_hh_total, 2),
    pct_hh_wtd = round(100 * hh_wtd / hh_wtd_total, 2),
    panel = "B_household_reach"
  )

# Panel C: intensity (unweighted + weighted)
t3_int <- df_pw %>%
  group_by(crop_unit, channel_grp3) %>%
  summarise(
    n_txn = n(),
    n_hh  = n_distinct(hh_id),
    n_fsu = n_distinct(fsu_id),
    qty_kg = sum(qty_sold, na.rm = TRUE),
    value_rs = sum(val_major, na.rm = TRUE),
    qty_wtd = sum(qty_sold * weight, na.rm = TRUE),
    value_wtd = sum(val_major * weight, na.rm = TRUE),
    hh_wtd = sum(hh_eff, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    kg_per_hh = round(qty_kg / n_hh, 1),
    kg_per_txn = round(qty_kg / n_txn, 1),
    value_per_hh = round(value_rs / n_hh, 0),
    kg_per_hh_wtd = round(qty_wtd / hh_wtd, 1),
    value_per_hh_wtd = round(value_wtd / hh_wtd, 0),
    panel = "C_intensity"
  )

# Panel D: raw agency appendix (8 codes, before collapsing to 3 groups)
t3_raw <- df_pw %>%
  group_by(crop_unit, agency_code) %>%
  summarise(
    n_txn    = n(),
    n_fsu    = n_distinct(fsu_id),
    qty_kg   = sum(qty_sold, na.rm = TRUE),
    value_rs = sum(val_major, na.rm = TRUE),
    txn_wtd  = sum(weight, na.rm = TRUE),
    qty_wtd  = sum(qty_sold * weight, na.rm = TRUE),
    value_wtd = sum(val_major * weight, na.rm = TRUE),
    .groups  = "drop"
  ) %>%
  group_by(crop_unit) %>%
  mutate(
    pct_txn   = round(100 * n_txn / sum(n_txn), 2),
    pct_qty   = round(100 * qty_kg / sum(qty_kg), 2),
    pct_value = round(100 * value_rs / sum(value_rs), 2),
    pct_txn_wtd   = round(100 * txn_wtd / sum(txn_wtd), 2),
    pct_qty_wtd   = round(100 * qty_wtd / sum(qty_wtd), 2),
    pct_value_wtd = round(100 * value_wtd / sum(value_wtd), 2)
  ) %>%
  ungroup() %>%
  mutate(
    agency_label = unname(AGENCY_LABELS[as.character(agency_code)]),
    panel = "D_raw_agency_appendix"
  )

# Harmonise
cols_txn <- c("panel", "crop_unit", "channel_grp3", "n_txn", "n_fsu",
              "pct_txn", "pct_qty", "pct_value",
              "pct_txn_wtd", "pct_qty_wtd", "pct_value_wtd",
              "qty_kg", "value_rs", "qty_wtd", "value_wtd")
cols_hh  <- c("panel", "crop_unit", "channel_grp3", "n_hh", "n_hh_total",
              "pct_hh", "hh_wtd", "hh_wtd_total", "pct_hh_wtd")
cols_int <- c("panel", "crop_unit", "channel_grp3", "n_txn", "n_hh", "n_fsu",
              "kg_per_hh", "kg_per_txn", "value_per_hh", "kg_per_hh_wtd", "value_per_hh_wtd")
cols_raw <- c("panel", "crop_unit", "agency_code", "agency_label", "n_txn", "n_fsu",
              "pct_txn", "pct_qty", "pct_value",
              "pct_txn_wtd", "pct_qty_wtd", "pct_value_wtd")

t3_all <- bind_rows(
  t3_txn %>% select(any_of(cols_txn)) %>% mutate(channel_grp3 = as.character(channel_grp3)),
  t3_hh  %>% select(any_of(cols_hh))  %>% mutate(channel_grp3 = as.character(channel_grp3)),
  t3_int %>% select(any_of(cols_int)) %>% mutate(channel_grp3 = as.character(channel_grp3)),
  t3_raw %>% select(any_of(cols_raw)) %>% mutate(channel_grp3 = NA_character_)
)

write.csv(t3_all, file.path(RESULTS_DIR, "d3_channel_access.csv"), row.names = FALSE)
cat(sprintf("\n[OK] T3 saved: %d rows -> d3_channel_access.csv\n", nrow(t3_all)))
print(as.data.frame(t3_txn %>% select(crop_unit, channel_grp3, n_txn,
                                      pct_txn, pct_txn_wtd, pct_qty_wtd, pct_value_wtd)))
