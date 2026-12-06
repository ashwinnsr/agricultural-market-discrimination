# d5_caste_channel_quantity_price.R  (T5)  -- table (d)
# Caste x channel: quantity sold and average realised unit value (Rs/kg).
# Headline = untrimmed sample. A trimmed robustness panel is written alongside.
source("00_conventions.R", echo = FALSE)
if (!exists("df_pw")) source("d0_sample.R", echo = FALSE)

cat("\n==============================================================================\n")
cat(" T5: CASTE x CHANNEL QUANTITY & PRICE (Paddy + Wheat)\n")
cat("==============================================================================\n")

build_t5 <- function(d) {
  cells <- d %>%
    group_by(crop_unit, caste_cat, channel_grp3) %>%
    summarise(
      n_txn   = n(),
      n_price = sum(!is.na(unit_price)),
      n_hh    = n_distinct(hh_id),
      n_fsu   = n_distinct(fsu_id),
      qty_kg  = sum(qty_sold, na.rm = TRUE),
      qty_wtd = sum(qty_sold * weight, na.rm = TRUE),
      value_rs = sum(val_major, na.rm = TRUE),
      value_wtd = sum(val_major * weight, na.rm = TRUE),
      mean_rs_kg = wmean(unit_price, weight),
      median_rs_kg = wmed(unit_price, weight),
      sd_rs_kg = wsd(unit_price, weight),
      p25 = wquant(unit_price, weight, 0.25),
      p75 = wquant(unit_price, weight, 0.75),
      .groups = "drop"
    ) %>%
    group_by(crop_unit) %>%
    mutate(
      pct_of_crop_qty     = round(100 * qty_kg / sum(qty_kg), 2),
      pct_of_crop_qty_wtd = round(100 * qty_wtd / sum(qty_wtd), 2),
      pct_of_crop_val_wtd = round(100 * value_wtd / sum(value_wtd), 2)
    ) %>%
    ungroup() %>%
    group_by(crop_unit, caste_cat) %>%
    mutate(
      pct_of_caste_qty     = round(100 * qty_kg / sum(qty_kg), 2),
      pct_of_caste_qty_wtd = round(100 * qty_wtd / sum(qty_wtd), 2)
    ) %>%
    ungroup() %>%
    mutate(flag_n30 = n_price < 30, row_type = "cell")

  caste_tot <- d %>%
    group_by(crop_unit, caste_cat) %>%
    summarise(n_txn = n(), n_price = sum(!is.na(unit_price)),
              n_hh = n_distinct(hh_id), qty_kg = sum(qty_sold, na.rm = TRUE),
              qty_wtd = sum(qty_sold * weight, na.rm = TRUE),
              value_rs = sum(val_major, na.rm = TRUE),
              value_wtd = sum(val_major * weight, na.rm = TRUE),
              mean_rs_kg = wmean(unit_price, weight),
              median_rs_kg = wmed(unit_price, weight), .groups = "drop") %>%
    group_by(crop_unit) %>%
    mutate(pct_of_crop_qty = round(100 * qty_kg / sum(qty_kg), 2),
           pct_of_crop_qty_wtd = round(100 * qty_wtd / sum(qty_wtd), 2),
           pct_of_crop_val_wtd = round(100 * value_wtd / sum(value_wtd), 2)) %>%
    ungroup() %>%
    mutate(channel_grp3 = "All channels", pct_of_caste_qty = 100,
           pct_of_caste_qty_wtd = 100, flag_n30 = n_price < 30,
           row_type = "caste_total", n_fsu = NA_integer_,
           sd_rs_kg = NA_real_, p25 = NA_real_, p75 = NA_real_)

  chan_tot <- d %>%
    group_by(crop_unit, channel_grp3) %>%
    summarise(n_txn = n(), n_price = sum(!is.na(unit_price)),
              n_hh = n_distinct(hh_id), qty_kg = sum(qty_sold, na.rm = TRUE),
              qty_wtd = sum(qty_sold * weight, na.rm = TRUE),
              value_rs = sum(val_major, na.rm = TRUE),
              value_wtd = sum(val_major * weight, na.rm = TRUE),
              mean_rs_kg = wmean(unit_price, weight),
              median_rs_kg = wmed(unit_price, weight), .groups = "drop") %>%
    group_by(crop_unit) %>%
    mutate(pct_of_crop_qty = round(100 * qty_kg / sum(qty_kg), 2),
           pct_of_crop_qty_wtd = round(100 * qty_wtd / sum(qty_wtd), 2),
           pct_of_crop_val_wtd = round(100 * value_wtd / sum(value_wtd), 2)) %>%
    ungroup() %>%
    mutate(caste_cat = "All castes", pct_of_caste_qty = 100,
           pct_of_caste_qty_wtd = 100, flag_n30 = n_price < 30,
           row_type = "channel_total", n_fsu = NA_integer_,
           sd_rs_kg = NA_real_, p25 = NA_real_, p75 = NA_real_)

  grand <- d %>%
    group_by(crop_unit) %>%
    summarise(n_txn = n(), n_price = sum(!is.na(unit_price)),
              n_hh = n_distinct(hh_id), qty_kg = sum(qty_sold, na.rm = TRUE),
              qty_wtd = sum(qty_sold * weight, na.rm = TRUE),
              value_rs = sum(val_major, na.rm = TRUE),
              value_wtd = sum(val_major * weight, na.rm = TRUE),
              mean_rs_kg = wmean(unit_price, weight),
              median_rs_kg = wmed(unit_price, weight), .groups = "drop") %>%
    mutate(caste_cat = "All castes", channel_grp3 = "All channels",
           pct_of_crop_qty = 100, pct_of_crop_qty_wtd = 100, pct_of_crop_val_wtd = 100,
           pct_of_caste_qty = 100, pct_of_caste_qty_wtd = 100,
           flag_n30 = FALSE, row_type = "grand_total", n_fsu = NA_integer_,
           sd_rs_kg = NA_real_, p25 = NA_real_, p75 = NA_real_)

  cols_A <- c("row_type", "crop_unit", "caste_cat", "channel_grp3", "n_txn", "n_price",
              "n_hh", "n_fsu", "qty_kg", "value_rs", "qty_wtd", "value_wtd",
              "pct_of_crop_qty", "pct_of_crop_qty_wtd", "pct_of_crop_val_wtd",
              "pct_of_caste_qty", "pct_of_caste_qty_wtd",
              "mean_rs_kg", "median_rs_kg", "sd_rs_kg", "p25", "p75", "flag_n30")
  bind_rows(cells, caste_tot, chan_tot, grand) %>% select(any_of(cols_A))
}

t5_cells <- build_t5(df_pw)
t5_trim  <- build_t5(df_pw %>% filter(trim_sample == 1))

write.csv(t5_cells, file.path(RESULTS_DIR, "d5_caste_channel_quantity_price.csv"), row.names = FALSE)
write.csv(t5_trim,  file.path(RESULTS_DIR, "d5_trim_robustness.csv"), row.names = FALSE)

cat(sprintf("\n[OK] T5 saved: d5_caste_channel_quantity_price.csv (%d rows)\n", nrow(t5_cells)))
cat(sprintf("[OK] T5 robustness: d5_trim_robustness.csv (%d rows)\n", nrow(t5_trim)))
print(as.data.frame(t5_cells %>% filter(row_type == "cell") %>%
  select(crop_unit, caste_cat, channel_grp3, n_txn, n_price, n_fsu,
         pct_of_crop_qty_wtd, mean_rs_kg)))
