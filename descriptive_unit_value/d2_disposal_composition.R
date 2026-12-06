# d2_disposal_composition.R  (T2)  -- table (a)
# Disposal composition for Paddy and Wheat: quantity and value split between
# major disposal (col 12/13) and other disposals (col 14/15), with realised Rs/kg.
# Both unweighted and survey-weighted ratio-of-sums are exported, so the
# "other-disposal discount" is reproducible from a CSV.
source("00_conventions.R", echo = FALSE)
if (!exists("df_pw")) source("d0_sample.R", echo = FALSE)

cat("\n==============================================================================\n")
cat(" T2: DISPOSAL COMPOSITION (Paddy + Wheat)\n")
cat("==============================================================================\n")

summarise_disposal <- function(d) {
  d %>%
    summarise(
      n_entries      = n(),
      n_with_sale    = sum(qty_all > 0, na.rm = TRUE),
      qty_total_kg   = sum(qty_all, na.rm = TRUE),
      qty_major_kg   = sum(qty_major, na.rm = TRUE),
      qty_other_kg   = sum(qty_other, na.rm = TRUE),
      value_total_rs = sum(val_all, na.rm = TRUE),
      value_major_rs = sum(val_major, na.rm = TRUE),
      value_other_rs = sum(val_other, na.rm = TRUE),
      n_with_other   = sum(!is.na(qty_other) & qty_other > 0, na.rm = TRUE),
      qty_total_w    = sum(qty_all * weight, na.rm = TRUE),
      qty_major_w    = sum(qty_major * weight, na.rm = TRUE),
      qty_other_w    = sum(qty_other * weight, na.rm = TRUE),
      value_total_w  = sum(val_all * weight, na.rm = TRUE),
      value_major_w  = sum(val_major * weight, na.rm = TRUE),
      value_other_w  = sum(val_other * weight, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      pct_qty_major  = round(100 * qty_major_kg / qty_total_kg, 2),
      pct_qty_other  = round(100 * qty_other_kg / qty_total_kg, 2),
      pct_val_major  = round(100 * value_major_rs / value_total_rs, 2),
      pct_val_other  = round(100 * value_other_rs / value_total_rs, 2),
      rs_kg_all      = round(value_total_rs / qty_total_kg, 2),
      rs_kg_major    = round(value_major_rs / qty_major_kg, 2),
      rs_kg_other    = round(value_other_rs / qty_other_kg, 2),
      rs_kg_all_w    = round(value_total_w / qty_total_w, 2),
      rs_kg_major_w  = round(value_major_w / qty_major_w, 2),
      rs_kg_other_w  = round(value_other_w / qty_other_w, 2),
      # Discount of "other" relative to "major" (NOT relative to "all",
      # which mechanically contains other). Negative = other realises less.
      disc_other_vs_major_unw = round(100 * (rs_kg_other / rs_kg_major - 1), 2),
      disc_other_vs_major_w   = round(100 * (rs_kg_other_w / rs_kg_major_w - 1), 2),
      avg_sale_value_per_txn = round(value_total_rs / n_with_sale, 0)
    )
}

# Panel A: by crop x visit
t2_visit <- df_pw %>% group_by(crop_unit, visit) %>% summarise_disposal() %>%
  mutate(panel = "A_visit", visit = as.character(visit))

# Panel B: by crop (total)
t2_crop <- df_pw %>% group_by(crop_unit) %>% summarise_disposal() %>%
  mutate(panel = "B_crop_total", visit = "All")

# Panel C: reconciliation check (q12 + q14 vs q16)
t2_recon <- df_pw %>%
  group_by(crop_unit) %>%
  summarise(
    sum_q12 = sum(qty_major, na.rm = TRUE),
    sum_q14 = sum(qty_other, na.rm = TRUE),
    sum_q16 = sum(qty_all, na.rm = TRUE),
    diff_q12q14_vs_q16 = sum(qty_major, na.rm = TRUE) + sum(qty_other, na.rm = TRUE) - sum(qty_all, na.rm = TRUE),
    n_bad_rows = sum(abs((qty_major + coalesce(qty_other, 0)) - qty_all) > 1e-6, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(panel = "C_reconciliation", visit = "All")

cols <- c("panel", "crop_unit", "visit", "n_entries", "n_with_sale",
          "qty_total_kg", "qty_major_kg", "pct_qty_major", "qty_other_kg", "pct_qty_other",
          "value_total_rs", "value_major_rs", "pct_val_major", "value_other_rs", "pct_val_other",
          "rs_kg_all", "rs_kg_major", "rs_kg_other",
          "rs_kg_all_w", "rs_kg_major_w", "rs_kg_other_w",
          "disc_other_vs_major_unw", "disc_other_vs_major_w",
          "avg_sale_value_per_txn", "n_with_other",
          "sum_q12", "sum_q14", "sum_q16", "diff_q12q14_vs_q16", "n_bad_rows")

t2_all <- bind_rows(
  t2_visit %>% select(any_of(cols)),
  t2_crop  %>% select(any_of(cols)),
  t2_recon %>% select(any_of(cols))
)

write.csv(t2_all, file.path(RESULTS_DIR, "d2_disposal_composition.csv"), row.names = FALSE)
cat(sprintf("\n[OK] T2 saved: %d rows -> d2_disposal_composition.csv\n", nrow(t2_all)))
print(as.data.frame(t2_crop %>% select(crop_unit, n_entries, qty_total_kg, pct_qty_major,
                                       rs_kg_all_w, rs_kg_major_w, rs_kg_other_w,
                                       disc_other_vs_major_w)))
print(as.data.frame(t2_recon %>% select(crop_unit, diff_q12q14_vs_q16, n_bad_rows)))
