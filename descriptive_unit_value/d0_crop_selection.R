# d0_crop_selection.R
# Pre-specified selection of the top-10 non-wheat/paddy crops by transaction count.
# Emits d0_crop_selection.csv (auditable) and stores SELECTED_CROPS globally.

source("00_conventions.R", echo = FALSE)

cat("\n==============================================================================\n")
cat(" D0a: TOP-10 CROP SELECTION (pre-specified rule, no pooled residual)\n")
cat("==============================================================================\n")

SELECTED_CROPS <- select_top_crops(df_final, n_select = 10, min_n = 100, min_channels = 2, chan_min = 30)

cat("\nSelected top-10 crops (rank, code, n, share%, channels OK, top state):\n")
print(as.data.frame(SELECTED_CROPS), row.names = FALSE)

# Name map: use crop_code as the label; if df_final carries a crop name, attach it.
if ("crop_name" %in% names(df_final)) {
  name_map <- df_final %>% distinct(crop_code, crop_name)
  SELECTED_CROPS <- SELECTED_CROPS %>%
    left_join(name_map, by = "crop_code")
}

write.csv(SELECTED_CROPS, file.path(RESULTS_DIR, "d0_crop_selection.csv"), row.names = FALSE)

# Global vector of selected codes for use by D1-D4
SELECTED_CODES <- SELECTED_CROPS$crop_code
assign("SELECTED_CODES", SELECTED_CODES, envir = .GlobalEnv)

# Build the analysis sample used by D1-D4: Wheat + Paddy/rice + top-10
df_d <- df_final %>%
  filter(crop_code %in% c("0101", "0106", SELECTED_CODES)) %>%
  mutate(
    crop_unit = case_when(
      crop_code == "0106" ~ "Wheat",
      crop_code == "0101" ~ "Paddy/rice",
      TRUE                ~ crop_code
    ),
    crop_unit = factor(crop_unit, levels = c("Wheat", "Paddy/rice", SELECTED_CODES))
  )

cat(sprintf("\nAnalysis sample: %d transactions across %d crop units (Wheat, Paddy/rice, top-10).\n",
            nrow(df_d), n_distinct(df_d$crop_unit)))
cat(sprintf("Excluded (non-selected) transactions: %d\n", nrow(df_final) - nrow(df_d)))

assign("df_d", df_d, envir = .GlobalEnv)
assign("SELECTED_CROPS", SELECTED_CROPS, envir = .GlobalEnv)

cat(sprintf("\n[OK] d0_crop_selection saved to %s/d0_crop_selection.csv\n", RESULTS_DIR))
