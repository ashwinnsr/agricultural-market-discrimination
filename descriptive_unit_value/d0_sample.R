# d0_sample.R
# Define the Paddy + Wheat analysis frame used by T1-T5.
# No top-10 selection (that was the RQ-phase rule); paddy and wheat are fixed.
source("00_conventions.R", echo = FALSE)

cat("\n==============================================================================\n")
cat(" D0: PADDY + WHEAT SAMPLE DEFINITION\n")
cat("==============================================================================\n")

if (!exists("df_final")) stop("df_final not loaded")

df_pw <- df_final %>%
  filter(crop_code %in% c(PADDY_CODE, WHEAT_CODE)) %>%
  mutate(
    crop_unit = factor(
      ifelse(crop_code == PADDY_CODE, "Paddy/rice", "Wheat"),
      levels = c("Paddy/rice", "Wheat")
    ),
    channel_grp3 = factor(channel_grp3(agency_code),
                          levels = CHANNEL_GRP3_LEVELS),
    hh_id = panel_id,
    # Household-level multiplier. hh_weight is constant within panel_id; one
    # household has hh_weight == 0, so fall back to the record weight.
    hh_eff = hh_weight_eff(hh_weight, weight),
    qty_other  = as.numeric(haven::zap_labels(b6q14)),
    val_other  = as.numeric(haven::zap_labels(b6q15)),
    qty_all    = as.numeric(haven::zap_labels(b6q16)),
    val_all    = as.numeric(haven::zap_labels(b6q17)),
    unit_price_other = dplyr::if_else(
      !is.na(qty_other) & qty_other > 0 & !is.na(val_other) & val_other > 0,
      val_other / qty_other, NA_real_
    )
  )

# ---- Assertions: fail loudly rather than silently produce NA channels -------
stopifnot(
  "channel_grp3 must not be NA (code 09 is dropped in cleaning)" =
    !anyNA(df_pw$channel_grp3),
  "unit_price must not be NA for paddy/wheat" =
    !anyNA(df_pw$unit_price),
  "fsu_id must not be NA" = !anyNA(df_pw$fsu_id),
  "hh_eff must be positive" = all(df_pw$hh_eff > 0, na.rm = TRUE)
)

cat(sprintf("\nSample: %d disposal records across %d households (panel_id).\n",
            nrow(df_pw), n_distinct(df_pw$hh_id)))
cat(sprintf("Trim-flagged rows retained in the untrimmed headline sample: %d\n",
            sum(df_pw$trim_sample == 0)))
cat("By crop:\n")
print(as.data.frame(df_pw %>%
  group_by(crop_unit) %>%
  summarise(transactions = n(),
            households   = n_distinct(hh_id),
            qty_kg       = sum(qty_sold, na.rm = TRUE),
            .groups = "drop")))
cat(sprintf("\nBy visit:\n"))
print(as.data.frame(df_pw %>%
  group_by(crop_unit, visit) %>%
  summarise(transactions = n(), households = n_distinct(hh_id), .groups = "drop")))

assign("df_pw", df_pw, envir = .GlobalEnv)
cat("\n[OK] df_pw assigned.\n")