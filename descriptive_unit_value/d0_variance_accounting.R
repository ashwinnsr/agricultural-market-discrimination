# d0_variance_accounting.R
# Descriptive variance accounting ladder on ln(unit value).
# How much of unit-value variation is crop, geography, channel, caste?
# Purely descriptive: no causal claim.

source("00_conventions.R", echo = FALSE)
if (!exists("df_d")) source("d0_crop_selection.R", echo = FALSE)

library(fixest)

cat("\n==============================================================================\n")
cat(" D0b: VARIANCE ACCOUNTING LADDER (weighted, ln unit value)\n")
cat("==============================================================================\n")

run_ladder <- function(df_sub, label) {
  df_sub <- df_sub %>%
    filter(!is.na(log_unit_price), !is.na(weight), weight > 0, !is.na(fsu_id)) %>%
    { rownames(.) <- NULL; . } %>%
    mutate(
      crop_f  = factor(crop_unit),
      state_f = factor(state),
      chan_f  = factor(channel_6cat),
      caste_f = factor(caste_cat, levels = caste_levels)
    )

  # Weighted total variance of ln(unit value)
  total_var <- wsd(df_sub$log_unit_price, df_sub$weight)^2

  multi_crop <- n_distinct(df_sub$crop_unit) > 1

  if (multi_crop) {
    specs <- list(
      "1. null (intercept only)"              = "log_unit_price ~ 1",
      "2. + crop_unit"                        = "log_unit_price ~ crop_f",
      "3. + state (geography)"                = "log_unit_price ~ crop_f + state_f",
      "4. + channel"                          = "log_unit_price ~ crop_f + state_f + chan_f",
      "5. + caste"                            = "log_unit_price ~ crop_f + state_f + chan_f + caste_f",
      "6. + caste x channel"                  = "log_unit_price ~ crop_f + state_f + chan_f * caste_f"
    )
  } else {
    specs <- list(
      "1. null (intercept only)"              = "log_unit_price ~ 1",
      "2. + state (geography)"                = "log_unit_price ~ state_f",
      "3. + channel"                          = "log_unit_price ~ state_f + chan_f",
      "4. + caste"                            = "log_unit_price ~ state_f + chan_f + caste_f",
      "5. + caste x channel"                  = "log_unit_price ~ state_f + chan_f * caste_f"
    )
  }

  # Weighted variance helper (survey weights)
  wvar <- function(x, w) {
    ok <- !is.na(x) & !is.na(w) & w > 0
    if (sum(ok) < 2) return(NA_real_)
    x <- x[ok]; w <- w[ok]
    m <- weighted.mean(x, w)
    sum(w * (x - m)^2) / sum(w)
  }

  total_var <- wvar(df_sub$log_unit_price, df_sub$weight)

  rows <- list()
  prev_r2 <- 0
  for (nm in names(specs)) {
    fmla <- as.formula(specs[[nm]])
    m <- tryCatch(
      feols(fmla, data = df_sub, weights = ~weight, cluster = ~fsu_id),
      error = function(e) NULL
    )
    if (is.null(m)) {
      rows[[length(rows) + 1]] <- data.frame(step = nm, r2 = NA, incr = NA, n = nrow(df_sub))
      next
    }
    res <- residuals(m)
    # align weights to residuals (feols drops NA rows)
    w_aligned <- df_sub$weight[as.numeric(names(res))]
    if (is.null(w_aligned) || length(w_aligned) != length(res)) {
      # fallback: use model weights attribute
      w_aligned <- as.numeric(m$weights)
    }
    resid_var <- wvar(res, w_aligned)
    r2 <- 1 - resid_var / total_var
    rows[[length(rows) + 1]] <- data.frame(
      step = nm,
      r2   = round(r2, 4),
      incr = round(r2 - prev_r2, 4),
      n    = nrow(df_sub)
    )
    prev_r2 <- r2
  }

  out <- bind_rows(rows)
  out$sample <- label
  out
}

# Full sample + two focal crops
ladder_all    <- run_ladder(df_d, "All 12 crop units")
ladder_wheat  <- run_ladder(df_d %>% filter(crop_unit == "Wheat"),  "Wheat only")
ladder_paddy  <- run_ladder(df_d %>% filter(crop_unit == "Paddy/rice"), "Paddy/rice only")

ladder_combined <- bind_rows(ladder_all, ladder_wheat, ladder_paddy)

cat("\nVariance accounting ladder (weighted R2, ln unit value):\n")
print(as.data.frame(ladder_combined), row.names = FALSE)

write.csv(ladder_combined, file.path(RESULTS_DIR, "d0_variance_ladder.csv"), row.names = FALSE)

# Save the residual-variance version too (robust to FE coding differences)
cat(sprintf("\n[OK] d0_variance_ladder saved to %s/d0_variance_ladder.csv\n", RESULTS_DIR))
