# 00_conventions.R
# Shared conventions for the descriptive unit-value analysis (D0-D4).
# Source this at the top of every D-script: source("00_conventions.R")

# ---- Paths -------------------------------------------------------------------
RESULTS_DIR <- if (dir.exists("../results")) "../results" else if (dir.exists("../../results")) "../../results" else "../../results"
dir.create(RESULTS_DIR, showWarnings = FALSE, recursive = TRUE)

# ---- Load analytic dataset ---------------------------------------------------
if (!exists("df_final")) {
  if (file.exists(file.path(RESULTS_DIR, "df_final.rds"))) {
    df_final <- readRDS(file.path(RESULTS_DIR, "df_final.rds"))
  } else {
    stop("df_final.rds not found. Run setup/dataloading/cleaning pipeline first.")
  }
}

library(dplyr)
library(tidyr)
library(Hmisc)

# ---- Survey weights -----------------------------------------------------------
# NSS 77 multiplier weights. df_final$weight = mlt / WEIGHT_DIVISOR (see 03_cleaning.r)
# All location/dispersion statistics below are SURVEY-WEIGHTED unless labelled.

# ---- Weighted helpers --------------------------------------------------------
wpct <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (sum(ok) == 0) return(NA_real_)
  weighted.mean(as.numeric(x[ok]), w[ok]) * 100
}
wmean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (sum(ok) == 0) return(NA_real_)
  weighted.mean(as.numeric(x[ok]), w[ok])
}
wmed <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (sum(ok) == 0) return(NA_real_)
  x <- x[ok]; w <- w[ok]
  ord <- order(x); x <- x[ord]; w <- w[ord]
  cum_w <- cumsum(w) / sum(w)
  x[which(cum_w >= 0.5)[1]]
}
wsd <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (sum(ok) < 2) return(NA_real_)
  x <- x[ok]; w <- w[ok]
  m <- weighted.mean(x, w)
  sqrt(sum(w * (x - m)^2) / sum(w))
}
wquant <- function(x, w, p) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (sum(ok) == 0) return(NA_real_)
  Hmisc::wtd.quantile(x[ok], weights = w[ok], probs = p, na.rm = TRUE)
}

# ---- Unit-value gap ----------------------------------------------------------
# gap = 100 * (wmean_marginalised / wmean_General - 1). Negative = disadvantage.
unit_value_gap <- function(x_m, w_m, x_g, w_g) {
  m <- wmean(x_m, w_m); g <- wmean(x_g, w_g)
  if (is.na(m) || is.na(g) || g == 0) return(NA_real_)
  100 * (m / g - 1)
}

# ---- Cell-size rule ----------------------------------------------------------
# Report every cell; flag n < 30; never silently drop.
adequate_cell <- function(n, threshold = 30) n >= threshold

# ---- Crop unit construction --------------------------------------------------
# crop_unit = named crop. Wheat and Paddy/rice are fixed; the remaining 10 are
# selected by unweighted transaction count (see d0_crop_selection.R).
# This function assumes df has crop_code. It does NOT filter; selection happens
# in d0 and the chosen codes are stored in SELECTED_CROPS (global).
build_crop_unit <- function(df, selected_codes) {
  df %>%
    mutate(
      crop_unit = case_when(
        crop_code == "0106" ~ "Wheat",
        crop_code == "0101" ~ "Paddy/rice",
        crop_code %in% selected_codes ~ crop_code,   # placeholder, relabelled below
        TRUE ~ NA_character_
      )
    )
}

# ---- Caste factor (consistent ordering) -------------------------------------
caste_levels <- c("General", "OBC", "SC", "ST")

# ---- Top-10 crop selection ---------------------------------------------------
# Returns a data.frame of the 10 selected crop codes with rank, n, share, states.
# Rule: rank non-wheat/paddy crop codes by unweighted transaction count;
# require n >= 100 and >= 2 channels with >= 30 obs; substitute next-ranked.
select_top_crops <- function(df, n_select = 10, min_n = 100, min_channels = 2, chan_min = 30) {
  counts <- df %>%
    filter(!crop_code %in% c("0101", "0106")) %>%
    group_by(crop_code) %>%
    summarise(
      n_trans  = n(),
      n_chan_ok = sum(table(channel_6cat) >= chan_min),
      .groups = "drop"
    ) %>%
    filter(n_trans >= min_n) %>%
    arrange(desc(n_trans))

  selected <- counts %>%
    filter(n_chan_ok >= min_channels) %>%
    slice_head(n = n_select)

  # Attach state profile
  selected <- selected %>%
    left_join(
      df %>%
        filter(crop_code %in% selected$crop_code) %>%
        group_by(crop_code) %>%
        summarise(
          top_state = names(sort(table(state), decreasing = TRUE))[1],
          n_states  = n_distinct(state),
          .groups = "drop"
        ),
      by = "crop_code"
    ) %>%
    mutate(
      rank   = row_number(),
      share  = round(100 * n_trans / nrow(df), 2)
    ) %>%
    select(rank, crop_code, n_trans, share, n_chan_ok, top_state, n_states)

  selected
}

cat("[00_conventions] Loaded. RESULTS_DIR =", RESULTS_DIR, "\n")
