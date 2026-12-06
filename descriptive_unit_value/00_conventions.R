# 00_conventions.R
# Shared conventions for the descriptive unit-value analysis (D0-D12).
# Source this at the top of every D-script: source("00_conventions.R")

# ---- Paths -------------------------------------------------------------------
# RESULTS_DIR is normally supplied by code/cleaning/00_config.R (absolute path).
# Fallback: walk up from the current directory to the folder that holds code/results.
if (!exists("RESULTS_DIR", inherits = TRUE)) {
  .resolve_results_dir <- function(start = getwd()) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, "code", "results"))) {
        return(file.path(d, "code", "results"))
      }
      if (basename(d) == "code" && dir.exists(file.path(d, "results"))) {
        return(file.path(d, "results"))
      }
      parent <- dirname(d)
      if (identical(parent, d)) break
      d <- parent
    }
    if (dir.exists(file.path(start, "..", "results"))) {
      return(normalizePath(file.path(start, "..", "results"),
                           winslash = "/", mustWork = FALSE))
    }
    "results"
  }
  RESULTS_DIR <- .resolve_results_dir()
}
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

# ---- Household weight --------------------------------------------------------
# hh_weight is the Block 4 household multiplier and is constant within panel_id.
# One household has hh_weight == 0, so fall back to the transaction weight.
hh_weight_eff <- function(hh_weight, weight) {
  dplyr::if_else(!is.na(hh_weight) & hh_weight > 0, hh_weight, weight)
}

# ---- Caste factor (consistent ordering) -------------------------------------
caste_levels <- c("General", "OBC", "SC", "ST")

# ---- Paddy / Wheat constants -------------------------------------------------
PADDY_CODE <- "0101"
WHEAT_CODE <- "0106"
CROP_LABELS <- c("0101" = "Paddy/rice", "0106" = "Wheat")
crop_label <- function(code) unname(CROP_LABELS[as.character(code)])

# ---- 3-way channel grouping (distinct from channel_3cat) ---------------------
# Local market = local trader (01) + input dealer (03)
# Formal market = APMC mandi (02) + private processor (07) + contract sponsor (08)
# Institutional = cooperative (04) + government agency (05) + FPO (06)
# Code 09 (Others) -> NA (excluded; reported as footnote)
#
# agency_code is numeric in df_final, but coerce defensively so a character
# code such as "01" cannot silently return NA for every row.
channel_grp3 <- function(agency_code) {
  a <- suppressWarnings(as.numeric(as.character(agency_code)))
  dplyr::case_when(
    a %in% c(1, 3) ~ "Local market",
    a %in% c(2, 7, 8) ~ "Formal market",
    a %in% c(4, 5, 6) ~ "Institutional",
    TRUE ~ NA_character_
  )
}
CHANNEL_GRP3_LEVELS <- c("Local market", "Formal market", "Institutional")

AGENCY_LABELS <- c(
  "1" = "Local trader", "2" = "APMC mandi", "3" = "Input dealer",
  "4" = "Cooperative", "5" = "Government agency", "6" = "FPO",
  "7" = "Private processor", "8" = "Contract sponsor", "9" = "Other / unclassified"
)

# ---- Social-group roles for the SC-primary analysis --------------------------
# The group structure is fixed for this phase:
#   General = reference, OBC = second comparison, SC = primary, ST = contrast.
role_of <- function(caste) {
  dplyr::case_when(
    caste == "General" ~ "reference",
    caste == "OBC"     ~ "second",
    caste == "SC"      ~ "primary",
    caste == "ST"      ~ "contrast",
    TRUE               ~ NA_character_
  )
}
contrast_label <- function(caste) {
  dplyr::case_when(
    caste == "SC"  ~ "SC vs General (primary)",
    caste == "ST"  ~ "ST vs General (contrast)",
    caste == "OBC" ~ "OBC vs General (second)",
    TRUE           ~ NA_character_
  )
}

# ---- Survey design helpers (stratified two-stage design) --------------------
# Stratum = state x stratum x sub-stratum, exactly as in d6. One design per crop;
# domains are always taken with subset(), never by rebuilding svydesign().
strat_id_of <- function(df) {
  as.integer(factor(paste(df$state, df$stratum, df$substratumno, sep = "_")))
}
svy_design <- function(d, weights = ~weight) {
  d$strat_id <- strat_id_of(d)
  survey::svydesign(ids = ~fsu_id, strata = ~strat_id, weights = weights,
                    data = d, nest = TRUE)
}
# Domain cell degrees of freedom: PSUs minus strata inside the domain.
domain_df <- function(d, ...) {
  if (!"strat_id" %in% names(d)) d$strat_id <- strat_id_of(d)
  d %>%
    dplyr::group_by(...) %>%
    dplyr::summarise(n_fsu = dplyr::n_distinct(fsu_id),
                     n_str = dplyr::n_distinct(strat_id),
                     .groups = "drop") %>%
    dplyr::mutate(df_cell = pmax(n_fsu - n_str, 1L))
}

cat("[00_conventions] Loaded. RESULTS_DIR =", RESULTS_DIR, "\n")
