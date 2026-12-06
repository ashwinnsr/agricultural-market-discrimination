# ==============================================================================
# 00_config.R - Project paths (single source of truth)
#
# Sourced by 01_setup.R, 02_dataloading_FINAL.r, 03_cleaning.r and by the
# descriptive unit-value pipeline. Safe to source from any working directory:
# every path is anchored to the project root (the folder that contains
# code/descriptive_unit_value), never to getwd().
# ==============================================================================

.find_project_root <- function(start = getwd()) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  repeat {
    if (dir.exists(file.path(d, "code", "descriptive_unit_value"))) return(d)
    if (basename(d) == "code" && dir.exists(file.path(d, "descriptive_unit_value"))) {
      return(dirname(d))
    }
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  stop(
    "Could not locate the project root from: ", start, "\n",
    "Expected a folder containing code/descriptive_unit_value/.",
    call. = FALSE
  )
}

PROJECT_ROOT <- .find_project_root()
CODE_DIR     <- file.path(PROJECT_ROOT, "code")
CLEANING_DIR <- file.path(CODE_DIR, "cleaning")
DESC_DIR     <- file.path(CODE_DIR, "descriptive_unit_value")
RESULTS_DIR  <- file.path(CODE_DIR, "results")
dir.create(RESULTS_DIR, showWarnings = FALSE, recursive = TRUE)

# Raw NSSO 77th Round microdata. Override without editing this file:
#   Sys.setenv(NSS77_DATA_PATH = "D:/path/to/nss77-agricultural-welfare")
DATA_PATH <- Sys.getenv(
  "NSS77_DATA_PATH",
  unset = "C:/Users/ashwin/Documents/New_NSS77/nss77-agricultural-welfare"
)

# NSS multiplier is stored as an integer (e.g. 170500); divide by 100 for the
# population weight. Relative/regression results are identical either way.
WEIGHT_DIVISOR <- 100

if (!dir.exists(DATA_PATH)) {
  warning(
    "Raw data folder not found: ", DATA_PATH,
    "\nSet NSS77_DATA_PATH or edit code/cleaning/00_config.R.",
    call. = FALSE
  )
}

cat("[00_config] PROJECT_ROOT =", PROJECT_ROOT, "\n")
cat("[00_config] RESULTS_DIR  =", RESULTS_DIR, "\n")
