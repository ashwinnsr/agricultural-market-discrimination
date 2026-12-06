# ==============================================================================
# 00_run_pipeline.R - one command: raw NSSO 77 -> cleaned data -> descriptives
#
# Usage (from anywhere inside the project):
#   Rscript code/cleaning/00_run_pipeline.R
#
# Environment switches:
#   SKIP_LOAD=true          reuse code/results/df_final.rds (skip 01-03)
#   SKIP_DESCRIPTIVES=true  stop after cleaning
# ==============================================================================

# ---- locate this script, then the project root -------------------------------
.script_dir <- local({
  d <- NULL
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- tryCatch(rstudioapi::getActiveDocumentContext()$path, error = function(e) "")
    if (nzchar(p)) d <- dirname(p)
  }
  if (is.null(d)) {
    a <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(a)) d <- dirname(sub("^--file=", "", a[1]))
  }
  if (is.null(d)) d <- getwd()
  normalizePath(d, winslash = "/", mustWork = FALSE)
})

if (!file.exists(file.path(.script_dir, "00_config.R"))) {
  d <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  repeat {
    if (file.exists(file.path(d, "code", "cleaning", "00_config.R"))) {
      .script_dir <- file.path(d, "code", "cleaning")
      break
    }
    if (file.exists(file.path(d, "00_config.R"))) {
      .script_dir <- d
      break
    }
    p <- dirname(d)
    if (identical(p, d)) stop("00_config.R not found from: ", getwd(), call. = FALSE)
    d <- p
  }
}

source(file.path(.script_dir, "00_config.R"))

as_flag <- function(x) tolower(x) %in% c("1", "true", "yes", "y")
SKIP_LOAD         <- as_flag(Sys.getenv("SKIP_LOAD", "false"))
SKIP_DESCRIPTIVES <- as_flag(Sys.getenv("SKIP_DESCRIPTIVES", "false"))

run_step <- function(label, expr) {
  message("\n", strrep("=", 78))
  message(">> ", label)
  message(strrep("=", 78))
  t0 <- Sys.time()
  force(expr)
  message(sprintf("   done in %.1f s", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

# ---- 1-3: load, extract, clean ----------------------------------------------
if (SKIP_LOAD) {
  rds <- file.path(RESULTS_DIR, "df_final.rds")
  if (!file.exists(rds)) {
    stop("SKIP_LOAD=true but df_final.rds is missing: ", rds, call. = FALSE)
  }
  message("SKIP_LOAD=true: reusing ", rds)
  df_final <- readRDS(rds)
} else {
  run_step("01_setup.R (packages, codebook, crop taxonomy)",
           source(file.path(CLEANING_DIR, "01_setup.R")))
  run_step("02_dataloading_FINAL.r (read .sav blocks, merge)",
           source(file.path(CLEANING_DIR, "02_dataloading_FINAL.r")))
  run_step("03_cleaning.r (analytic dataset -> df_final.rds)",
           source(file.path(CLEANING_DIR, "03_cleaning.r")))
}

# ---- 4: descriptive unit-value modules (D0-D12) -----------------------------
if (!SKIP_DESCRIPTIVES) {
  old_wd <- getwd()
  setwd(DESC_DIR)
  run_step("descriptive_unit_value/00_run_descriptives.R (D0-D12)",
           source(file.path(DESC_DIR, "00_run_descriptives.R")))
  setwd(old_wd)
}

message("\nPipeline complete. Outputs: ", RESULTS_DIR)
