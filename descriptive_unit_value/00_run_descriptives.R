# 00_run_descriptives.R
# Master runner for the descriptive unit-value analysis (D0-D4).
# Run from inside this folder: source("00_run_descriptives.R")

try({
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
  } else {
    args <- commandArgs(trailingOnly = FALSE)
    file_arg <- grep("--file=", args, value = TRUE)
    if (length(file_arg) > 0) setwd(dirname(sub("--file=", "", file_arg[1])))
  }
}, silent = TRUE)

message("Working directory: ", getwd())
message("Starting descriptive unit-value pipeline...\n")

source("00_conventions.R", echo = FALSE)

scripts_to_run <- c(
  "d0_crop_selection.R",
  "d0_variance_accounting.R",
  "d1_channel_unit_value.R",
  "d2_caste_unit_value.R",
  "d3_caste_channel_unit_value.R",
  "d4_robustness.R"
)
script_titles <- c(
  "D0a: Top-10 crop selection (pre-specified rule)",
  "D0b: Variance accounting ladder (weighted incremental R2)",
  "D1:  Channel x crop unit-value variation (Q1)",
  "D2:  Caste x crop unit-value variation (Q2)",
  "D3:  Caste x channel x crop unit-value variation (Q3)",
  "D4:  Robustness of descriptive claims"
)

start_time <- Sys.time()
for (i in seq_along(scripts_to_run)) {
  script <- scripts_to_run[i]
  title  <- script_titles[i]
  message(sprintf("\n%s", strrep("=", 80)))
  message(sprintf(">> %s [%s]", title, script))
  message(strrep("=", 80))
  tryCatch(
    {
      source(script, echo = FALSE)
      message(sprintf("\n   OK: %s completed", script))
    },
    error = function(e) message(sprintf("\n   ERROR in %s: %s", script, e$message))
  )
}
elapsed <- round(difftime(Sys.time(), start_time, units = "secs"), 2)
message(sprintf("\n%s", strrep("=", 80)))
message(sprintf("DESCRIPTIVE UNIT-VALUE PIPELINE COMPLETED IN %s SECONDS", elapsed))
message(sprintf("Outputs: %s", normalizePath(RESULTS_DIR)))
message(strrep("=", 80))
