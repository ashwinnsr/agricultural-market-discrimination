# 00_run_descriptives.R
# Master runner for the descriptive unit-value analysis (D0-D12).
# Run from inside this folder: source("00_run_descriptives.R")

# When launched by code/cleaning/00_run_pipeline.R, DESC_DIR is already known.
# Otherwise infer this folder from RStudio / Rscript / getwd().
if (exists("DESC_DIR", inherits = TRUE) && dir.exists(DESC_DIR)) {
  setwd(DESC_DIR)
} else {
  try({
    if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
      setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
    } else {
      args <- commandArgs(trailingOnly = FALSE)
      file_arg <- grep("--file=", args, value = TRUE)
      if (length(file_arg) > 0) setwd(dirname(sub("--file=", "", file_arg[1])))
    }
  }, silent = TRUE)
}

message("Working directory: ", getwd())
message("Starting descriptive unit-value pipeline...\n")

source("00_conventions.R", echo = FALSE)

scripts_to_run <- c(
  "d0_sample.R",
  "d1_sample_overview.R",
  "d2_disposal_composition.R",
  "d3_channel_access.R",
  "d4_caste_channel_access.R",
  "d5_caste_channel_quantity_price.R",
  "d6_uncertainty.R",
  "d7_absorption.R",
  "d8_build_frames.R",
  "d8_participation.R",
  "d8_price_distribution.R",
  "d8_lot_and_heterogeneity.R",
  "d9_access_supply.R",
  "d10_buyer_structure.R",
  "d11_nonprice.R",
  "d12_tests_and_summary.R"
)
script_titles <- c(
  "D0: Paddy + Wheat sample definition",
  "T1: Sample overview (counts, households, quantity, value)",
  "T2: Disposal composition (major vs other; table a)",
  "T3: Channel access (transactions + household reach; table b)",
  "T4: Caste x channel access (table c)",
  "T5: Caste x channel quantity and realised price (table d)",
  "T6: Design-based uncertainty and triage (tables c, d)",
  "T7: Gap absorption, agency gaps, leave-one-state-out, price-to-MSP",
  "D8 frames: producer frame (incl. non-sellers), household frame, Block 14 per crop",
  "D8-1: participation and marketed surplus (producer denominator)",
  "D8-2: price distribution, within-village gaps, village exposure",
  "D8-3: lot-size gradient and heterogeneity by state / land class",
  "D9: access ladder, supply-conditional access, standardisation",
  "D10: buyer structure, segregation, single-buyer dependence",
  "D11: non-price terms and debt interlinkage",
  "D12: tests registry, dashboards, manifest, summary"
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
