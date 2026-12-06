# ==============================================================================
# 00_run_all.R - single reproducible entry point
#
# Usage (from code/, which is the repository root):
#   Rscript --vanilla 00_run_all.R
# ...or from the folder above it:
#   Rscript --vanilla code/00_run_all.R
#
# Environment switches (same as code/cleaning/00_run_pipeline.R):
#   SKIP_LOAD=true          reuse code/results/df_final.rds (skip raw load + clean)
#   SKIP_DESCRIPTIVES=true  stop after cleaning (before the d0--d12 tables)
#
# Runs: setup -> load -> clean -> assertions -> d0..d12 descriptives.
# ==============================================================================

# ---- locate the code/ directory (this file's directory) ----------------------
.this_dir <- local({
  a <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(a)) {
    normalizePath(dirname(sub("^--file=", "", a[1])), winslash = "/", mustWork = FALSE)
  } else {
    normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  }
})

# Accept being run from the repo root or from inside code/.
.code_dir <- if (file.exists(file.path(.this_dir, "cleaning", "00_run_pipeline.R"))) {
  .this_dir
} else if (file.exists(file.path(.this_dir, "code", "cleaning", "00_run_pipeline.R"))) {
  file.path(.this_dir, "code")
} else {
  stop("Cannot locate code/cleaning/00_run_pipeline.R from ", .this_dir, call. = FALSE)
}

cat("Project code directory:", .code_dir, "\n")
cat("R:", R.version.string, "\n")

# ---- layer 1 + 2: pipeline (loads, cleans, runs d0-d12) ----------------------
source(file.path(.code_dir, "cleaning", "00_run_pipeline.R"), echo = FALSE)

# ---- data-integrity gate -----------------------------------------------------
# 00_run_pipeline.R leaves RESULTS_DIR defined; reuse it.
if (!exists("RESULTS_DIR", inherits = TRUE)) {
  stop("RESULTS_DIR not set after pipeline; cannot run assertions.", call. = FALSE)
}
cat("\n", strrep("=", 78), "\n", sep = "")
cat(">> 00_assertions.R (data-integrity gate)\n")
cat(strrep("=", 78), "\n", sep = "")
source(file.path(.code_dir, "cleaning", "00_assertions.R"), echo = FALSE)

cat("\nAll done. Outputs:", RESULTS_DIR, "\n")
