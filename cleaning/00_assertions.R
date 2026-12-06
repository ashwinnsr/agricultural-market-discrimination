# ==============================================================================
# 00_assertions.R - data-integrity gate for the analytic dataset
#
# Run after 03_cleaning.r (or standalone on an existing df_final.rds):
#   Rscript --vanilla code/cleaning/00_assertions.R
#
# Every check either passes silently or stops with a clear message. This is the
# guard that stops a silently-broken rebuild from reaching the tables.
# ==============================================================================

if (!exists("RESULTS_DIR", inherits = TRUE)) {
  .here <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile, winslash = "/")),
                    error = function(e) getwd())
  .cand <- c(file.path(.here, "..", "results"), file.path(getwd(), "code", "results"),
             file.path(getwd(), "results"))
  .cand <- .cand[dir.exists(.cand)]
  if (length(.cand) == 0) stop("Cannot locate code/results. Run from the project root.")
  RESULTS_DIR <- normalizePath(.cand[1], winslash = "/")
}

df <- readRDS(file.path(RESULTS_DIR, "df_final.rds"))
cat(sprintf("[assert] Loaded df_final.rds: %d rows x %d cols\n", nrow(df), ncol(df)))

fail <- function(msg) stop(paste0("[assert] FAILED: ", msg), call. = FALSE)
ok   <- function(msg) cat(paste0("[assert] OK: ", msg, "\n"))

need_cols <- c("fsu_id", "weight", "caste_cat", "district", "crop_code",
               "unit_price", "qty_major", "val_major", "qty_all",
               "agency_code", "trim_sample", "hh_weight", "panel_id",
               "is_price_implausible", "is_trimmed_1_99")
missing <- setdiff(need_cols, names(df))
if (length(missing)) fail(paste("missing columns:", paste(missing, collapse = ", ")))
ok("required columns present")

if (anyNA(df$fsu_id)) fail("fsu_id has missing values")
if (any(grepl("__", df$fsu_id))) fail("fsu_id contains blank sample component ('__')")
ok("fsu_id complete and well-formed")

if (anyNA(df$weight) || any(df$weight <= 0, na.rm = TRUE))
  fail("weight has NA or non-positive values")
ok("weight positive and complete")

if (anyNA(df$caste_cat)) fail("caste_cat has missing values")
if (anyNA(df$district)) fail("district has missing values")
ok("caste_cat and district complete")

pw <- df[df$crop_code %in% c("0101", "0106"), ]
if (nrow(pw) == 0) fail("no paddy/wheat rows")
if (anyNA(pw$unit_price)) fail("unit_price has NA in paddy/wheat")
if (any(pw$unit_price <= 0)) fail("unit_price has non-positive values in paddy/wheat")
ok(sprintf("paddy+wheat unit_price positive and complete (n = %d)", nrow(pw)))

# Major + other must reconcile to all, within floating-point tolerance.
bad_recon <- sum(abs((pw$qty_major + ifelse(is.na(pw$b6q14), 0, pw$b6q14)) - pw$qty_all) > 1e-6,
                 na.rm = TRUE)
if (bad_recon > 0) fail(sprintf("%d paddy/wheat rows fail qty_major + qty_other = qty_all", bad_recon))
ok("major + other = all reconciles for paddy/wheat")

# trim_sample must equal (plausible AND not 1-99 trimmed).
expect_trim <- as.integer(pw$is_price_implausible == 0 & pw$is_trimmed_1_99 == 0)
if (any(expect_trim != pw$trim_sample)) fail("trim_sample inconsistent with its flags")
ok("trim_sample is consistent with the plausibility/trim flags")

if (any(pw$hh_weight < 0, na.rm = TRUE)) fail("negative hh_weight")
ok("hh_weight non-negative")

# Channel recode coverage is asserted in d0_sample.R against the live frame.

cat(sprintf("[assert] Paddy rows: %d | Wheat rows: %d | unique panel_id: %d\n",
            sum(pw$crop_code == "0101"), sum(pw$crop_code == "0106"),
            length(unique(pw$panel_id))))
cat(sprintf("[assert] Distinct crop codes in df_final: %d\n", length(unique(df$crop_code))))
cat("[assert] ALL CHECKS PASSED\n")
