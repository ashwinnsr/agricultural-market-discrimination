# Reproducibility notes

## Environment

- **R**: 4.5.3 (2026-03-11 ucrt), x86_64-w64-mingw32
- **Exact package versions**: `code/results/package_versions.csv`, a generated
  output (so not tracked by git). Recreate it with
  `Rscript -e "write.csv(installed.packages()[, c('Package','Version')], 'code/results/package_versions.csv', row.names = FALSE)"`,
  or read `sessionInfo()`.
- **TeX**: `pdflatex` (MiKTeX/TeX Live) for `extended abstract/Agri_Abstract.tex`
  and `extended abstract/Explainer.tex`.

`renv` is intentionally **not activated** in this project. Activating `renv`
redirects `.libPaths()` to a project-local library and would break the existing
working environment until every package is reinstalled. The version manifest is
the reproducibility record; a formal `renv.lock` can be generated deliberately
when the analysis is frozen:

```r
install.packages("renv")
renv::init(bare = TRUE)   # writes .Rprofile + renv/ ; snapshot current library
renv::snapshot()
renv::deactivate()        # restore normal .libPaths() for day-to-day work
```

## Single entry point

```powershell
# From code/ (the repository root); full rebuild: load -> clean -> assertions -> d0..d12
Rscript --vanilla 00_run_all.R

# Reuse the cleaned file and only rebuild the descriptive tables
$env:SKIP_LOAD = "true"
Rscript --vanilla 00_run_all.R

# Stop after cleaning (no tables)
$env:SKIP_DESCRIPTIVES = "true"
Rscript --vanilla 00_run_all.R
```

Layer 2 alone (assumes `code/results/df_final.rds` exists):

```powershell
cd descriptive_unit_value
Rscript 00_run_descriptives.R
```

## Data-integrity gate

`code/cleaning/00_assertions.R` runs automatically at the end of
`code/00_run_all.R`. It fails loudly on:

- missing required columns;
- missing/blank `fsu_id` (the `__` blank-sample artefact);
- non-positive or missing `weight`;
- missing `caste_cat` / `district`;
- missing or non-positive `unit_price` in paddy/wheat;
- `qty_major + qty_other != qty_all` (reconciliation);
- `trim_sample` inconsistent with `is_price_implausible` / `is_trimmed_1_99`;
- negative `hh_weight`.

## Canonical outputs

| File | Content |
|---|---|
| `code/results/df_final.rds` | 72,202 x 122 analytic base (all crops) |
| `code/results/d1_sample_overview.csv` | T1 sample by crop/visit |
| `code/results/d2_disposal_composition.csv` | T2 major/other/total reconciliation |
| `code/results/d3_channel_access.csv` | T3 channel shares + reach |
| `code/results/d4_caste_channel_access.csv` | T4 access by caste (by visit + pooled appendix) |
| `code/results/d5_caste_channel_quantity_price.csv` | T5 caste x channel qty/value/price |
| `code/results/d6_*.csv` | design-based CIs, gaps, triage |
| `code/results/d7_*.csv` | absorption ladder, agency gaps, LOSO, price-to-MSP |
| `code/results/d8_crop_frame.rds` | producer frame: household x crop x visit, incl. non-sellers |
| `code/results/d8_*.csv` | participation, price distribution, within-village gaps, lot gradient |
| `code/results/d9_*.csv` | access by denominator, MSP ladder, supply-conditional access, standardisation |
| `code/results/d10_*.csv` | buyer competition, segregation, single-buyer dependence |
| `code/results/d11_*.csv` | satisfaction, non-price gaps, debt interlinkage |
| `code/results/d12_tests.csv` | full tests registry (primary family + secondary, Holm + BH) |
| `code/results/d12_contrast_matrix.csv` | master contrast table |
| `code/results/d12_summary.md` | auto-generated synthesis |

## Extension scripts (d8-d12)

The producer-frame extension reads the raw Block 1/4/5/6/13/14 files directly
(via `DATA_PATH`), so it needs the raw data even when `SKIP_LOAD=true` reuses
`df_final.rds` for d0-d7.

- `d8_build_frames.R` rebuilds the household frame and the producer frame. It
  asserts that seller rows reconcile to `df_final` after excluding agency code
  09, and that the rebuilt trim flags match `df_final` exactly (383 rows).
- `d8_participation.R`, `d8_price_distribution.R`, `d8_lot_and_heterogeneity.R`
  cover participation, the price distribution and same-village gaps, and the
  lot-size gradient.
- `d9_access_supply.R` covers the MSP ladder, supply-conditional access and the
  composition-vs-within-district standardisation.
- `d10_buyer_structure.R` and `d11_nonprice.R` cover buyer concentration,
  segregation, satisfaction and debt interlinkage.
- `d12_tests_and_summary.R` assembles the primary family (8 pre-specified SC vs
  General tests), imports all other tests, applies Holm within family and BH
  across all, and writes the dashboards, manifest and summary.

Denominator convention: access and participation use all **producers**
(`qty_produced > 0`), with non-sellers counted as not accessing any channel.
Seller-only estimates remain available in the same files for continuity with
d0-d7.

## Known limitation

Schedule 0.0 Block 7 (village distance to market) is **not in the data release**
used here, so the absorption ladder cannot separate remoteness from social
identity. This is stated in the papers rather than proxied.
