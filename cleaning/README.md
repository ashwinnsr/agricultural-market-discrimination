# `code/cleaning` — NSSO 77th Round data preparation

Loads, extracts and cleans the NSS 77th Round (Schedule 33.1) microdata into the
analytic dataset used by the descriptive unit-value analysis in
`code/descriptive_unit_value/`.

## Run everything

```powershell
Rscript code/cleaning/00_run_pipeline.R
```

From any directory inside the project. The runner resolves the project root by
walking up to the folder that contains `code/descriptive_unit_value/`, so it does
not depend on `getwd()`.

### Switches (environment variables)

| Variable | Effect |
|---|---|
| `SKIP_LOAD=true` | Reuse `code/results/df_final.rds`; skip `01`–`03`. |
| `SKIP_DESCRIPTIVES=true` | Stop after cleaning; do not run D0–D12. |

```powershell
# Rebuild only the descriptive tables from the existing dataset (≈7 s)
$env:SKIP_LOAD='true'; Rscript code/cleaning/00_run_pipeline.R

# Rebuild the dataset only (slow: reads ~320 MB of .sav files)
$env:SKIP_DESCRIPTIVES='true'; Rscript code/cleaning/00_run_pipeline.R
```

## Order

| File | Role |
|---|---|
| `00_config.R` | Absolute paths (`PROJECT_ROOT`, `RESULTS_DIR`, `DATA_PATH`, `WEIGHT_DIVISOR`). Sourced by everything else. |
| `01_setup.R` | Packages, codebook, `CROP_TAXONOMY`, MSP-eligible flags. |
| `02_dataloading_FINAL.r` | Reads Block 6 (L6+L7, both visits), Blocks 4, 5, 13, 14, 7; builds `panel_id`; merges. Produces `df_raw`. |
| `03_cleaning.r` | Builds `df_final`: strict `unit_price = val_major / qty_major`, kg-only, 6-channel taxonomy, land bins, MSP bands, outlier flags, attrition log. Writes `code/results/df_final.rds`. |
| `00_run_pipeline.R` | Runs 01 → 02 → 03 → `descriptive_unit_value/00_run_descriptives.R`. |

## Paths

`00_config.R` is the only place paths are defined. Raw data defaults to
`C:/Users/ashwin/Documents/New_NSS77/nss77-agricultural-welfare` and can be
overridden without editing code:

```powershell
$env:NSS77_DATA_PATH='D:/nss77-agricultural-welfare'; Rscript code/cleaning/00_run_pipeline.R
```

Outputs always go to `code/results/`. There is no `../../results` fallback any
more, so a stray `C:\Users\ashwin\results` folder can no longer be created.

## Outputs

- `code/results/df_final.rds` — analytic dataset (one row per household × Block 6 crop entry × visit).
- `code/results/cleaning_attrition_log.csv`, `non_kg_filter_drops_by_state_caste.csv`,
  `household_selling_participation.csv`, `preharvest_sales_incidence_by_caste.csv`,
  `msp_schedule_2018_19.csv`, `agency09_excluded.csv` (share of Paddy/Wheat
  quantity sold via unclassified agency code 09).
- `code/results/d0_*` … `d12_*` — descriptive Paddy/Wheat tables (sample overview,
  disposal composition, channel access, caste x channel, caste x channel
  quantity/price, uncertainty, gap absorption, participation and access,
  buyer structure, non-price terms, test registry).
- `code/results/rq_phase/d0_*` … `d4_*` — archived RQ-phase tables (variance ladder,
  unit-value gaps, double gap, robustness).
