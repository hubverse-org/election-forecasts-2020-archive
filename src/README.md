# Build scripts

These scripts build this hub from Zoltar project 218 (Election Forecasts). They follow the layout of the [COVID-19 Forecast Hub archive](https://github.com/hubverse-org/covid19-forecast-hub-archive/tree/main/src). Run them from the repo root, in order.

| Step | Script | Needs | Output |
| --- | --- | --- | --- |
| 0 | `00_snapshot_zoltar.R` | Zoltar login, zoltr | Raw Zoltar JSON for project 218, outside the repo (`../zoltar-snapshot/` by default). The later steps read this copy |
| 1 | `01_inventory.R` | snapshot | `src/inventory/` tables and `INVENTORY.md`, `inst/cache/` |
| 2 | `02_build_tasks_json.R` | step 1, hubAdmin | `hub-config/tasks.json` |
| 3 | `03_build_admin_json.R` | hubAdmin | `hub-config/admin.json` |
| 4 | `04_build_model_metadata.R` | snapshot, hubAdmin, hubValidations | `hub-config/model-metadata-schema.json`, `model-metadata/*.yml` |
| 5 | `05_convert_forecasts.R` | snapshot, step 1, arrow | `model-output/<model_id>/<date>-<model_id>.parquet`, `src/logs/` |
| 6 | `06_validate.R [--hubval=7]` | steps 2 to 5 | `src/logs/` validation, reconciliation and spot-check files |
| 7 | `07_build_target_data.R` | `src/raw/`, step 2 | `target-data/oracle-output.csv`, `src/logs/target_data_detail.csv` |

Review the inventory (`src/inventory/INVENTORY.md`) with the team after step 1 and before step 2.

Project choices live in `settings.R`. The mapping from Zoltar to hubverse is in `R/zoltar_hubverse_map.R` and is project-agnostic, so another Zoltar project can reuse these scripts by editing `settings.R`. Tests for the mapping run with `Rscript tests/test_zoltar_hubverse_map.R` and need only base R.

## Mapping rules

| Zoltar class | Zoltar target type | hubverse output type | output_type_id |
| --- | --- | --- | --- |
| quantile | continuous, discrete | quantile | quantile level |
| bin | nominal, binary | pmf | category (`true` or `false` for binary) |
| bin | continuous, discrete | pmf | bin lower bound (flagged for review; none in project 218) |
| mean, median | continuous, discrete | mean, median | NA |
| point | continuous, discrete | median if every point in the file equals its 0.5 quantile, otherwise mean | NA |
| sample | continuous, discrete, binary | sample (binary draws as 1 and 0) | `<target>_<race>_<draw>` |
| sample | nominal | dropped and logged | |
| point, median | nominal, binary | dropped and logged | |
| named, mode | any | dropped and logged | |
| retracted (null) | any | dropped and logged | |

Zoltar units are split into `location` and `race`, for example `NE-2-pres` becomes location `NE-2` and race `pres`. Every output type has `is_required` FALSE. Quantile levels and pmf categories in `tasks.json` are the union of what the models submitted.

Only the latest version of each forecast is converted. The snapshot keeps every version.

## Rules from the inventory review (2026-10-27)

These are set in `settings.R` and applied by `convert_forecast()`, which steps 01 and 05 share. Step 01 counts each change by model in `src/inventory/transformations_by_model.csv`, and step 05 logs them per file.

- **Point predictions.** None of the 36,931 points has a 0.5 quantile, so all become `mean`. Zoltar did not record which statistic they are.
- **Vote share.** FiveThirtyEight polls-plus, JHK and The Progress Campaign reported percent. Their 26,554 vote-share values are divided by 100, so every model uses proportions (0 to 1).
- **Samples.** The Economist's 1,000 draws (5 forecasts) are joint simulations, with draw *j* the same across states and targets. Draw *j* has one id per target and race, shared by all locations, and `compound_taskid_set` is `forecast_date`, `target` and `race`. Win draws are stored as 1 and 0. The 5 Electoral College text draws are dropped; they follow from the electoral-vote draws.
- **Probabilities that miss 1.** 3,040 pmf sets off by rounding (up to 0.001, mostly JHK) are divided by their sum. Sets within 1.5e-8 are left as they are.
- **Missing categories.** Zoltar left out categories with zero probability. Where the listed categories already sum to 1 (every case here), the missing ones are added with probability 0, 2,192 rows in all.
- **Value bounds.** `VALUE_BOUNDS` sets valid ranges after rescaling, written to `tasks.json` and checked in steps 01, 05 and 06.

The official validator (`06_validate.R --hubval=N`) fails files that lack some of the quantile levels listed in `tasks.json`, because schema v6 requires the full list once an output type is present. In this hub that affects the 403 files whose electoral-vote quantiles use different levels (The Economist 0.05, 0.4, 0.5, 0.6, 0.95; FiveThirtyEight polls-plus 0.1, 0.9). The archive validator reports these as information. See `docs/known-validation-issues.md`.

## Target data

Step 7 builds the oracle output from certified results in `src/raw/` (sources in `src/raw/README.md`). The rules are in `docs/target-data.md`.

## Open questions

- Licensing. Zoltar lists FiveThirtyEight and The Economist forecasts as CC BY 4.0, and JHK and The Progress Campaign as "Other License".
- Whether to keep the raw Zoltar data after the hub is built, and where.
