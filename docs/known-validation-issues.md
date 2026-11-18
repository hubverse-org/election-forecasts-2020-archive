# Known validation issues

From the validation run of 2026-10-27 (`Rscript src/06_validate.R --hubval=7`). As in the COVID-19 Forecast Hub archive, failures are documented here, not fixed by changing the data.

All 945 files pass the archive validator (`src/logs/validate_archive.csv`). The official validator, `hubValidations::validate_submission()`, was run on one file per model. Five passed. The two failures are the issue below.

| Issue | Files | Models | Cause | Action |
| --- | --- | --- | --- | --- |
| Missing required quantile levels for `ev_won_dem` | 403 (248 + 155) | Economist-model, FiveThirtyEight-pollsplus | The two models used different levels (0.05, 0.4, 0.5, 0.6, 0.95 vs 0.1, 0.9). `tasks.json` lists the union, and schema v6 requires all listed levels once quantiles are present | None. Values cannot be added without inventing them |
