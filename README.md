# Election Forecasts 2020 Archive

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25205972.svg)](https://doi.org/10.5281/zenodo.25205972)

Forecasts of the 2020 US presidential and Senate elections from FiveThirtyEight, The Economist, JHK Forecasts and The Progress Campaign, in hubverse format. The Reich Lab collected them in [Zoltar project 218](https://zoltardata.com/project/218) between March and November 2020. Zoltar is being retired, and this repository is now the archive of that project.

The data was downloaded from Zoltar on 2026-10-27. The original files the forecasts were loaded from in 2020 no longer exist, so Zoltar was the only source.

## What is here

| Folder | Contents |
| --- | --- |
| `model-output/` | One parquet file per model and forecast date, `<model_id>/<forecast_date>-<model_id>.parquet` |
| `model-metadata/` | One YAML file per model, from the Zoltar model records |
| `hub-config/` | `tasks.json`, `admin.json` and the model metadata schema |
| `target-data/` | `oracle-output.csv`, the results of the 2020 elections |
| `src/` | The scripts that built this hub from Zoltar, and their logs |

Seven models, 945 forecasts, daily forecast dates from 2020-03-01 to 2020-11-03.

| model_id | Zoltar model | Races | Forecast dates |
| --- | --- | --- | --- |
| Economist-model | economist | President, Senate | 2020-03-01 to 2020-11-03 |
| JHK-model | jhk | President, Senate | 2020-03-01 to 2020-11-03 |
| FiveThirtyEight-pollsplus | 538_pp | President | 2020-06-01 to 2020-11-03 |
| FiveThirtyEight-lite | 538_lite | Senate | 2020-08-01 to 2020-11-03 |
| FiveThirtyEight-classic | 538_classic | Senate | 2020-08-01 to 2020-11-03 |
| FiveThirtyEight-deluxe | 538_deluxe | Senate | 2020-08-01 to 2020-11-03 |
| ProgressCampaign-model | ourprogress | President | 9 dates, 2020-10-20 to 2020-11-03 |

## Task IDs and targets

Each row has a `forecast_date`, a `target`, a `location` and a `race`. Locations are `US`, the 50 states, `DC`, and the congressional districts of Maine and Nebraska (`ME-1`, `ME-2`, `NE-1`, `NE-2`, `NE-3`). Races are `pres`, `sen` and `sen-sp` (the Georgia special Senate election). In Zoltar these were one unit, for example `NE-2-pres`.

| Target | Type | Zoltar outcome variable |
| --- | --- | --- |
| ec_win_dem | nominal | Electoral College win Democrats |
| ev_won_dem | continuous | number of electoral votes won by Democrats |
| popvote_win_dem | binary | popular vote win Democrats |
| senate_seats_won_dem | discrete | number of Senate seats won by Democrats |
| senate_win_dem | binary | Senate win (control) for Democrats |
| voteshare_dem_twoparty | continuous | share of two-party (D/R) popular vote for Democrats |

At state level, `popvote_win_dem` means the Democratic candidate wins that state's presidential race (race `pres`) or Senate seat (`sen`, `sen-sp`). Vote share is a proportion from 0 to 1 for every model. Which locations carry which targets is listed in `src/inventory/targets_by_race.csv`.

Coverage differs by model. The Economist has national forecasts every day and state forecasts, with 1,000 joint simulation draws, for five dates from 2020-10-29 to 2020-11-03. FiveThirtyEight polls-plus and The Progress Campaign cover the presidential race by state. The three FiveThirtyEight Senate models cover the Senate. JHK covers the presidential race throughout and the Senate from August.

## Target data

`target-data/oracle-output.csv` has the certified 2020 results for every target, from the Federal Election Commission and, for the Maine and Nebraska districts, the states' Certificates of Ascertainment. Winners are the eventual winners, so both Georgia Senate seats use the January 2021 runoffs. Vote shares are from the November 3 election. See `docs/target-data.md` for the sources and every decision made.

## Conversion from Zoltar

See `src/README.md` for the mapping rules. In short, quantiles stay quantiles, binned probabilities become `pmf`, samples stay samples, and point predictions become `mean` (none had a matching 0.5 quantile). A few changes were made so that models can be compared and the files validate. Each is logged in `src/logs/`.

- Vote shares reported in percent (FiveThirtyEight polls-plus, JHK, The Progress Campaign) were divided by 100.
- Probabilities that missed summing to 1 by rounding were rescaled to sum to 1.
- Categories that Zoltar left out with zero probability were added with probability 0.
- The Economist's win draws are stored as 1 and 0, and its Electoral College text draws were dropped.

Three things are as the models submitted them. The FiveThirtyEight Senate models give a vote share of 0 for Arkansas, where no Democrat ran in 2020. Forecast dates are the dates the forecasts refer to, while Zoltar received most of them in batches in late October 2020. Point predictions are labelled `mean` because Zoltar did not record which statistic they are.

Known validation issues are listed in `docs/known-validation-issues.md`.

## Raw Zoltar data

The unmodified Zoltar export this hub was built from is archived on Zenodo at https://doi.org/10.5281/zenodo.25205972. It holds every forecast as Zoltar stored it, before the conversion described above.

## Access

The hub is also on the hubverse S3 storage:

```r
library(hubData)
hub <- connect_hub(s3_bucket("election-forecasts-2020-archive"), file_format = "parquet", skip_checks = TRUE)
```

## License

The forecast data and the rest of this repository are published under the [Creative Commons Attribution 4.0 International license](https://creativecommons.org/licenses/by/4.0/) (CC BY 4.0); see `LICENSE`. When you use the forecasts, please credit the teams that made them (FiveThirtyEight, The Economist, JHK Forecasts and The Progress Campaign) as well as this archive.

Each model's metadata file also records the license listed for it in Zoltar (`zoltar.license`). Zoltar listed the FiveThirtyEight and Economist forecasts as CC BY 4.0, and the JHK and Progress Campaign forecasts as "other".

## Contact

Nicholas Reich (nick@umass.edu), Reich Lab, UMass Amherst.
