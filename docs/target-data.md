# Target data

`target-data/oracle-output.csv` holds the results of the 2020 elections in hubverse [oracle output](https://docs.hubverse.io/en/latest/user-guide/target-data.html) format. It was added in December 2026. `src/07_build_target_data.R` builds it from the certified results in `src/raw/`, and `src/logs/target_data_detail.csv` lists the votes, shares and winner for every race.

## Sources

| Results | Source |
| --- | --- |
| President, states and national | Federal Election Commission (FEC), *Federal Elections 2020* |
| President, Maine and Nebraska congressional districts | The states' 2020 Certificates of Ascertainment, National Archives |
| Senate, including the Georgia runoffs | FEC, *Federal Elections 2020* |

The FEC compiles the certified results of each state. Links, file hashes and checks are in `src/raw/README.md`.

## Decisions

| Question | Decision |
| --- | --- |
| Georgia Senate winners | The eventual winners, from the January 5, 2021 runoffs. Democrats won both seats (Ossoff, Warnock). No candidate had a majority on November 3. |
| Vote share | Share of the November 3, 2020 general election vote, Democratic votes divided by Democratic plus Republican votes. The forecasts were made for that election. |
| Georgia vote share | Also the November 3 result, so for Georgia the share and the winner come from different rounds. The runoff shares are in the log (table below). |
| Races with several candidates per party | All Democratic votes over all Democratic and Republican votes. This affects the Georgia special election and Louisiana, which had all-party ballots. |
| Who counts as a Democrat | FEC party label `D`, plus three cases. Al Gross (AK) ran as an independent and won the Democratic primary (FEC label `N(D)/D`). Tina Smith (MN) ran for the Democratic-Farmer-Labor party (`DFL`). Jeff Merkley (OR) ran for three parties (`DEM/IP/WF`). Write-in votes are not counted. |
| Fusion votes for president | Included, as in the FEC totals. For example, Biden's Working Families votes and Trump's Conservative votes in New York. |
| Arkansas Senate | Vote share 0 and a Republican win. No Democrat was on the ballot. The FiveThirtyEight forecasts also give 0. |
| Maine ranked-choice voting | First-round counts. Every winner in these Maine races had a majority in the first round, so no further rounds were counted. |
| National vote share | FEC national totals, 81,283,501 Biden and 74,223,975 Trump. |
| Electoral votes | 306, as cast by the electors on December 14, 2020. No elector broke their pledge. |
| Senate seats | 50 in the new Senate after the Georgia runoffs, made up of 48 Democrats and the 2 independents who caucus with them (King, Sanders). The build script adds the 15 seats Democrats won in 2020 to the 35 they held that were not on the ballot, and checks the total against the FEC count of the 117th Congress. |
| Senate control | Democrats. The Senate was split 50 to 50, and Vice President Harris broke ties. |

## Format

- One row per target, location, race and output type allowed in `tasks.json`, 456 rows in all.
- Columns are `target`, `location`, `race`, `output_type`, `output_type_id` and `oracle_value`.
- There is no `forecast_date` column. The outcome is the same for every forecast date, so the file joins to model output on the other task IDs.
- `pmf` rows give 1 for the observed category and 0 for the others. `quantile`, `mean` and `sample` rows give the observed value, with `output_type_id` NA. For `popvote_win_dem` samples the value is 1 or 0, as in the Economist draws.
- There is no `hub-config/target-data.json`. Schema v6 requires a date column (`date_col`) and this hub has none, so hubverse tools infer the schema from the file.
- There is no time-series file, since each race has one outcome.

## Results at a glance

| Target | Result |
| --- | --- |
| `ec_win_dem` | Dem win |
| `ev_won_dem` | 306 |
| `popvote_win_dem`, US | true (two-party share 0.5227) |
| `senate_seats_won_dem` | 50 |
| `senate_win_dem` | true |

Georgia Senate, Democratic share of the two-party vote.

| Race | November 3, 2020 (used) | Runoff, January 5, 2021 | Winner |
| --- | --- | --- | --- |
| `sen` (Ossoff, Perdue) | 0.4909 | 0.5061 | Ossoff |
| `sen-sp` (all candidates; Warnock, Loeffler in the runoff) | 0.4950 | 0.5104 | Warnock |
