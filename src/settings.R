# Project settings for the Election Forecasts 2020 archive (Zoltar project 218).
#
# Everything specific to this project lives here. The mapping code in
# R/zoltar_hubverse_map.R is generic, so another Zoltar project can reuse
# src/ by editing this file.
#
# Decisions recorded here were made with the team on 2026-10-23. Open
# questions are marked OPEN and listed in src/README.md.

# ---- Zoltar ------------------------------------------------------------------
ZOLTAR_HOST       <- "https://zoltardata.com"
ZOLTAR_PROJECT_ID <- 218L

# Counts shown on the Zoltar project pages on 2026-10-23. Step 00 checks the
# snapshot against them; 01 and 06 reconcile against project 218's numbers.
EXPECTED_COUNTS <- list(
  "218" = c(forecasts = 945L,  elements = 76224L),   # Election Forecasts
  "238" = c(forecasts = 2514L, elements = 496059L)   # ECDC European COVID-19 hub
)

# Local copy of the raw Zoltar data (step 00), kept outside the repo. Override
# with the environment variable ZOLTAR_SNAPSHOT_DIR. OPEN: whether to keep it
# after the hub is built, and where.
SNAPSHOT_ROOT <- Sys.getenv(
  "ZOLTAR_SNAPSHOT_DIR",
  unset = file.path(dirname(here::here()), "zoltar-snapshot")
)
snapshot_dir <- function(project_id = ZOLTAR_PROJECT_ID) {
  file.path(SNAPSHOT_ROOT, paste0("project-", project_id))
}

# ---- Hub -----------------------------------------------------------------------
HUB_NAME     <- "Election Forecasts 2020 Archive"
HUB_OWNER    <- "hubverse-org"
HUB_REPO     <- "election-forecasts-2020-archive"  # also the S3 bucket name
MAINTAINER   <- "Reich Lab"
CONTACT      <- list(name = "Nicholas Reich", email = "nick@umass.edu")  # Zoltar project owner; confirmed 2026-11-17
TIMEZONE     <- "US/Eastern"
SCHEMA_VERSION <- "v6.0.0"
ROUND_ID_COL <- "forecast_date"   # Zoltar timezero

# Decision (Nick, 2026-11-17): publish all seven models under CC BY 4.0.
# Each model's metadata also keeps the license Zoltar listed (zoltar.license):
# "cc-by-4.0" for FiveThirtyEight and The Economist, "other" for JHK and The
# Progress Campaign.
HUB_LICENSE <- "cc-by-4.0"

# ---- Units -> task IDs ---------------------------------------------------------
# Decision: split each Zoltar unit into location and race, e.g. "NE-2-pres"
# becomes location "NE-2", race "pres". All 93 units match the pattern.
# Set UNIT_MODE to "verbatim" to keep a single `unit` task ID instead.
UNIT_MODE     <- "split"
UNIT_PATTERN  <- "^([A-Z]{2}(?:-[0-9])?)-(pres|sen|sen-sp)$"
UNIT_TASK_IDS <- if (UNIT_MODE == "split") c("location", "race") else "unit"

# ---- Models ----------------------------------------------------------------------
# Decision: descriptive model IDs, <team_abbr>-<model_abbr>. Zoltar names and
# meanings come from the Zoltar model pages (zoltardata.com/model/429 to 435).
MODEL_ID_MAP <- c(
  "538_pp"      = "FiveThirtyEight-pollsplus",  # polls-plus, presidential
  "538_lite"    = "FiveThirtyEight-lite",       # Lite, Senate
  "538_classic" = "FiveThirtyEight-classic",    # Classic, Senate
  "538_deluxe"  = "FiveThirtyEight-deluxe",     # Deluxe, Senate
  "economist"   = "Economist-model",            # presidential and Senate
  "jhk"         = "JHK-model",                  # presidential and Senate
  "ourprogress" = "ProgressCampaign-model"      # presidential
)

# ---- Conversion rules ------------------------------------------------------------
# Points equal to their 0.5 quantile become median, otherwise mean (precedent).
# Inventory (2026-10-27): none of the 36,931 points has a 0.5 quantile.
# Decision: they become mean. Zoltar did not record which statistic they are.
POINT_NO_MEDIAN_DEFAULT <- "mean"
POINT_MATCH_TOL         <- 1e-6

# Decision: named distributions and mode predictions are dropped and logged.
# The inventory found none. (Hard-coded in zoltar_to_hubverse().)

# Decision (2026-10-27): vote share in proportions (0 to 1). Three models
# reported percent (values 22 to 96); their vote-share values are divided by
# 100. The FiveThirtyEight Senate models and The Economist already use 0 to 1.
VALUE_RESCALE <- list(
  list(target = "voteshare_dem_twoparty",
       models = c("538_pp", "jhk", "ourprogress"),
       factor = 0.01)
)

# Valid ranges of numeric values (mean, median, quantile, sample) after
# rescaling. Written to tasks.json and checked in steps 01 and 06.
# Binary targets hold 0/1 sample draws.
VALUE_BOUNDS <- list(
  ev_won_dem             = c(0, 538),
  popvote_win_dem        = c(0, 1),
  senate_seats_won_dem   = c(0, 100),
  senate_win_dem         = c(0, 1),
  voteshare_dem_twoparty = c(0, 1)
)

# Decision (2026-10-27): renormalise pmf probabilities that miss 1 by rounding
# (mostly JHK, up to 0.0001; one Economist set by 0.001). Only sets off by
# more than PMF_SUM_TOL are changed. Sets off by more than PMF_RENORM_MAX are
# left alone and reported.
PMF_RENORMALISE <- TRUE
PMF_RENORM_MAX  <- 0.01

# Archive validator tolerance for pmf sums, as in hubValidations (all.equal).
PMF_SUM_TOL <- 1.5e-8

# Decision (2026-10-27): add pmf categories that Zoltar left out, with
# probability 0. In every such case the listed categories already sum to 1,
# so the zeros are exact. Lets the official validator pass JHK and four
# FiveThirtyEight Senate files. Category order follows the Zoltar target.
PMF_FILL_ZEROS  <- TRUE
PMF_CATEGORIES  <- list(
  ec_win_dem      = c("Dem win", "Rep win", "tie"),
  popvote_win_dem = c("true", "false"),
  senate_win_dem  = c("true", "false")
)

# Decision (2026-10-27): The Economist's samples are joint simulations. Draw j
# lines up across states and targets (checked against the raw data: summed
# electoral votes of the states won match the electoral-vote draw in about 99%
# of draws). Keep them joint across locations. Within one target and race,
# draw j gets the id "<target>_<race>_<j>" for every location. The same j
# across targets is the same simulation; hubverse requires different ids
# across model tasks, hence the prefix. Binary draws become 1/0; the
# Electoral College text draws are dropped.
SAMPLE_GROUP_COLS <- c("target", if (UNIT_MODE == "split") "race")

# target_units for target metadata.
TARGET_UNITS <- c(
  ec_win_dem             = "outcome category",
  ev_won_dem             = "electoral votes",
  popvote_win_dem        = "outcome category",
  senate_seats_won_dem   = "seats",
  senate_win_dem         = "outcome category",
  voteshare_dem_twoparty = "proportion of the two-party vote (0 to 1)"
)

#' Map one flattened forecast and apply this project's rules. Used by steps 01
#' and 05 so both produce identical rows.
convert_forecast <- function(fl, model_abbr, target_types, unit_map, round_id_value) {
  res <- zoltar_to_hubverse(fl, target_types, unit_map, round_id_value,
                            ROUND_ID_COL, POINT_NO_MEDIAN_DEFAULT, POINT_MATCH_TOL,
                            sample_group_cols = SAMPLE_GROUP_COLS)
  rs <- rescale_values(res$out, model_abbr, VALUE_RESCALE)
  res$out <- rs$out
  res$n_rescaled <- rs$n
  task_cols <- c(ROUND_ID_COL, "target", UNIT_TASK_IDS)
  if (PMF_RENORMALISE) {
    np <- normalize_pmf(res$out, task_cols, PMF_RENORM_MAX, min_dev = PMF_SUM_TOL)
    res$out <- np$out
    res$n_pmf_renormalised <- np$n_renormalised
    res$pmf_max_dev <- np$max_dev_seen
    res$n_pmf_too_far <- np$n_too_far
  } else {
    res$n_pmf_renormalised <- 0L; res$pmf_max_dev <- NA_real_; res$n_pmf_too_far <- NA_integer_
  }
  res$n_pmf_zeros <- 0L
  res$n_pmf_not_filled <- 0L
  if (PMF_FILL_ZEROS) {
    cz <- complete_pmf(res$out, task_cols, PMF_CATEGORIES, PMF_SUM_TOL)
    res$out <- cz$out
    res$n_pmf_zeros <- cz$n_added
    res$n_pmf_not_filled <- cz$n_skipped
  }
  ob <- check_value_bounds(res$out, VALUE_BOUNDS)
  res$n_out_of_bounds <- sum(ob)
  res
}

# Decision: no target data for now. 2020 results may be added later as oracle
# output from a documented source.
