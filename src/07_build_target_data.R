#!/usr/bin/env Rscript
# Step 7. Build the target data, target-data/oracle-output.csv, from the
# certified 2020 results in src/raw/ (see src/raw/README.md for sources).
#
# Rules (see docs/target-data.md):
#   - Winners are the certified winners. Both Georgia Senate seats use the
#     January 5, 2021 runoff, so popvote_win_dem is the eventual winner.
#   - Vote share is the November 3, 2020 general election, votes for all
#     Democratic candidates divided by votes for all Democratic and Republican
#     candidates. This includes the Georgia races.
#   - Senate seats count the two independents who caucus with the Democrats.
#
# The oracle output has one row per target, location, race and output type
# that tasks.json allows. pmf rows give 1 for the observed category and 0 for
# the others. quantile, mean and sample rows give the observed value with
# output_type_id NA. There is no forecast_date column, since the outcome does
# not depend on the forecast date.
#
# Outputs:
#   target-data/oracle-output.csv
#   src/logs/target_data_detail.csv   votes, shares and winners by race

suppressPackageStartupMessages({
  library(here)
  library(jsonlite)
})

raw_dir <- here::here("src", "raw")
out_dir <- here::here("target-data")
log_dir <- here::here("src", "logs")
dir.create(out_dir, showWarnings = FALSE)
dir.create(log_dir, showWarnings = FALSE)

# Democratic party labels in the FEC file. N(D)/D is Al Gross (AK), an
# independent who won the Democratic primary. DFL is the Minnesota Democratic
# party. DEM/IP/WF is Jeff Merkley (OR), nominated by three parties.
DEM_LABELS <- c("D", "N(D)/D", "DFL", "DEM/IP/WF")
REP_LABELS <- "R"

# Senate seats held by Democrats and the two independents who caucus with
# them that were not on the 2020 ballot. Seats won in 2020 are added to this.
SEN_SEATS_NOT_UP_DEM <- 35L
# Party composition of the 117th Congress from FEC "Federal Elections 2020":
# 48 Democrats, 50 Republicans, 2 independents. Used as a check.
SEN_117_DEM_PLUS_IND <- 48L + 2L
EV_TO_WIN <- 270L

# National totals from FEC "Federal Elections 2020", used as checks.
US_BIDEN <- 81283501
US_TRUMP <- 74223975

# ---- President ---------------------------------------------------------------
pres <- read.csv(file.path(raw_dir, "fec-2020-president-by-state.csv"),
                 stringsAsFactors = FALSE)
cd <- read.csv(file.path(raw_dir, "ascertainment-2020-me-ne-districts.csv"),
               stringsAsFactors = FALSE)
stopifnot(sum(pres$biden_votes) == US_BIDEN, sum(pres$trump_votes) == US_TRUMP)
for (st in c("ME", "NE")) {
  d <- cd[startsWith(cd$location, paste0(st, "-")), ]
  stopifnot(sum(d$biden_votes) == pres$biden_votes[pres$state == st],
            sum(d$trump_votes) == pres$trump_votes[pres$state == st])
}

pres_units <- rbind(
  data.frame(location = pres$state, dem = pres$biden_votes, rep = pres$trump_votes,
             source = "FEC"),
  data.frame(location = cd$location, dem = cd$biden_votes, rep = cd$trump_votes,
             source = "Certificate of Ascertainment"),
  data.frame(location = "US", dem = US_BIDEN, rep = US_TRUMP, source = "FEC")
)
pres_units$race <- "pres"
pres_units$dem_runoff <- NA_real_
pres_units$rep_runoff <- NA_real_
pres_units$dem_win <- pres_units$dem > pres_units$rep

ev_dem <- sum(pres$biden_electoral_votes)
stopifnot(ev_dem + sum(pres$trump_electoral_votes) == 538L)

# ---- Senate ------------------------------------------------------------------
sen <- read.csv(file.path(raw_dir, "fec-2020-senate-dem-rep-candidates.csv"),
                stringsAsFactors = FALSE, na.strings = "")
stopifnot(all(sen$party %in% c(DEM_LABELS, REP_LABELS)))
sen$race <- ifelse(sen$fec_district == "S-UNEXPIRED TERM", "sen-sp", "sen")
sen$is_dem <- sen$party %in% DEM_LABELS
sen$ge_runoff_votes[is.na(sen$ge_runoff_votes)] <- 0

sen_units <- do.call(rbind, lapply(split(sen, paste(sen$state, sen$race)), function(s) {
  dem <- sum(s$general_votes[s$is_dem])
  rep <- sum(s$general_votes[!s$is_dem])
  dem_runoff <- sum(s$ge_runoff_votes[s$is_dem])
  rep_runoff <- sum(s$ge_runoff_votes[!s$is_dem])
  had_runoff <- dem_runoff + rep_runoff > 0
  # Eventual winner: the runoff where there was one, otherwise November.
  dem_win <- if (had_runoff) dem_runoff > rep_runoff else dem > rep
  # Check against the FEC winner indicator.
  fec_dem_win <- any(s$is_dem & s$ge_winner %in% "W")
  stopifnot(sum(s$ge_winner %in% "W") == 1L, dem_win == fec_dem_win)
  data.frame(location = s$state[1], race = s$race[1], dem = dem, rep = rep,
             source = "FEC",
             dem_runoff = if (had_runoff) dem_runoff else NA_real_,
             rep_runoff = if (had_runoff) rep_runoff else NA_real_,
             dem_win = dem_win)
}))

sen_seats_dem <- SEN_SEATS_NOT_UP_DEM + sum(sen_units$dem_win)
stopifnot(sen_seats_dem == SEN_117_DEM_PLUS_IND)
# Control: 50 seats or more, since the Vice President (Harris) breaks ties.
sen_win_dem <- sen_seats_dem >= 50L

# ---- Observed values by target, race and location -----------------------------
units <- rbind(pres_units, sen_units[, names(pres_units)])
units$voteshare <- units$dem / (units$dem + units$rep)
key <- function(location, race) paste(location, race)
rownames(units) <- key(units$location, units$race)

observed <- function(target, race, location) {
  switch(target,
    ec_win_dem = if (ev_dem >= EV_TO_WIN) "Dem win" else if (ev_dem == 269L) "tie" else "Rep win",
    ev_won_dem = ev_dem,
    popvote_win_dem = units[key(location, race), "dem_win"],
    voteshare_dem_twoparty = units[key(location, race), "voteshare"],
    senate_seats_won_dem = sen_seats_dem,
    senate_win_dem = sen_win_dem,
    stop("no rule for target ", target)
  )
}

# ---- Oracle output for every task in tasks.json --------------------------------
tasks <- read_json(here::here("hub-config", "tasks.json"))
opt <- function(x) unlist(c(x$required, x$optional))
rows <- list()
for (mt in tasks$rounds[[1]]$model_tasks) {
  target <- opt(mt$task_ids$target)
  race <- opt(mt$task_ids$race)
  for (location in opt(mt$task_ids$location)) {
    obs <- observed(target, race, location)
    if (is.null(obs) || length(obs) != 1L || is.na(obs)) {
      stop("no observed value for ", target, " ", location, " ", race)
    }
    for (ot in names(mt$output_type)) {
      if (ot == "pmf") {
        cats <- opt(mt$output_type$pmf$output_type_id)
        obs_cat <- if (is.logical(obs)) tolower(as.character(obs)) else obs
        stopifnot(obs_cat %in% cats)
        rows[[length(rows) + 1]] <- data.frame(
          target = target, location = location, race = race, output_type = ot,
          output_type_id = cats, oracle_value = as.numeric(cats == obs_cat))
      } else {
        rows[[length(rows) + 1]] <- data.frame(
          target = target, location = location, race = race, output_type = ot,
          output_type_id = NA_character_, oracle_value = as.numeric(obs))
      }
    }
  }
}
oracle <- do.call(rbind, rows)
stopifnot(!anyDuplicated(oracle[, c("target", "location", "race", "output_type", "output_type_id")]))
oracle <- oracle[order(oracle$target, oracle$race, oracle$location, oracle$output_type,
                       oracle$output_type_id), ]
write.csv(oracle, file.path(out_dir, "oracle-output.csv"), row.names = FALSE, na = "NA")

detail <- units[order(units$race, units$location), ]
detail$voteshare <- round(detail$voteshare, 6)
detail$voteshare_runoff <- round(detail$dem_runoff / (detail$dem_runoff + detail$rep_runoff), 6)
detail <- detail[, c("location", "race", "source", "dem", "rep", "voteshare",
                     "dem_runoff", "rep_runoff", "voteshare_runoff", "dem_win")]
names(detail)[4:5] <- c("dem_votes", "rep_votes")
write.csv(detail, file.path(log_dir, "target_data_detail.csv"), row.names = FALSE, na = "")

message(sprintf("oracle-output.csv: %d rows. Electoral votes %d, Senate seats %d, Senate control %s.",
                nrow(oracle), ev_dem, sen_seats_dem, sen_win_dem))
