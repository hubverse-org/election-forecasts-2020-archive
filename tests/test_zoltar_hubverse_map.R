#!/usr/bin/env Rscript
# Tests for R/zoltar_hubverse_map.R. Base R only, no testthat, so they run
# anywhere R runs. From the repo root:
#   Rscript tests/test_zoltar_hubverse_map.R
# Fixtures are R lists shaped like jsonlite::fromJSON(simplifyVector = FALSE)
# output for Zoltar forecast JSON (https://docs.zoltardata.com/fileformats/).

source(file.path("R", "zoltar_hubverse_map.R"))

n_pass <- 0L
expect <- function(cond, msg) {
  if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE)
  n_pass <<- n_pass + 1L
}

el <- function(unit, target, class, prediction) {
  list(unit = unit, target = target, class = class, prediction = prediction)
}

target_types <- c(ec_win_dem = "nominal", ev_won_dem = "continuous",
                  popvote_win_dem = "binary", senate_seats_won_dem = "discrete",
                  senate_win_dem = "binary", voteshare_dem_twoparty = "continuous")

pattern <- "^([A-Z]{2}(?:-[0-9])?)-(pres|sen|sen-sp)$"

# ---- parse_units on the 93 real project 218 units --------------------------
units218 <- c("TX-sen","AR-sen","NE-3-pres","NE-2-pres","NE-1-pres","ME-2-pres",
  "ME-1-pres","DC-pres","GA-sen-sp","WY-sen","WY-pres","WI-pres","WV-sen","WV-pres",
  "WA-pres","VA-sen","VA-pres","VT-pres","UT-pres","TX-pres","TN-sen","TN-pres",
  "SD-sen","SD-pres","SC-sen","SC-pres","RI-sen","RI-pres","PA-pres","OR-sen",
  "OR-pres","OK-sen","OK-pres","OH-pres","ND-pres","NC-sen","NC-pres","NY-pres",
  "NM-sen","NM-pres","NJ-sen","NJ-pres","NH-sen","NH-pres","NV-pres","NE-sen",
  "NE-pres","MT-sen","MT-pres","MO-pres","MS-sen","MS-pres","MN-sen","MN-pres",
  "MI-sen","MI-pres","MA-sen","MA-pres","MD-pres","ME-sen","ME-pres","LA-sen",
  "LA-pres","KY-sen","KY-pres","KS-sen","KS-pres","IA-sen","IA-pres","IN-pres",
  "IL-sen","IL-pres","ID-sen","ID-pres","HI-pres","GA-sen","GA-pres","FL-pres",
  "DE-sen","DE-pres","CT-pres","CO-sen","CO-pres","CA-pres","AR-pres","AZ-sen",
  "AZ-pres","AK-sen","AK-pres","AL-sen","AL-pres","US-sen","US-pres")
um <- parse_units(c(units218, "ZZ-gov"), "split", pattern, c("location", "race"))
expect(identical(names(um), c("zoltar_unit", "location", "race", "ok")), "unit_map columns")
expect(all(um$ok[1:93]) && !um$ok[94], "all 93 units parse, a bad one does not")
expect(length(unique(um$location[1:93])) == 57L, "57 locations")
expect(setequal(um$race[1:93], c("pres", "sen", "sen-sp")), "3 races")
expect(um$location[um$zoltar_unit == "NE-2-pres"] == "NE-2", "NE-2-pres location")
expect(um$race[um$zoltar_unit == "GA-sen-sp"] == "sen-sp", "GA-sen-sp race")
expect(sum(um$race == "pres", na.rm = TRUE) == 57L, "57 pres units")
expect(sum(um$race == "sen", na.rm = TRUE) == 35L, "35 sen units")
umv <- parse_units(units218, "verbatim", task_ids = "unit")
expect(identical(names(umv), c("zoltar_unit", "unit", "ok")) && all(umv$ok), "verbatim mode")

# ---- hubAdmin fuzzy task ID matching ---------------------------------------
# hubAdmin::create_task_id() calls agrep() against the schema's task ID names
# and, if a near match exists, asks Y/N, which aborts in Rscript. Make sure the
# custom task IDs have no near match in the v6.0.0 schema.
schema_task_ids <- c("origin_date", "forecast_date", "scenario_id", "location",
                     "target", "target_date", "target_end_date", "horizon", "age_group")
for (nm in c("race", "unit")) {
  hit <- utils::head(agrep(nm, schema_task_ids, value = TRUE), 1)
  expect(length(hit) == 0L, paste("no fuzzy schema match for task ID", nm))
}

# ---- flatten_forecast --------------------------------------------------------
fc <- list(meta = list(), predictions = list(
  el("US-pres", "ec_win_dem", "bin", list(cat = list("Dem", "Rep", "tie"), prob = list(0.89, 0.1, 0.01))),
  el("US-sen", "senate_win_dem", "bin", list(cat = list(TRUE, FALSE), prob = list(0.75, 0.25))),
  el("US-pres", "ev_won_dem", "quantile", list(quantile = list(0.025, 0.5, 0.975), value = list(250L, 348L, 413L))),
  el("US-pres", "ev_won_dem", "point", list(value = 348L)),
  el("NE-2-pres", "voteshare_dem_twoparty", "named", list(family = "norm", param1 = 0.52, param2 = 0.03)),
  el("GA-sen-sp", "voteshare_dem_twoparty", "mode", list(value = 0.5)),
  el("US-sen", "senate_seats_won_dem", "sample", list(sample = list(48L, 50L, 51L))),
  el("AK-sen", "senate_win_dem", "point", list(value = TRUE)),
  el("CA-pres", "voteshare_dem_twoparty", "quantile", NULL),
  el("ZZ-gov", "voteshare_dem_twoparty", "point", list(value = 0.4)),
  el("US-pres", "ev_won_dem", "mean", list(value = 340.5)),
  el("US-sen", "senate_seats_won_dem", "median", list(value = 50L)),
  el("US-pres", "popvote_win_dem", "median", list(value = TRUE))
))
fl <- flatten_forecast(fc)
expect(identical(names(fl), FLAT_COLS), "flat columns")
expect(nrow(fl) == 3 + 2 + 3 + 1 + 1 + 1 + 3 + 1 + 1 + 1 + 1 + 1 + 1, "flat row count")
expect(length(unique(fl$element)) == 13L, "13 elements")
expect(identical(fl$cat[fl$element == 2], c("true", "false")), "boolean cats -> true/false")
expect(is.numeric(fl$value_num) && fl$value_num[fl$element == 4] == 348, "numeric point value")
expect(fl$value_chr[fl$element == 8] == "true", "boolean point kept as text")
expect(isTRUE(fl$retracted[fl$element == 9]), "retracted element flagged")
expect(fl$family[fl$element == 5] == "norm" && fl$param2[fl$element == 5] == 0.03, "named params")
expect(identical(fl$sample_idx[fl$element == 7], 1:3), "sample index")
expect(nrow(flatten_forecast(list(predictions = list()))) == 0L, "empty forecast")
err <- tryCatch(flatten_forecast(list(predictions = list(el("US-pres", "ev_won_dem", "cdf", list(value = 1))))),
                error = function(e) conditionMessage(e))
expect(grepl("unknown Zoltar class", err), "unknown class errors")

# ---- zoltar_to_hubverse --------------------------------------------------------
res <- zoltar_to_hubverse(fl, target_types, um, "2020-11-03")
st <- res$status
reason_of <- function(i) st$reason[st$element == i]
ot_of <- function(i) st$output_type[st$element == i]
expect(ot_of(1) == "pmf" && ot_of(2) == "pmf", "bins -> pmf")
expect(ot_of(3) == "quantile", "quantile -> quantile")
expect(ot_of(4) == "median" && res$point_case == "all_match", "point equal to q50 -> median")
expect(reason_of(5) == "named_distribution", "named dropped")
expect(reason_of(6) == "mode", "mode dropped")
expect(ot_of(7) == "sample", "sample kept")
expect(reason_of(8) == "point_categorical", "binary point dropped")
expect(reason_of(9) == "retracted", "retracted dropped")
expect(reason_of(10) == "unit_unparsed", "bad unit dropped")
expect(ot_of(11) == "mean", "mean kept")
expect(ot_of(12) == "median", "numeric median kept")
expect(reason_of(13) == "median_categorical", "binary median dropped")
expect(all(xor(is.na(st$output_type), is.na(st$reason))), "each element converted xor dropped")
# Rows: converted elements' rows only.
expect(sum(st$n_rows) == nrow(res$out), "status n_rows sums to output rows")
expect(nrow(res$out) == 3 + 2 + 3 + 1 + 3 + 1 + 1, "output row count")
o <- res$out
expect(identical(names(o), c("forecast_date", "target", "location", "race",
                             "output_type", "output_type_id", "value")), "output columns")
expect(all(o$forecast_date == "2020-11-03"), "round id column")
expect(identical(o$output_type_id[o$output_type == "quantile"], c("0.025", "0.5", "0.975")), "quantile ids")
expect(identical(o$output_type_id[o$target == "senate_win_dem"], c("true", "false")), "binary pmf ids")
expect(all(is.na(o$output_type_id[o$output_type %in% c("mean", "median")])), "mean/median ids NA")
expect(identical(o$output_type_id[o$output_type == "sample"], c("1", "2", "3")), "sample ids")
expect(o$location[o$target == "ec_win_dem"][1] == "US" && o$race[o$target == "ec_win_dem"][1] == "pres", "split task ids")
expect(check_rows_unique(o, c("forecast_date", "target", "location", "race")) == 0L, "no duplicate rows")
expect(nrow(check_pmf_sums(o, c("forecast_date", "target", "location", "race"))) == 0L, "pmf sums to 1")
expect(length(check_quantiles_monotone(o, c("forecast_date", "target", "location", "race"))) == 0L, "monotone")

# Point with no 0.5 quantile anywhere -> project default.
fc2 <- list(predictions = list(
  el("TX-pres", "voteshare_dem_twoparty", "point", list(value = 0.48)),
  el("TX-pres", "voteshare_dem_twoparty", "quantile", list(quantile = list(0.1, 0.9), value = list(0.45, 0.51)))))
r2 <- zoltar_to_hubverse(flatten_forecast(fc2), target_types, um, "2020-10-01")
expect(r2$point_case == "no_q50" && r2$point_output_type == "mean", "no q50 -> default mean")
r2b <- zoltar_to_hubverse(flatten_forecast(fc2), target_types, um, "2020-10-01", no_median_default = "median")
expect(r2b$point_output_type == "median", "no q50 -> default can be median")

# Point that differs from its 0.5 quantile -> mean.
fc3 <- list(predictions = list(
  el("TX-pres", "voteshare_dem_twoparty", "point", list(value = 0.48)),
  el("TX-pres", "voteshare_dem_twoparty", "quantile", list(quantile = list(0.5), value = list(0.47)))))
r3 <- zoltar_to_hubverse(flatten_forecast(fc3), target_types, um, "2020-10-01")
expect(r3$point_case == "mismatch" && r3$point_output_type == "mean", "mismatch -> mean")

# Point mapping onto an existing submitted mean -> point dropped, no duplicates.
fc4 <- list(predictions = list(
  el("TX-pres", "voteshare_dem_twoparty", "point", list(value = 0.48)),
  el("TX-pres", "voteshare_dem_twoparty", "mean", list(value = 0.481))))
r4 <- zoltar_to_hubverse(flatten_forecast(fc4), target_types, um, "2020-10-01")
expect(r4$status$reason[1] == "point_duplicates_mean" && r4$status$output_type[2] == "mean", "point collision dropped")
expect(check_rows_unique(r4$out, c("forecast_date", "target", "location", "race")) == 0L, "collision leaves unique rows")

# Unknown target.
fc5 <- list(predictions = list(el("TX-pres", "house_seats", "point", list(value = 1))))
r5 <- zoltar_to_hubverse(flatten_forecast(fc5), target_types, um, "2020-10-01")
expect(r5$status$reason == "unknown_target" && nrow(r5$out) == 0L, "unknown target dropped")

# Verbatim unit mode.
r6 <- zoltar_to_hubverse(fl, target_types, umv, "2020-11-03")
expect(identical(names(r6$out), c("forecast_date", "target", "unit", "output_type",
                                  "output_type_id", "value")), "verbatim output columns")

# ---- joint samples, binary and nominal draws -------------------------------------
fc7 <- list(predictions = list(
  el("TX-pres", "voteshare_dem_twoparty", "sample", list(sample = list(0.48, 0.51, 0.47))),
  el("NE-2-pres", "voteshare_dem_twoparty", "sample", list(sample = list(0.55, 0.58, 0.52))),
  el("TX-pres", "popvote_win_dem", "sample", list(sample = list(FALSE, TRUE, FALSE))),
  el("US-pres", "ec_win_dem", "sample", list(sample = list("Dem win", "Rep win", "Dem win")))))
r7 <- zoltar_to_hubverse(flatten_forecast(fc7), target_types, um, "2020-10-29",
                         sample_group_cols = c("target", "race"))
o7 <- r7$out
expect(r7$status$reason[4] == "sample_nominal", "nominal sample draws dropped")
expect(identical(o7$output_type_id[o7$target == "voteshare_dem_twoparty" & o7$location == "TX"],
                 c("voteshare_dem_twoparty_pres_1", "voteshare_dem_twoparty_pres_2", "voteshare_dem_twoparty_pres_3")),
       "joint sample ids by target, race and draw")
expect(identical(o7$output_type_id[o7$location == "TX" & o7$target == "voteshare_dem_twoparty"],
                 sub("_pres_", "_pres_", o7$output_type_id[o7$location == "NE-2"])), "same ids across locations")
expect(identical(o7$value[o7$target == "popvote_win_dem"], c(0, 1, 0)), "binary draws as 0/1")
expect(identical(o7$output_type_id[o7$target == "popvote_win_dem"],
                 paste0("popvote_win_dem_pres_", 1:3)), "binary sample ids")
spans <- tapply(group_key(o7, c("target", "race")), o7$output_type_id, function(x) length(unique(x)))
expect(all(spans == 1), "no sample id spans two model tasks")

# ---- project rules: rescale, renormalise, bounds ----------------------------------
x <- data.frame(forecast_date = "d", target = c("voteshare_dem_twoparty", "voteshare_dem_twoparty", "popvote_win_dem", "popvote_win_dem"),
                location = "TX", race = "pres", output_type = c("mean", "quantile", "pmf", "pmf"),
                output_type_id = c(NA, "0.5", "true", "false"), value = c(48.2, 47.9, 0.6001, 0.4),
                stringsAsFactors = FALSE)
rules <- list(list(target = "voteshare_dem_twoparty", models = c("jhk"), factor = 0.01))
rx <- rescale_values(x, "jhk", rules)
expect(rx$n == 2L && isTRUE(all.equal(rx$out$value[1:2], c(0.482, 0.479))), "percent to proportion")
expect(identical(rx$out$value[3:4], x$value[3:4]), "pmf untouched by rescale")
expect(rescale_values(x, "economist", rules)$n == 0L, "other models untouched")
tc <- c("forecast_date", "target", "location", "race")
nx <- normalize_pmf(rx$out, tc, 0.01)
expect(nx$n_renormalised == 1L && isTRUE(all.equal(sum(nx$out$value[3:4]), 1)), "pmf renormalised")
expect(abs(nx$max_dev_seen - 1e-4) < 1e-12, "max deviation reported")
far <- x; far$value[3] <- 0.9
expect(normalize_pmf(far, tc, 0.01)$n_too_far == 1L &&
       identical(normalize_pmf(far, tc, 0.01)$out$value[3], 0.9), "large deviation left alone")
bnd <- list(voteshare_dem_twoparty = c(0, 1))
expect(sum(check_value_bounds(x, bnd)) == 2L, "percent values flagged out of bounds")
expect(length(check_value_bounds(rx$out, bnd)) == 0L, "rescaled values within bounds")

cats <- list(ec_win_dem = c("Dem win", "Rep win", "tie"), popvote_win_dem = c("true", "false"))
pz <- data.frame(forecast_date = "d", target = c("ec_win_dem", "ec_win_dem", "popvote_win_dem", "popvote_win_dem"),
                 location = c("US", "US", "TX", "AK"), race = "pres", output_type = "pmf",
                 output_type_id = c("Dem win", "Rep win", "true", "true"),
                 value = c(0.9, 0.1, 1, 0.5), stringsAsFactors = FALSE)
cz <- complete_pmf(pz, tc, cats)
expect(cz$n_added == 2L, "two zero rows added (tie for US, false for TX)")
expect(cz$n_skipped == 1L, "group not summing to 1 left alone")
expect(identical(cz$out$value[cz$out$output_type_id == "tie"], 0) &&
       identical(cz$out$value[cz$out$location == "TX" & cz$out$output_type_id == "false"], 0), "zeros added")
expect(nrow(check_pmf_sums(cz$out[cz$out$location != "AK", ], tc)) == 0L, "completed sets still sum to 1")

# ---- checks catch bad data -----------------------------------------------------
bad <- data.frame(forecast_date = "d", target = "t", location = "US", race = "pres",
                  output_type = c("pmf", "pmf", "quantile", "quantile"),
                  output_type_id = c("a", "b", "0.1", "0.9"), value = c(0.7, 0.2, 5, 4),
                  stringsAsFactors = FALSE)
tc <- c("forecast_date", "target", "location", "race")
expect(nrow(check_pmf_sums(bad, tc)) == 1L, "pmf sum failure detected")
expect(length(check_quantiles_monotone(bad, tc)) == 1L, "non-monotone detected")
expect(check_rows_unique(rbind(bad, bad[1, ]), tc) == 1L, "duplicate row detected")

cat(sprintf("all %d checks passed\n", n_pass))
