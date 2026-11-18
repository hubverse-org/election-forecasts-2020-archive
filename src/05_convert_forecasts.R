#!/usr/bin/env Rscript
# Step 5. Convert every latest Zoltar forecast to one hubverse parquet file,
# model-output/<model_id>/<forecast_date>-<model_id>.parquet.
#
# Reads the raw snapshot (step 00) and uses the same mapping as step 01
# (R/zoltar_hubverse_map.R). Columns: forecast_date (date), target, location,
# race, output_type, output_type_id (character), value (double).
#
# Project rules (vote-share rescaling, pmf renormalisation, joint sample ids)
# come from src/settings.R via convert_forecast(), the same call step 01 uses.
#
# Logs:
#   src/logs/convert_forecasts.csv     one row per forecast file, with rescaling
#                                      and renormalisation counts
#   src/logs/dropped_predictions.csv   dropped elements by model, target, class, reason

suppressPackageStartupMessages({
  library(here)
  library(jsonlite)
  library(arrow)
})

source(here::here("src", "settings.R"))
source(here::here("R", "zoltar_hubverse_map.R"))

hub_path <- here::here()
snap     <- snapshot_dir()
mo_root  <- file.path(hub_path, "model-output")
log_dir  <- here::here("src", "logs")
dir.create(mo_root, showWarnings = FALSE)
dir.create(log_dir, showWarnings = FALSE)

idx <- read.csv(file.path(snap, "forecast_index.csv"), stringsAsFactors = FALSE,
                colClasses = c(forecast_id = "integer", timezero_date = "character",
                               is_latest = "logical"))
lat <- idx[idx$is_latest, ]
tinfo <- readRDS(here::here("inst", "cache", "zoltar_targets.rds"))
target_types <- vapply(tinfo, function(t) t$type, "")
units <- vapply(read_json(file.path(snap, "units.json")), function(u) u$abbreviation, "")
unit_map <- parse_units(units, UNIT_MODE, UNIT_PATTERN, UNIT_TASK_IDS)
stopifnot(all(unit_map$ok), all(lat$model_abbr %in% names(MODEL_ID_MAP)))

col_order <- c(ROUND_ID_COL, "target", UNIT_TASK_IDS, "output_type", "output_type_id", "value")
n <- nrow(lat)
log_l <- drop_l <- vector("list", n)
written <- character(n)
t0 <- Sys.time()
for (i in seq_len(n)) {
  model_id <- MODEL_ID_MAP[[lat$model_abbr[i]]]
  fl  <- flatten_forecast(read_zoltar_json(file.path(snap, lat$data_file[i])))
  res <- convert_forecast(fl, lat$model_abbr[i], target_types, unit_map, lat$timezero_date[i])
  if (res$n_out_of_bounds > 0) {
    stop(sprintf("%s: %d values outside VALUE_BOUNDS after rescaling", lat$data_file[i],
                 res$n_out_of_bounds), call. = FALSE)
  }
  out <- res$out[, col_order]
  out[[ROUND_ID_COL]] <- as.Date(out[[ROUND_ID_COL]])
  out$value <- as.numeric(out$value)
  out$output_type_id <- as.character(out$output_type_id)

  dir.create(file.path(mo_root, model_id), showWarnings = FALSE)
  rel <- file.path(model_id, sprintf("%s-%s.parquet", lat$timezero_date[i], model_id))
  arrow::write_parquet(out, file.path(mo_root, rel))
  written[i] <- rel

  st <- res$status
  log_l[[i]] <- data.frame(
    file = rel, zoltar_model = lat$model_abbr[i], forecast_id = lat$forecast_id[i],
    timezero = lat$timezero_date[i], elements = nrow(st),
    converted = sum(!is.na(st$output_type)), dropped = sum(!is.na(st$reason)),
    rows = nrow(out), point_output_type = res$point_output_type,
    point_case = res$point_case, values_rescaled = res$n_rescaled,
    pmf_sets_renormalised = res$n_pmf_renormalised, pmf_max_deviation = res$pmf_max_dev,
    pmf_zero_rows_added = res$n_pmf_zeros,
    stringsAsFactors = FALSE)
  d <- st[!is.na(st$reason), , drop = FALSE]
  if (nrow(d)) {
    d$model_id <- model_id
    drop_l[[i]] <- d
  }
  if (i %% 100L == 0L || i == n) {
    cat(sprintf("  %d/%d files (%.0fs)\n", i, n, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
}

conv <- do.call(rbind, log_l)
write.csv(conv, file.path(log_dir, "convert_forecasts.csv"), row.names = FALSE)

drops <- do.call(rbind, drop_l)
if (is.null(drops)) {
  drop_tab <- data.frame(model_id = character(), target = character(), class = character(),
                         reason = character(), elements = integer())
} else {
  drop_tab <- aggregate(element ~ model_id + target + class + reason, data = drops, FUN = length)
  names(drop_tab)[names(drop_tab) == "element"] <- "elements"
}
write.csv(drop_tab, file.path(log_dir, "dropped_predictions.csv"), row.names = FALSE)

# Files in model-output that this run did not write (stale from an older run).
existing <- list.files(mo_root, "\\.parquet$", recursive = TRUE)
stale <- setdiff(existing, written)
if (length(stale)) {
  cat("\nParquet files not written by this run (delete if obsolete):\n")
  cat(paste0("  ", stale), sep = "\n")
}

cat("\n--- summary ---\n")
cat(sprintf("files: %d   elements: %d   converted: %d   dropped: %d   rows: %d\n",
            nrow(conv), sum(conv$elements), sum(conv$converted), sum(conv$dropped), sum(conv$rows)))
print(table(conv$point_case, useNA = "ifany"))
cat(sprintf("vote-share values rescaled: %d   pmf sets renormalised: %d (max deviation %.2g)   pmf zero rows added: %d\n",
            sum(conv$values_rescaled), sum(conv$pmf_sets_renormalised),
            max(conv$pmf_max_deviation, na.rm = TRUE), sum(conv$pmf_zero_rows_added)))
if (nrow(drop_tab)) {
  cat("\ndropped elements:\n")
  print(drop_tab, row.names = FALSE)
}
