#!/usr/bin/env Rscript
# Step 1. Inventory of what was submitted to Zoltar project 218.
#
# Reads the raw snapshot from step 0 (no Zoltar access needed), flattens every
# forecast, runs the hubverse mapping as a dry run, and writes the tables the
# team reviews before tasks.json is built. The Zoltar project config lists
# targets and units, but not which units carry which targets, which prediction
# classes each model used, or which quantile levels. This step finds out.
#
# Usage, from the repo root:
#   Rscript src/01_inventory.R
#
# Output:
#   inst/cache/predictions.rds        every Zoltar value, one row each (latest versions)
#   inst/cache/hubverse_preview.rds   the mapped hubverse rows (input to step 02)
#   inst/cache/element_status.rds     converted or dropped, per prediction element
#   inst/cache/zoltar_targets.rds     Zoltar target details
#   src/inventory/*.csv               tables for review
#   src/inventory/INVENTORY.md        summary for review

suppressPackageStartupMessages({
  library(here)
  library(jsonlite)
})

source(here::here("src", "settings.R"))
source(here::here("R", "zoltar_hubverse_map.R"))

snap      <- snapshot_dir()
inv_dir   <- here::here("src", "inventory")
cache_dir <- here::here("inst", "cache")
dir.create(inv_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(file.path(snap, "forecast_index.csv"))) {
  stop("No snapshot at ", snap, ". Run src/00_snapshot_zoltar.R first.", call. = FALSE)
}

write_inv <- function(df, name) {
  write.csv(df, file.path(inv_dir, name), row.names = FALSE, na = "")
  invisible(df)
}
collapse <- function(x) paste(sort(unique(x[!is.na(x)])), collapse = " ")

# ---- index ------------------------------------------------------------------
idx <- read.csv(file.path(snap, "forecast_index.csv"), stringsAsFactors = FALSE,
                colClasses = c(forecast_id = "integer", model_id = "integer",
                               timezero_date = "character", is_latest = "logical"))
lat <- idx[idx$is_latest, ]
cat(sprintf("forecasts: %d listed, %d latest versions\n", nrow(idx), nrow(lat)))

# ---- targets -----------------------------------------------------------------
tfiles <- list.files(file.path(snap, "targets"), "\\.json$", full.names = TRUE)
tinfo  <- lapply(tfiles, read_json)
names(tinfo) <- vapply(tinfo, function(t) t$name, "")
saveRDS(tinfo, file.path(cache_dir, "zoltar_targets.rds"))
targets <- data.frame(
  target           = names(tinfo),
  zoltar_type      = vapply(tinfo, function(t) t$type %||% NA_character_, ""),
  is_step_ahead    = vapply(tinfo, function(t) isTRUE(t$is_step_ahead), NA),
  outcome_variable = vapply(tinfo, function(t) t$outcome_variable %||% NA_character_, ""),
  description      = vapply(tinfo, function(t) t$description %||% NA_character_, ""),
  cats             = vapply(tinfo, function(t) paste(chr_vec(t$cats %||% list()), collapse = " | "), ""),
  range            = vapply(tinfo, function(t) paste(chr_vec(t$range %||% list()), collapse = " to "), ""),
  stringsAsFactors = FALSE
)
target_types <- setNames(targets$zoltar_type, targets$target)
write_inv(targets, "targets.csv")

# ---- units --------------------------------------------------------------------
units <- vapply(read_json(file.path(snap, "units.json")), function(u) u$abbreviation, "")
unit_map <- parse_units(units, UNIT_MODE, UNIT_PATTERN, UNIT_TASK_IDS)
write_inv(unit_map, "unit_map.csv")
if (any(!unit_map$ok)) {
  stop("Units that do not match UNIT_PATTERN: ",
       paste(unit_map$zoltar_unit[!unit_map$ok], collapse = ", "), call. = FALSE)
}
cat(sprintf("units: %d, all parse\n", nrow(unit_map)))

# ---- models -------------------------------------------------------------------
missing_map <- setdiff(unique(lat$model_abbr), names(MODEL_ID_MAP))
if (length(missing_map)) {
  stop("Add these Zoltar models to MODEL_ID_MAP in src/settings.R: ",
       paste(missing_map, collapse = ", "), call. = FALSE)
}

# ---- flatten and map every latest forecast --------------------------------------
n <- nrow(lat)
flat_l <- out_l <- status_l <- point_l <- vector("list", n)
for (i in seq_len(n)) {
  fc <- read_zoltar_json(file.path(snap, lat$data_file[i]))
  fl <- flatten_forecast(fc)
  res <- convert_forecast(fl, lat$model_abbr[i], target_types, unit_map, lat$timezero_date[i])
  tag <- function(df) {
    df$model_abbr <- rep(lat$model_abbr[i], nrow(df))
    df$forecast_id <- rep(lat$forecast_id[i], nrow(df))
    df$timezero <- rep(lat$timezero_date[i], nrow(df))
    df
  }
  flat_l[[i]] <- tag(fl)
  out_l[[i]] <- tag(res$out)
  status_l[[i]] <- tag(res$status)
  point_l[[i]] <- data.frame(model_abbr = lat$model_abbr[i], forecast_id = lat$forecast_id[i],
                             timezero = lat$timezero_date[i],
                             point_output_type = res$point_output_type,
                             point_case = res$point_case,
                             n_rescaled = res$n_rescaled,
                             n_pmf_renormalised = res$n_pmf_renormalised,
                             pmf_max_dev = res$pmf_max_dev,
                             n_pmf_too_far = res$n_pmf_too_far,
                             n_pmf_zeros = res$n_pmf_zeros,
                             n_pmf_not_filled = res$n_pmf_not_filled,
                             n_out_of_bounds = res$n_out_of_bounds,
                             stringsAsFactors = FALSE)
  if (i %% 100L == 0L || i == n) cat(sprintf("  mapped %d/%d\n", i, n))
}
pred   <- do.call(rbind, flat_l)
hub    <- do.call(rbind, out_l)
status <- do.call(rbind, status_l)
points <- do.call(rbind, point_l)
hub$model_id <- unname(MODEL_ID_MAP[hub$model_abbr])
saveRDS(pred,   file.path(cache_dir, "predictions.rds"))
saveRDS(hub,    file.path(cache_dir, "hubverse_preview.rds"))
saveRDS(status, file.path(cache_dir, "element_status.rds"))

# One row per prediction element, with unit task IDs.
els <- status
els <- cbind(els, unit_map[match(els$unit, unit_map$zoltar_unit), UNIT_TASK_IDS, drop = FALSE])
els$zoltar_type <- unname(target_types[els$target])

# ---- tables ------------------------------------------------------------------------
count_by <- function(df, by, extra = NULL) {
  key <- group_key(df, by)
  first <- !duplicated(key)
  out <- df[first, by, drop = FALSE]
  out$n <- as.integer(table(key)[key[first]])
  if (!is.null(extra)) for (nm in names(extra)) {
    out[[nm]] <- vapply(split(df[[extra[[nm]]]], key)[key[first]], collapse, "")
  }
  out <- out[do.call(order, unname(as.list(out[by]))), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Prediction classes per target (elements).
t_class <- count_by(els, c("target", "zoltar_type", "class"), list(models = "model_abbr"))
names(t_class)[names(t_class) == "n"] <- "n_elements"
write_inv(t_class, "elements_by_target_class.csv")

# Which locations carry which target and race.
if (UNIT_MODE == "split") {
  t_race <- count_by(els, c("target", "race"), list(locations = "location", models = "model_abbr"))
  t_race$n_locations <- lengths(strsplit(t_race$locations, " "))
  names(t_race)[names(t_race) == "n"] <- "n_elements"
  write_inv(t_race, "targets_by_race.csv")
}
t_unit <- count_by(els, c("target", "unit"), list(models = "model_abbr"))
names(t_unit)[names(t_unit) == "n"] <- "n_elements"
write_inv(t_unit, "targets_by_unit.csv")

# Quantile levels, bin categories, samples, named and mode predictions.
q <- pred[pred$class == "quantile" & !pred$retracted, ]
if (nrow(q)) {
  q$level <- id_chr(q$quantile)
  ql <- count_by(q, c("target", "level"), list(models = "model_abbr"))
  ql <- ql[order(ql$target, as.numeric(ql$level)), ]
  names(ql)[names(ql) == "n"] <- "n_values"
  write_inv(ql, "quantile_levels.csv")
  qs <- count_by(q[!duplicated(paste(q$forecast_id, q$element)), ], c("model_abbr", "target"))
  q$el <- paste(q$forecast_id, q$element)
  qs$levels_per_element <- vapply(seq_len(nrow(qs)), function(j) {
    sub <- q[q$model_abbr == qs$model_abbr[j] & q$target == qs$target[j], ]
    paste(sort(unique(tapply(sub$level, sub$el, length))), collapse = " ")
  }, "")
  names(qs)[names(qs) == "n"] <- "n_elements"
  write_inv(qs, "quantile_sets_by_model.csv")
}
b <- pred[pred$class == "bin" & !pred$retracted, ]
if (nrow(b)) {
  bc <- count_by(b, c("target", "cat"), list(models = "model_abbr"))
  names(bc)[names(bc) == "n"] <- "n_values"
  write_inv(bc, "bin_categories.csv")
}
s <- pred[pred$class == "sample" & !pred$retracted, ]
if (nrow(s)) {
  s$el <- paste(s$forecast_id, s$element)
  ss <- aggregate(sample_idx ~ model_abbr + target, data = s, FUN = max)
  names(ss)[3] <- "max_samples"
  write_inv(ss, "sample_sizes.csv")
}
nm <- pred[pred$class %in% c("named", "mode") & !pred$retracted, ]
if (nrow(nm)) {
  nm$family[is.na(nm$family)] <- ""
  write_inv(count_by(nm, c("model_abbr", "target", "class", "family")), "named_and_mode.csv")
}

# Value ranges, to choose value minimums and target units.
vr_src <- pred[!pred$retracted & pred$class %in% c("quantile", "point", "mean", "median", "sample", "mode"), ]
vr_src <- vr_src[!is.na(vr_src$value_num), ]
if (nrow(vr_src)) {
  vr <- do.call(rbind, lapply(split(vr_src, group_key(vr_src, c("target", "class"))), function(d) {
    data.frame(target = d$target[1], class = d$class[1], min = min(d$value_num),
               max = max(d$value_num), n_values = nrow(d), stringsAsFactors = FALSE)
  }))
  rownames(vr) <- NULL
  write_inv(vr[order(vr$target, vr$class), ], "value_ranges.csv")
}
if (nrow(b)) {
  ps <- tapply(b$prob, paste(b$forecast_id, b$element), sum)
  write_inv(data.frame(n_bin_elements = length(ps), min_sum = min(ps), max_sum = max(ps),
                       n_off_by_more_than_tol = sum(abs(ps - 1) > PMF_SUM_TOL)),
            "bin_probability_sums.csv")
}

# Models and dates.
md <- do.call(rbind, lapply(split(idx, idx$model_abbr), function(d) {
  l <- d[d$is_latest, ]
  data.frame(zoltar_model = d$model_abbr[1], model_id = unname(MODEL_ID_MAP[d$model_abbr[1]]),
             forecasts = nrow(l), versions = nrow(d), first = min(l$timezero_date),
             last = max(l$timezero_date), elements = sum(l$n_elements),
             first_issued = min(d$issued_at), last_issued = max(d$issued_at),
             stringsAsFactors = FALSE)
}))
rownames(md) <- NULL
write_inv(md, "models.csv")

# Point rule outcome per model.
pr <- count_by(points, c("model_abbr", "point_case", "point_output_type"))
names(pr)[names(pr) == "n"] <- "n_forecasts"
write_inv(pr, "point_rule_by_model.csv")

# Project rules applied after mapping (settings.R), per model.
tr <- do.call(rbind, lapply(split(points, points$model_abbr), function(d) {
  data.frame(model_abbr = d$model_abbr[1], forecasts = nrow(d),
             values_rescaled = sum(d$n_rescaled),
             pmf_sets_renormalised = sum(d$n_pmf_renormalised),
             files_with_renormalised_pmf = sum(d$n_pmf_renormalised > 0),
             pmf_max_deviation = signif(max(d$pmf_max_dev, na.rm = TRUE), 3),
             pmf_sets_too_far_from_1 = sum(d$n_pmf_too_far),
             pmf_zero_rows_added = sum(d$n_pmf_zeros),
             files_with_zero_rows = sum(d$n_pmf_zeros > 0),
             pmf_sets_not_filled = sum(d$n_pmf_not_filled),
             values_out_of_bounds = sum(d$n_out_of_bounds),
             stringsAsFactors = FALSE)
}))
rownames(tr) <- NULL
write_inv(tr, "transformations_by_model.csv")

# Value ranges in the hubverse rows, after rescaling.
num_hub <- hub[hub$output_type %in% c("mean", "median", "quantile", "sample"), ]
if (nrow(num_hub)) {
  hr <- do.call(rbind, lapply(split(num_hub, group_key(num_hub, c("target", "output_type", "model_id"))), function(d) {
    data.frame(target = d$target[1], output_type = d$output_type[1], model_id = d$model_id[1],
               min = min(d$value, na.rm = TRUE), max = max(d$value, na.rm = TRUE),
               n_na = sum(is.na(d$value)), n_rows = nrow(d), stringsAsFactors = FALSE)
  }))
  rownames(hr) <- NULL
  write_inv(hr[order(hr$target, hr$output_type, hr$model_id), ], "hubverse_value_ranges.csv")
}

# Samples: draws per modeling task, and ids per group.
smp <- hub[hub$output_type == "sample", ]
if (nrow(smp)) {
  per_task <- table(group_key(smp, c("model_id", ROUND_ID_COL, "target", UNIT_TASK_IDS)))
  ids_per_group <- tapply(smp$output_type_id, group_key(smp, c("model_id", ROUND_ID_COL, SAMPLE_GROUP_COLS)),
                          function(x) length(unique(x)))
  write_inv(data.frame(sample_rows = nrow(smp),
                       modeling_tasks = length(per_task),
                       min_draws_per_task = min(per_task), max_draws_per_task = max(per_task),
                       min_ids_per_group = min(ids_per_group), max_ids_per_group = max(ids_per_group)),
            "samples_hubverse.csv")
}

# Hubverse output types per model task (target x race).
task_by <- c("target", if (UNIT_MODE == "split") "race")
hub_ot <- count_by(hub, c(task_by, "output_type"), list(models = "model_id"))
names(hub_ot)[names(hub_ot) == "n"] <- "n_rows"
write_inv(hub_ot, "output_types_by_task.csv")

# Dropped elements.
dr <- els[!is.na(els$reason), ]
drop_tab <- if (nrow(dr)) count_by(dr, c("model_abbr", "target", "class", "reason")) else
  data.frame(model_abbr = character(), target = character(), class = character(),
             reason = character(), n = integer())
names(drop_tab)[names(drop_tab) == "n"] <- "n_elements"
write_inv(drop_tab, "dropped_elements.csv")

# Reconciliation against the Zoltar project page.
exp <- EXPECTED_COUNTS[[as.character(ZOLTAR_PROJECT_ID)]]
n_conv <- sum(!is.na(status$output_type))
n_drop <- sum(!is.na(status$reason))
rec <- data.frame(
  check = c("forecasts (latest versions)", "forecasts (all versions)",
            "prediction elements (latest)", "prediction elements (all versions)",
            "elements converted", "elements dropped", "converted + dropped = latest elements",
            "hubverse rows (incl. added pmf zeros)"),
  value = as.character(c(nrow(lat), nrow(idx), nrow(status), sum(idx$n_elements),
                         n_conv, n_drop, n_conv + n_drop, nrow(hub))),
  expected = as.character(c(exp[["forecasts"]], exp[["forecasts"]], exp[["elements"]],
                            exp[["elements"]], NA, NA, nrow(status),
                            sum(status$n_rows) + sum(points$n_pmf_zeros))),
  stringsAsFactors = FALSE
)
rec$ok <- ifelse(is.na(rec$expected), "", ifelse(rec$value == rec$expected, "yes", "NO"))
write_inv(rec, "reconciliation.csv")

# ---- INVENTORY.md ----------------------------------------------------------------
md_table <- function(df) {
  if (!nrow(df)) return("(none)")
  df[] <- lapply(df, function(x) { x <- as.character(x); x[is.na(x)] <- ""; gsub("\\|", "/", x) })
  c(paste0("| ", paste(names(df), collapse = " | "), " |"),
    paste0("|", paste(rep(" --- ", ncol(df)), collapse = "|"), "|"),
    apply(df, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}
short <- function(x, n = 80) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 3), "..."), x)

lines <- c(
  "# Inventory of Zoltar project 218 (Election Forecasts)",
  "",
  sprintf("Built %s from the snapshot in `%s`. Generated by `src/01_inventory.R`; do not edit by hand.",
          format(Sys.Date()), basename(snap)),
  "",
  "## Reconciliation", "", md_table(rec), "",
  "## Models", "", md_table(md[, c("zoltar_model", "model_id", "forecasts", "versions", "first", "last", "elements")]), "",
  "## Targets", "", md_table(transform(targets[, c("target", "zoltar_type", "cats", "range")], cats = short(cats))), "",
  "## Prediction classes by target", "",
  md_table(transform(t_class, models = short(models, 60))), ""
)
if (UNIT_MODE == "split") {
  lines <- c(lines, "## Targets by race", "",
             md_table(transform(t_race[, c("target", "race", "n_elements", "n_locations", "locations")],
                                locations = short(locations, 60))), "")
}
lines <- c(lines,
  "## Hubverse output types by model task", "",
  md_table(transform(hub_ot, models = short(models, 60))), "",
  "## Project rules applied", "",
  "Vote-share rescaling, pmf renormalisation, zero-probability categories and value bounds, from `src/settings.R`.", "",
  md_table(tr), "",
  "## Point predictions", "",
  "Points equal to their 0.5 quantile become `median`, otherwise `mean`. `no_q50` means the file had no 0.5 quantile for any point; those use `POINT_NO_MEDIAN_DEFAULT`.", "",
  md_table(pr), "",
  "## Dropped prediction elements", "", md_table(drop_tab), "",
  "## Files for review", "",
  paste0("- `src/inventory/", sort(list.files(inv_dir, "\\.csv$")), "`")
)
writeLines(lines, file.path(inv_dir, "INVENTORY.md"))

cat("\n")
print(rec, row.names = FALSE)
cat("\nWrote", file.path(inv_dir, "INVENTORY.md"), "\n")
cat("Review it with the team before running src/02_build_tasks_json.R.\n")
