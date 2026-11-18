#!/usr/bin/env Rscript
# Step 2. Build hub-config/tasks.json with hubAdmin (schema v6.0.0).
#
# Built from what was submitted (inst/cache/hubverse_preview.rds, step 01),
# with names, descriptions and types from the Zoltar targets.
#
# Design:
#   * One round. round_id_from_variable TRUE, round_id forecast_date (the
#     Zoltar timezero). All model tasks share the full list of forecast dates,
#     as the schema requires within a round.
#   * One model task per target and race (per target in "verbatim" unit mode).
#     Locations are those observed for that target and race.
#   * Every output type has is_required FALSE. This is an archive, and models
#     used different output types and quantile levels.
#   * Quantile and pmf output_type_id lists are the union of what any model
#     submitted. Schema v6 has only a `required` list for these, so a file with
#     fewer levels is reported as incomplete by the archive validator (06), as
#     in the precedent.
#   * pmf categories keep the Zoltar order for nominal targets.
#   * output_type_id_datatype is "character", since pmf ids are text.
#   * Value bounds come from VALUE_BOUNDS in settings.R (after rescaling).
#   * Samples are joint across locations: compound_taskid_set is the round ID
#     plus SAMPLE_GROUP_COLS (target and race), so location varies within a
#     sample. Ids look like "voteshare_dem_twoparty_pres_17".
#   * No target is step-ahead. Elections forecast one event.

suppressPackageStartupMessages({
  library(hubAdmin)
  library(jsonlite)
  library(here)
})

source(here::here("src", "settings.R"))
source(here::here("R", "zoltar_hubverse_map.R"))
options(hubAdmin.schema_version = SCHEMA_VERSION)

cache_dir <- here::here("inst", "cache")
hub_path  <- here::here()
if (!file.exists(file.path(cache_dir, "hubverse_preview.rds"))) {
  stop("Run src/01_inventory.R first.", call. = FALSE)
}
hub   <- readRDS(file.path(cache_dir, "hubverse_preview.rds"))
tinfo <- readRDS(file.path(cache_dir, "zoltar_targets.rds"))

all_dates <- sort(unique(as.character(hub[[ROUND_ID_COL]])))
task_by   <- c("target", if (UNIT_MODE == "split") "race")
keys      <- unique(hub[, task_by, drop = FALSE])
keys      <- keys[do.call(order, unname(as.list(keys))), , drop = FALSE]
cat(sprintf("%d forecast dates, %d model tasks\n", length(all_dates), nrow(keys)))

pmf_categories <- function(tid, observed) {
  t <- tinfo[[tid]]
  zc <- chr_vec(t$cats %||% list())
  if (identical(t$type, "binary")) zc <- c("true", "false")
  c(zc[zc %in% observed], sort(setdiff(observed, zc)))
}

build_model_task <- function(k) {
  tid <- keys$target[k]
  sel <- hub$target == tid
  if (UNIT_MODE == "split") sel <- sel & hub$race == keys$race[k]
  sub <- hub[sel, , drop = FALSE]
  t   <- tinfo[[tid]]
  if (is.null(t)) stop("no Zoltar target info for ", tid, call. = FALSE)

  ids <- list(
    create_task_id(ROUND_ID_COL, required = NULL, optional = all_dates),
    create_task_id("target", required = NULL, optional = tid)
  )
  if (UNIT_MODE == "split") {
    ids <- c(ids, list(
      create_task_id("location", required = NULL, optional = sort(unique(sub$location))),
      create_task_id("race", required = NULL, optional = keys$race[k])
    ))
  } else {
    ids <- c(ids, list(create_task_id("unit", required = NULL, optional = sort(unique(sub$unit)))))
  }
  task_ids <- do.call(create_task_ids, ids)

  ots <- list()
  types <- unique(sub$output_type)
  nonneg <- function(ot) all(sub$value[sub$output_type == ot] >= 0, na.rm = TRUE)
  b <- VALUE_BOUNDS[[tid]]
  vmin <- function(ot) if (!is.null(b)) b[1] else if (nonneg(ot)) 0L else NULL
  vmax <- if (!is.null(b)) b[2] else NULL
  if ("quantile" %in% types) {
    lv <- sort(unique(as.numeric(sub$output_type_id[sub$output_type == "quantile"])))
    ots <- c(ots, list(create_output_type_quantile(
      required = lv, is_required = FALSE, value_type = "double",
      value_minimum = vmin("quantile"), value_maximum = vmax)))
  }
  if ("pmf" %in% types) {
    cats <- pmf_categories(tid, unique(sub$output_type_id[sub$output_type == "pmf"]))
    ots <- c(ots, list(create_output_type_pmf(
      required = cats, is_required = FALSE, value_type = "double")))
  }
  if ("mean" %in% types) {
    both <- "median" %in% types
    ots <- c(ots, list(create_output_type_mean(
      is_required = FALSE, value_type = "double",
      value_minimum = if (both) NULL else vmin("mean"),
      value_maximum = if (both) NULL else vmax)))
  }
  if ("median" %in% types) {
    # hubAdmin flags identical mean and median items as duplicates (see the
    # precedent's 02_build_tasks_json.R), so median carries a lower bound.
    if ("mean" %in% types && !nonneg("median")) {
      stop("mean and median for ", tid, " need distinct bounds; edit 02", call. = FALSE)
    }
    ots <- c(ots, list(create_output_type_median(
      is_required = FALSE, value_type = "double",
      value_minimum = vmin("median"), value_maximum = vmax)))
  }
  if ("sample" %in% types) {
    s <- sub[sub$output_type == "sample", ]
    per_task <- table(group_key(s, c(ROUND_ID_COL, UNIT_TASK_IDS, "target", "model_id")))
    ots <- c(ots, list(create_output_type_sample(
      is_required = FALSE, output_type_id_type = "character",
      max_length = max(nchar(s$output_type_id)),
      min_samples_per_task = as.integer(min(per_task)),
      max_samples_per_task = as.integer(max(per_task)),
      compound_taskid_set = c(ROUND_ID_COL, SAMPLE_GROUP_COLS),
      value_type = "double", value_minimum = vmin("sample"), value_maximum = vmax)))
  }
  output_type <- do.call(create_output_type, ots)

  tm <- create_target_metadata(create_target_metadata_item(
    target_id     = tid,
    target_name   = t$outcome_variable %||% tid,
    target_units  = if (tid %in% names(TARGET_UNITS)) TARGET_UNITS[[tid]] else "unspecified",
    target_keys   = list(target = tid),
    description   = t$description %||% NULL,
    target_type   = t$type,
    is_step_ahead = FALSE
  ))

  cat(sprintf("  %-24s %-7s locations %3d, output types: %s\n", tid,
              if (UNIT_MODE == "split") keys$race[k] else "",
              length(unique(if (UNIT_MODE == "split") sub$location else sub$unit)),
              paste(types, collapse = ", ")))
  create_model_task(task_ids = task_ids, output_type = output_type, target_metadata = tm)
}

mts <- do.call(create_model_tasks, lapply(seq_len(nrow(keys)), build_model_task))
round1 <- create_round(
  round_id_from_variable = TRUE,
  round_id = ROUND_ID_COL,
  model_tasks = mts,
  submissions_due = list(start = min(all_dates), end = max(all_dates))
)
cfg <- create_config(create_rounds(round1), output_type_id_datatype = "character")

dir.create(file.path(hub_path, "hub-config"), showWarnings = FALSE)
write_config(cfg, hub_path = hub_path, overwrite = TRUE, silent = FALSE)
dest <- file.path(hub_path, "hub-config", "tasks.json")
cat(sprintf("wrote %s (%.1f KB)\n", dest, file.size(dest) / 1024))

# write_config() serialises with jsonlite's default of 4 decimal digits. Make
# sure no quantile level was rounded on the way out.
written <- read_json(dest)
for (mt in written$rounds[[1]]$model_tasks) {
  q <- mt$output_type$quantile
  if (is.null(q)) next
  tid <- mt$task_ids$target$optional[[1]]
  got <- id_chr(as.numeric(unlist(q$output_type_id$required)))
  want <- id_chr(sort(unique(as.numeric(hub$output_type_id[hub$output_type == "quantile" & hub$target == tid]))))
  if (!all(got %in% want)) {
    stop("quantile levels for ", tid, " changed when written to JSON: ",
         paste(setdiff(got, want), collapse = ", "), call. = FALSE)
  }
}

cat("\n--- validate_config ---\n")
v <- validate_config(hub_path = hub_path, config = "tasks")
print(v)
if (!isTRUE(v)) {
  stop("tasks.json is not valid; see view_config_val_errors(v).", call. = FALSE)
}
