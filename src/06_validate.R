#!/usr/bin/env Rscript
# Step 6. Validate the hub and reconcile it against Zoltar.
#
#   1. Hub config: hubValidations::check_config_hub_valid() and
#      hubAdmin::validate_config() for tasks and admin.
#   2. Model metadata: hubValidations::validate_model_metadata() per file.
#   3. Archive validator (fast, custom, every file). Checks file names, columns
#      and types, task ID values against tasks.json, output type IDs, pmf sums,
#      quantile order and duplicate rows. Missing quantile levels or pmf
#      categories are reported as information, not failures, because every
#      output type has is_required FALSE (see 02).
#   4. Reconciliation. One file per latest Zoltar forecast, and Zoltar elements
#      equal converted plus dropped, by model, target and class.
#   5. Spot-check list. Ten random forecasts with their Zoltar links, to compare
#      by hand against the Zoltar web view.
#
# Usage, from the repo root:
#   Rscript src/06_validate.R                # steps 1 to 5
#   Rscript src/06_validate.R --hubval=7     # also run hubValidations::validate_submission()
#                                            # on 7 files (one per model if possible)
#
# Logs go to src/logs/. Failures are documented in docs/known-validation-issues.md,
# not fixed in the data (precedent rule).

suppressPackageStartupMessages({
  library(here)
  library(jsonlite)
  library(arrow)
  library(hubAdmin)
  library(hubValidations)
})

source(here::here("src", "settings.R"))
source(here::here("R", "zoltar_hubverse_map.R"))
options(hubAdmin.schema_version = SCHEMA_VERSION)

hub_path <- here::here()
mo_root  <- file.path(hub_path, "model-output")
log_dir  <- here::here("src", "logs")
dir.create(log_dir, showWarnings = FALSE)
args <- commandArgs(trailingOnly = TRUE)
hv <- grep("^--hubval=", args, value = TRUE)
n_hubval <- if (length(hv)) as.integer(sub("^--hubval=", "", hv[1])) else 0L

# check_exec_error marks a check that crashed; count it as a failure.
is_fail <- function(x) inherits(x, c("check_failure", "check_error", "check_exec_error"))

# validate_submission() returns a hub_validations_collection (hubValidations
# 2.0.0 and later), a list of hub_validations lists. Flatten to the checks.
flatten_checks <- function(r) {
  out <- list()
  for (x in unclass(r)) {
    if (inherits(x, "hub_check")) out[[length(out) + 1L]] <- x
    else if (is.list(x)) out <- c(out, flatten_checks(x))
  }
  out
}

# ---- 1. hub config -------------------------------------------------------------
cat("--- 1. hub config ---\n")
cfg_hub <- check_config_hub_valid(hub_path = hub_path)
print(cfg_hub)
cfg_tasks <- validate_config(hub_path = hub_path, config = "tasks")
print(cfg_tasks)
cfg_admin <- validate_config(hub_path = hub_path, config = "admin")
print(cfg_admin)
if (is_fail(cfg_hub) || !isTRUE(cfg_tasks) || !isTRUE(cfg_admin)) {
  stop("Hub config is not valid. Fix hub-config/ before validating model output.", call. = FALSE)
}

# ---- 2. model metadata -----------------------------------------------------------
cat("\n--- 2. model metadata ---\n")
md_files <- list.files(file.path(hub_path, "model-metadata"), "\\.ya?ml$")
md_ok <- vapply(md_files, function(f) {
  r <- tryCatch(validate_model_metadata(hub_path = hub_path, file_path = f), error = function(e) e)
  !inherits(r, "error") && !any(vapply(flatten_checks(r), is_fail, logical(1)))
}, logical(1))
cat(sprintf("%d of %d metadata files valid\n", sum(md_ok), length(md_ok)))
if (any(!md_ok)) cat("invalid:", paste(md_files[!md_ok], collapse = ", "), "\n")

# ---- 3. archive validator ----------------------------------------------------------
cat("\n--- 3. archive validator ---\n")
tasks <- read_json(file.path(hub_path, "hub-config", "tasks.json"))
rnd <- tasks$rounds[[1]]
task_cols <- c(ROUND_ID_COL, "target", UNIT_TASK_IDS)
expected_cols <- c(task_cols, "output_type", "output_type_id", "value")
dates_ok <- unlist(rnd$model_tasks[[1]]$task_ids[[ROUND_ID_COL]]$optional)

# Allowed values per model task, keyed by target (and race).
mt_key_cols <- c("target", if (UNIT_MODE == "split") "race")
mts <- lapply(rnd$model_tasks, function(mt) {
  tid <- mt$task_ids
  list(
    key = paste(vapply(mt_key_cols, function(k) unlist(tid[[k]]$optional)[1], ""), collapse = "\r"),
    units = unlist(tid[[if (UNIT_MODE == "split") "location" else "unit"]]$optional),
    types = names(mt$output_type),
    ids = lapply(mt$output_type, function(o) {
      r <- o$output_type_id$required
      if (is.null(r)) NULL else id_chr(unlist(r))
    })
  )
})
names(mts) <- vapply(mts, `[[`, "", "key")
model_ids <- sub("\\.ya?ml$", "", md_files)

validate_file <- function(rel) {
  fail <- character()
  add <- function(...) fail <<- c(fail, sprintf(...))
  info_incomplete <- 0L
  m <- regmatches(rel, regexec("^([^/]+)/([0-9]{4}-[0-9]{2}-[0-9]{2})-(.+)\\.parquet$", rel))[[1]]
  if (length(m) != 4L) {
    add("file name does not match <model_id>/<date>-<model_id>.parquet")
    return(data.frame(file = rel, ok = FALSE, rows = NA, incomplete_groups = NA,
                      first_error = fail[1], n_errors = length(fail)))
  }
  if (m[2] != m[4]) add("folder %s does not match model %s in the file name", m[2], m[4])
  if (!m[4] %in% model_ids) add("no model metadata for %s", m[4])
  d <- tryCatch(as.data.frame(arrow::read_parquet(file.path(mo_root, rel))), error = function(e) e)
  if (inherits(d, "error")) {
    add("cannot read: %s", conditionMessage(d))
  } else {
    if (!setequal(names(d), expected_cols)) add("columns: %s", paste(names(d), collapse = ", "))
    else {
      if (!inherits(d[[ROUND_ID_COL]], "Date")) add("%s is not a date", ROUND_ID_COL)
      if (!is.character(d$output_type_id)) add("output_type_id is not character")
      if (!is.double(d$value)) add("value is not double")
      fd <- unique(as.character(d[[ROUND_ID_COL]]))
      if (length(fd) != 1L || fd != m[3]) add("%s %s does not match file name", ROUND_ID_COL, paste(fd, collapse = ","))
      if (!all(fd %in% dates_ok)) add("%s not in tasks.json", ROUND_ID_COL)
      if (any(!is.finite(d$value))) add("%d non-finite values", sum(!is.finite(d$value)))
      key <- group_key(d, mt_key_cols)
      unknown <- setdiff(unique(key), names(mts))
      if (length(unknown)) add("no model task for %s", paste(gsub("\r", "/", unknown), collapse = ", "))
      for (k in intersect(unique(key), names(mts))) {
        sub <- d[key == k, , drop = FALSE]
        mt <- mts[[k]]
        u <- sub[[if (UNIT_MODE == "split") "location" else "unit"]]
        if (!all(u %in% mt$units)) add("%s: units not in config: %s", gsub("\r", "/", k), paste(setdiff(u, mt$units), collapse = ","))
        bad_ot <- setdiff(unique(sub$output_type), mt$types)
        if (length(bad_ot)) add("%s: output types not in config: %s", gsub("\r", "/", k), paste(bad_ot, collapse = ","))
        for (ot in intersect(c("quantile", "pmf"), unique(sub$output_type))) {
          ids <- sub$output_type_id[sub$output_type == ot]
          if (!all(ids %in% mt$ids[[ot]])) add("%s: %s ids not in config: %s", gsub("\r", "/", k), ot,
                                               paste(utils::head(setdiff(ids, mt$ids[[ot]]), 5), collapse = ","))
          g <- split(ids, group_key(sub[sub$output_type == ot, ], task_cols))
          info_incomplete <- info_incomplete + sum(vapply(g, function(x) !all(mt$ids[[ot]] %in% x), logical(1)))
        }
        pt <- sub$output_type %in% c("mean", "median")
        if (any(!is.na(sub$output_type_id[pt]))) add("%s: mean/median with an output_type_id", gsub("\r", "/", k))
      }
      p <- d$output_type == "pmf"
      if (any(d$value[p] < 0 | d$value[p] > 1)) add("pmf values outside [0, 1]")
      ps <- check_pmf_sums(d, task_cols, PMF_SUM_TOL)
      if (nrow(ps)) add("%d pmf groups do not sum to 1 (e.g. %s = %.6f)", nrow(ps), ps$group[1], ps$sum[1])
      qm <- check_quantiles_monotone(d, task_cols)
      if (length(qm)) add("%d quantile groups decrease (e.g. %s)", length(qm), qm[1])
      du <- check_rows_unique(d, task_cols)
      if (du) add("%d duplicate rows", du)
      ob <- check_value_bounds(d, VALUE_BOUNDS)
      if (length(ob)) add("values outside VALUE_BOUNDS: %s", paste(names(ob), ob, sep = "=", collapse = ", "))
      s <- d[d$output_type == "sample", , drop = FALSE]
      if (nrow(s)) {
        # A joint sample id must stay within one target and race (model task).
        span <- tapply(group_key(s, SAMPLE_GROUP_COLS), s$output_type_id, function(x) length(unique(x)))
        if (any(span > 1)) add("%d sample ids span more than one model task", sum(span > 1))
        n_draws <- table(group_key(s, task_cols))
        if (length(unique(n_draws)) > 1) add("draws per task vary (%s)", paste(range(n_draws), collapse = " to "))
      }
    }
  }
  data.frame(file = rel, ok = !length(fail), rows = if (is.data.frame(d)) nrow(d) else NA,
             incomplete_groups = info_incomplete,
             first_error = if (length(fail)) fail[1] else NA_character_,
             n_errors = length(fail), stringsAsFactors = FALSE)
}

files <- list.files(mo_root, "\\.parquet$", recursive = TRUE)
t0 <- Sys.time()
val <- do.call(rbind, lapply(files, validate_file))
cat(sprintf("%d files checked in %.0fs: %d ok, %d failed; %d groups with missing quantile levels or categories (information)\n",
            nrow(val), as.numeric(difftime(Sys.time(), t0, units = "secs")),
            sum(val$ok), sum(!val$ok), sum(val$incomplete_groups, na.rm = TRUE)))
if (any(!val$ok)) {
  err <- sub(":.*", "", val$first_error[!val$ok])
  print(sort(table(err), decreasing = TRUE))
}
write.csv(val, file.path(log_dir, "validate_archive.csv"), row.names = FALSE)

# Optional: the official validator on a sample.
if (n_hubval > 0L) {
  cat(sprintf("\n--- hubValidations::validate_submission on %d files ---\n", n_hubval))
  set.seed(2026)
  by_model <- split(files, dirname(files))
  pick <- unique(c(vapply(by_model, function(x) x[sample(length(x), 1)], ""),
                   sample(files, min(n_hubval, length(files)))))
  pick <- pick[seq_len(min(n_hubval, length(pick)))]
  hv_res <- do.call(rbind, lapply(pick, function(f) {
    r <- tryCatch(validate_submission(hub_path = hub_path, file_path = f,
                                      skip_submit_window_check = TRUE,
                                      skip_check_config = TRUE),
                  error = function(e) e)
    if (inherits(r, "error")) return(data.frame(file = f, ok = FALSE, failed = conditionMessage(r)))
    checks <- flatten_checks(r)
    bad <- checks[vapply(checks, is_fail, logical(1))]
    msgs <- vapply(bad, function(x) tryCatch(conditionMessage(x), error = function(e) x$message %||% ""), character(1))
    msgs <- gsub("\033\\[[0-9;]*m", "", msgs)  # strip terminal colour codes
    data.frame(file = f, ok = !length(bad), failed = paste(unique(msgs), collapse = " || "))
  }))
  print(hv_res, row.names = FALSE)
  write.csv(hv_res, file.path(log_dir, "validate_submission_sample.csv"), row.names = FALSE)
}

# ---- 4. reconciliation ---------------------------------------------------------------
cat("\n--- 4. reconciliation ---\n")
snap <- snapshot_dir()
idx <- read.csv(file.path(snap, "forecast_index.csv"), stringsAsFactors = FALSE,
                colClasses = c(is_latest = "logical"))
lat <- idx[idx$is_latest, ]
conv <- read.csv(file.path(log_dir, "convert_forecasts.csv"), stringsAsFactors = FALSE)
status <- readRDS(here::here("inst", "cache", "element_status.rds"))
exp <- EXPECTED_COUNTS[[as.character(ZOLTAR_PROJECT_ID)]]
# Per file: elements counted by step 00 (length of the Zoltar predictions
# list) against what step 05 converted plus dropped, and rows written by 05
# against rows read back here.
conv$snapshot_elements <- lat$n_elements[match(conv$forecast_id, lat$forecast_id)]
conv$rows_read <- val$rows[match(conv$file, val$file)]
rec <- data.frame(
  check = c("parquet files = latest Zoltar forecasts",
            "latest forecasts = Zoltar project page",
            "elements in snapshot = Zoltar project page",
            "per file, converted + dropped = elements in the Zoltar JSON",
            "per file, rows read back = rows written"),
  ok = c(length(files) == nrow(lat),
         nrow(lat) == exp[["forecasts"]],
         sum(idx$n_elements) == exp[["elements"]] || sum(lat$n_elements) == exp[["elements"]],
         isTRUE(all(conv$converted + conv$dropped == conv$snapshot_elements)),
         isTRUE(all(conv$rows_read == conv$rows))),
  detail = c(sprintf("%d vs %d", length(files), nrow(lat)),
             sprintf("%d vs %d", nrow(lat), exp[["forecasts"]]),
             sprintf("%d (all versions), %d (latest) vs %d", sum(idx$n_elements), sum(lat$n_elements), exp[["elements"]]),
             sprintf("%d + %d vs %d", sum(conv$converted), sum(conv$dropped), sum(conv$snapshot_elements, na.rm = TRUE)),
             sprintf("%d vs %d", sum(conv$rows_read, na.rm = TRUE), sum(conv$rows))),
  stringsAsFactors = FALSE
)
print(rec, row.names = FALSE)
write.csv(rec, file.path(log_dir, "reconciliation.csv"), row.names = FALSE)

# Breakdown by model, target and Zoltar class, for the README and review.
status$model_id <- unname(MODEL_ID_MAP[status$model_abbr])
k <- group_key(status, c("model_id", "target", "class"))
first <- !duplicated(k)
by_mtc <- status[first, c("model_id", "target", "class")]
by_mtc$elements  <- as.integer(table(k)[k[first]])
by_mtc$converted <- as.integer(tapply(!is.na(status$output_type), k, sum)[k[first]])
by_mtc$dropped   <- as.integer(tapply(!is.na(status$reason), k, sum)[k[first]])
collapse_unique <- function(x) paste(sort(unique(x[!is.na(x)])), collapse = " ")
by_mtc$output_type <- vapply(split(status$output_type, k)[k[first]], collapse_unique, "")
by_mtc$drop_reason <- vapply(split(status$reason, k)[k[first]], collapse_unique, "")
by_mtc <- by_mtc[order(by_mtc$model_id, by_mtc$target, by_mtc$class), ]
write.csv(by_mtc, file.path(log_dir, "reconciliation_by_model_target_class.csv"), row.names = FALSE)

# ---- 5. spot-check list -----------------------------------------------------------------
set.seed(2026)
pick <- conv[sample(nrow(conv), min(10L, nrow(conv))), ]
spot <- do.call(rbind, lapply(seq_len(nrow(pick)), function(j) {
  d <- as.data.frame(arrow::read_parquet(file.path(mo_root, pick$file[j])))
  r <- d[sample(nrow(d), min(3L, nrow(d))), ]
  data.frame(zoltar_link = sprintf("%s/forecast/%d", ZOLTAR_HOST, pick$forecast_id[j]),
             file = pick$file[j], r[, setdiff(names(r), ROUND_ID_COL)],
             matches_zoltar = "", stringsAsFactors = FALSE)
}))
write.csv(spot, file.path(log_dir, "spot_check.csv"), row.names = FALSE)
cat("\nspot-check list: src/logs/spot_check.csv (fill in matches_zoltar by hand)\n")

ok_all <- all(rec$ok) && all(md_ok)
cat(if (ok_all) "\nAll reconciliation checks pass.\n" else "\nSome checks failed; see above.\n")
cat(sprintf("Archive validator: %d of %d files pass.\n", sum(val$ok), nrow(val)))
