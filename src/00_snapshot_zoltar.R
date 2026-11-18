#!/usr/bin/env Rscript
# Step 0. Download the raw Zoltar data that the later steps convert.
#
# Saves Zoltar's own JSON, byte for byte, plus a forecast index and a manifest
# with md5 checksums. Nothing is converted here. Steps 01, 04 and 05 read this
# local copy, so Zoltar is contacted only once. Whether to keep the copy after
# the hub is built is a separate, open decision. Resumable: if the run stops,
# run it again and it fetches only what is missing.
#
# Usage, from the repo root:
#   Rscript src/00_snapshot_zoltar.R              # project 218 (Elections)
#   Rscript src/00_snapshot_zoltar.R 238          # another project, e.g. ECDC, if ever needed
#   Rscript src/00_snapshot_zoltar.R 218 --pause=0.5
#
# Needs Z_USERNAME and Z_PASSWORD in the environment. They are never written
# to disk or printed.
#
# Output, under ZOLTAR_SNAPSHOT_DIR (default: ../zoltar-snapshot):
#   project-<id>/
#     project.json, project_config.json (if Zoltar serves it), units.json,
#     targets.json, targets/<target id>.json, timezeros.json,
#     truth.json (truth metadata) and truth.csv (only if the project has truth),
#     models.json, models/<model id>.json, models/<model id>-forecasts.json,
#     forecasts/<model abbr>/<timezero>_<forecast id>.json   (one per forecast)
#     forecast_index.csv      one row per forecast, all versions
#     manifest.csv            every file with bytes and md5
#     snapshot_report.txt     counts against the Zoltar project page

suppressPackageStartupMessages({
  library(here)
  library(jsonlite)
  library(zoltr)
  library(httr)
})

source(here::here("src", "settings.R"))
source(here::here("R", "zoltar_api.R"))

args  <- commandArgs(trailingOnly = TRUE)
pause <- 0.1
pa <- grep("^--pause=", args, value = TRUE)
if (length(pa)) pause <- as.numeric(sub("^--pause=", "", pa[1]))
ids <- suppressWarnings(as.integer(args[!grepl("^--", args)]))
if (!length(ids)) ids <- ZOLTAR_PROJECT_ID
if (anyNA(ids)) stop("project ids must be integers, e.g. 218", call. = FALSE)

safe_name <- function(x) gsub("[^A-Za-z0-9_.+-]", "_", x)

parse_ts <- function(x) {
  x2 <- sub("Z$", "+0000", x)
  x2 <- sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", x2)
  as.POSIXct(x2, format = "%Y-%m-%dT%H:%M:%OS%z", tz = "UTC")
}

cat("snapshot root:", SNAPSHOT_ROOT, "\n")
conn <- zoltar_connect()
cat("authenticated to", ZOLTAR_HOST, "\n")

snapshot_project <- function(pid) {
  out  <- snapshot_dir(pid)
  purl <- sprintf("%s/api/project/%d/", ZOLTAR_HOST, pid)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  cat(sprintf("\n=== project %d -> %s\n", pid, out))

  # Project-level JSON.
  fetch_json_to(conn, purl, file.path(out, "project.json"))
  for (ep in c("units", "targets", "timezeros", "models")) {
    fetch_json_to(conn, paste0(purl, ep, "/"), file.path(out, paste0(ep, ".json")))
  }
  # truth.json is truth metadata. If the project has truth data, also save the
  # values (Zoltar runs a query job; zoltr guesses column types, so check the
  # CSV by eye). Projects 218 and 238 show no truth data on their pages.
  fetch_json_to(conn, paste0(purl, "truth/"), file.path(out, "truth.json"), allow_404 = TRUE)
  if (file.exists(file.path(out, "truth.json")) && !file.exists(file.path(out, "truth.csv"))) {
    tmeta <- read_json(file.path(out, "truth.json"))
    if (length(tmeta$source) && nzchar(tmeta$source)) {
      tr <- tryCatch(zoltr::do_zoltar_query(conn, purl, "truth", verbose = FALSE),
                     error = function(e) { message("  truth query failed: ", conditionMessage(e)); NULL })
      if (!is.null(tr)) write.csv(tr, file.path(out, "truth.csv"), row.names = FALSE)
    }
  }
  cfg <- tryCatch(
    fetch_json_to(conn, sprintf("%s/project/%d/download_config", ZOLTAR_HOST, pid),
                  file.path(out, "project_config.json"), allow_404 = TRUE),
    error = function(e) paste("not saved:", conditionMessage(e))
  )
  cat("  project config:", cfg, "\n")

  # Target details carry type, categories and range.
  targets <- read_json(file.path(out, "targets.json"))
  for (t in targets) {
    fetch_json_to(conn, t$url, file.path(out, "targets", paste0(t$id, ".json")))
  }
  cat(sprintf("  %d targets\n", length(targets)))

  # Models and their forecast lists (all versions).
  models <- read_json(file.path(out, "models.json"))
  rows <- list()
  for (m in models) {
    fetch_json_to(conn, m$url, file.path(out, "models", paste0(m$id, ".json")))
    ffile <- file.path(out, "models", paste0(m$id, "-forecasts.json"))
    fetch_json_to(conn, paste0(m$url, "forecasts/"), ffile)
    for (f in read_json(ffile)) {
      rows[[length(rows) + 1L]] <- data.frame(
        forecast_id   = f$id,
        model_id      = m$id,
        model_abbr    = m$abbreviation %||% NA_character_,
        timezero_date = f$time_zero$timezero_date %||% NA_character_,
        issued_at     = f$issued_at %||% NA_character_,
        created_at    = f$created_at %||% NA_character_,
        source        = f$source %||% NA_character_,
        notes         = f$notes %||% NA_character_,
        forecast_url  = f$url,
        data_url      = f$forecast_data %||% paste0(f$url, "data/"),
        stringsAsFactors = FALSE
      )
    }
  }
  cat(sprintf("  %d models, %d forecasts listed (all versions)\n", length(models), length(rows)))
  if (!length(rows)) stop("no forecasts listed for project ", pid, call. = FALSE)
  idx <- do.call(rbind, rows)

  # Latest version per model and timezero (by issued_at, then forecast id).
  iss <- parse_ts(idx$issued_at)
  if (anyNA(iss)) iss <- rank(idx$issued_at, ties.method = "first")
  o <- order(idx$model_id, idx$timezero_date, -as.numeric(iss), -idx$forecast_id)
  idx <- idx[o, ]
  idx$is_latest <- !duplicated(idx[, c("model_id", "timezero_date")])
  idx$data_file <- file.path("forecasts", safe_name(idx$model_abbr),
                             sprintf("%s_%s.json", idx$timezero_date, idx$forecast_id))

  # Forecast data, one JSON file per forecast.
  n <- nrow(idx)
  idx$fetch_status <- NA_character_
  t0 <- Sys.time()
  for (i in seq_len(n)) {
    idx$fetch_status[i] <- tryCatch(
      fetch_json_to(conn, idx$data_url[i], file.path(out, idx$data_file[i])),
      error = function(e) paste("error:", conditionMessage(e))
    )
    if (identical(idx$fetch_status[i], "fetched") && pause > 0) Sys.sleep(pause)
    if (i %% 50L == 0L || i == n) {
      el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
      cat(sprintf("  data %d/%d  (%.0fs elapsed, ~%.0fs left)\n", i, n, el, el / i * (n - i)))
    }
  }

  # Count prediction elements in each saved forecast.
  cnt <- vapply(file.path(out, idx$data_file), function(p) {
    if (!is_valid_json_file(p)) return(c(NA_integer_, NA_integer_))
    pr <- read_json(p)$predictions
    c(length(pr), sum(vapply(pr, function(e) is.null(e$prediction), logical(1))))
  }, integer(2), USE.NAMES = FALSE)
  idx$n_elements  <- cnt[1, ]
  idx$n_retracted <- cnt[2, ]
  write.csv(idx, file.path(out, "forecast_index.csv"), row.names = FALSE)

  # Manifest with checksums.
  files <- list.files(out, recursive = TRUE, all.files = FALSE)
  files <- setdiff(files, c("manifest.csv", "snapshot_report.txt"))
  files <- files[!grepl("\\.part$", files)]
  man <- data.frame(file = files,
                    bytes = file.size(file.path(out, files)),
                    md5 = unname(tools::md5sum(file.path(out, files))),
                    stringsAsFactors = FALSE)
  write.csv(man, file.path(out, "manifest.csv"), row.names = FALSE)

  # Report.
  exp <- EXPECTED_COUNTS[[as.character(pid)]]
  failed <- sum(!idx$fetch_status %in% c("fetched", "cached"))
  lat <- idx[idx$is_latest, ]
  res <- data.frame(
    project = pid,
    forecasts_all_versions = n,
    forecasts_latest = nrow(lat),
    expected_forecasts = if (is.null(exp)) NA else exp[["forecasts"]],
    elements_all_versions = sum(idx$n_elements, na.rm = TRUE),
    elements_latest = sum(lat$n_elements, na.rm = TRUE),
    expected_elements = if (is.null(exp)) NA else exp[["elements"]],
    retracted_elements = sum(idx$n_retracted, na.rm = TRUE),
    failed_downloads = failed,
    files = nrow(man),
    megabytes = round(sum(man$bytes) / 1e6, 1)
  )
  res$forecasts_match <- identical(as.integer(res$forecasts_all_versions), as.integer(res$expected_forecasts)) ||
    identical(as.integer(res$forecasts_latest), as.integer(res$expected_forecasts))
  res$elements_match <- identical(as.integer(res$elements_all_versions), as.integer(res$expected_elements)) ||
    identical(as.integer(res$elements_latest), as.integer(res$expected_elements))

  rep_lines <- c(
    sprintf("Zoltar snapshot of project %d", pid),
    sprintf("Host: %s", ZOLTAR_HOST),
    sprintf("Taken: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    sprintf("R: %s; zoltr %s; jsonlite %s; httr %s", R.version.string,
            utils::packageVersion("zoltr"), utils::packageVersion("jsonlite"),
            utils::packageVersion("httr")),
    "",
    paste(sprintf("%-24s %s", paste0(names(res), ":"), unlist(lapply(res, as.character))), collapse = "\n"),
    "",
    "Models (forecasts, latest versions):",
    paste(capture.output(print(table(lat$model_abbr))), collapse = "\n")
  )
  if (failed) {
    bad <- idx[!idx$fetch_status %in% c("fetched", "cached"), c("forecast_id", "model_abbr", "timezero_date", "fetch_status")]
    rep_lines <- c(rep_lines, "", "Failed downloads (rerun the script to retry):",
                   capture.output(print(bad, row.names = FALSE)))
  }
  writeLines(rep_lines, file.path(out, "snapshot_report.txt"))
  cat(paste(rep_lines, collapse = "\n"), "\n")
  res
}

snap_summary <- do.call(rbind, lapply(ids, snapshot_project))
cat("\n=== summary ===\n")
print(snap_summary[, c("project", "forecasts_all_versions", "forecasts_latest", "expected_forecasts",
                  "elements_all_versions", "expected_elements", "failed_downloads",
                  "forecasts_match", "elements_match")], row.names = FALSE)

if (any(snap_summary$failed_downloads > 0)) {
  stop("Some downloads failed. Run the script again to retry them.", call. = FALSE)
}
if (!all(snap_summary$forecasts_match & snap_summary$elements_match)) {
  cat("\nCounts differ from the Zoltar project page. Check snapshot_report.txt",
      "before deleting anything in Zoltar.\n")
}
