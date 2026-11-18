#!/usr/bin/env Rscript
# Step 4. Model metadata schema and one YAML per model, from the Zoltar model
# records in the snapshot (models/<id>.json).
#
# Zoltar field        -> hubverse metadata
#   team_name         -> team_name
#   name              -> model_name
#   (MODEL_ID_MAP)    -> team_abbr, model_abbr
#   description       -> description
#   contributors      -> model_contributors (free text in Zoltar)
#   license           -> zoltar.license (as listed in Zoltar); `license` is
#                        HUB_LICENSE for every model (team decision)
#   home_url          -> website_url
#   citation, methods -> citation, methods (only when not empty)
#   notes, id, abbreviation, url -> zoltar (provenance block)
#
# Licensing (decided 2026-11-17): all models are published under HUB_LICENSE
# (CC BY 4.0). Zoltar listed FiveThirtyEight and The Economist as
# "cc-by-4.0" and JHK and The Progress Campaign as "other"; that original
# value is kept in zoltar.license.

suppressPackageStartupMessages({
  library(jsonlite)
  library(yaml)
  library(here)
  library(hubAdmin)
  library(hubValidations)
})

source(here::here("src", "settings.R"))
source(here::here("R", "zoltar_hubverse_map.R"))

hub_path <- here::here()
snap     <- snapshot_dir()
md_dir   <- file.path(hub_path, "model-metadata")
dir.create(md_dir, showWarnings = FALSE)
dir.create(file.path(hub_path, "hub-config"), showWarnings = FALSE)

# ---- schema ---------------------------------------------------------------------
str_prop <- function(desc, ...) list(description = desc, type = "string", ...)
schema <- list(
  `$schema`   = "https://json-schema.org/draft/2020-12/schema",
  title       = paste("Schema for", HUB_NAME, "model metadata"),
  description = paste("Model metadata for forecasts migrated from Zoltar project",
                      ZOLTAR_PROJECT_ID, "(https://zoltardata.com/project/218)."),
  type = "object",
  properties = list(
    team_name  = str_prop("Name of the team that made the forecasts"),
    team_abbr  = str_prop("Abbreviated team name", pattern = "^[a-zA-Z0-9_+]+$", maxLength = 24L),
    model_name = str_prop("Name of the model"),
    model_abbr = str_prop("Abbreviated model name", pattern = "^[a-zA-Z0-9_+]+$", maxLength = 16L),
    description = str_prop("Description of the model, from Zoltar"),
    model_contributors = str_prop("Contributors as listed in Zoltar"),
    website_url = str_prop("Public website for the forecasts", format = "uri"),
    license    = str_prop("License under which this hub publishes the forecast data"),
    citation   = str_prop("Citation for the model"),
    methods    = str_prop("Short description of methods"),
    zoltar = list(
      description = "Provenance in Zoltar",
      type = "object",
      properties = list(
        project_id   = list(type = "integer"),
        model_id     = list(type = "integer"),
        abbreviation = list(type = "string"),
        url          = list(type = "string", format = "uri"),
        license      = list(type = "string", description = "License listed for the model in Zoltar"),
        notes        = list(type = "string")
      ),
      additionalProperties = FALSE
    )
  ),
  additionalProperties = FALSE,
  required = list("team_name", "team_abbr", "model_name", "model_abbr",
                  "description", "license", "zoltar")
)
schema_path <- file.path(hub_path, "hub-config", "model-metadata-schema.json")
write_json(schema, schema_path, pretty = TRUE, auto_unbox = TRUE)
cat("wrote", schema_path, "\n")
print(validate_model_metadata_schema(hub_path = hub_path))

# ---- one YAML per model ------------------------------------------------------------
nz <- function(x) if (is.null(x) || is.na(x) || !nzchar(trimws(x))) NULL else trimws(x)
normalize_url <- function(s) {
  s <- nz(s)
  if (is.null(s)) return(NULL)
  if (grepl("^[a-zA-Z][a-zA-Z0-9+.-]*://", s)) s else paste0("https://", s)
}

mfiles <- list.files(file.path(snap, "models"), "^[0-9]+\\.json$", full.names = TRUE)
if (!length(mfiles)) stop("No model records in ", snap, ". Run step 00 first.", call. = FALSE)

log <- list()
for (f in mfiles) {
  m <- read_json(f)
  abbr <- m$abbreviation
  if (!abbr %in% names(MODEL_ID_MAP)) stop("No MODEL_ID_MAP entry for Zoltar model ", abbr, call. = FALSE)
  model_id <- MODEL_ID_MAP[[abbr]]
  parts <- strsplit(model_id, "-", fixed = TRUE)[[1]]
  md <- list(
    team_name  = nz(m$team_name),
    team_abbr  = parts[1],
    model_name = nz(m$name),
    model_abbr = paste(parts[-1], collapse = "-"),
    description = nz(m$description),
    model_contributors = nz(m$contributors),
    website_url = normalize_url(m$home_url),
    license    = HUB_LICENSE,
    citation   = nz(m$citation),
    methods    = nz(m$methods),
    zoltar = Filter(Negate(is.null), list(
      project_id   = as.integer(ZOLTAR_PROJECT_ID),
      model_id     = as.integer(m$id),
      abbreviation = abbr,
      url          = sprintf("%s/model/%d", ZOLTAR_HOST, as.integer(m$id)),
      license      = nz(m$license),
      notes        = nz(m$notes)
    ))
  )
  md <- Filter(Negate(is.null), md)
  path <- file.path(md_dir, paste0(model_id, ".yml"))
  write_yaml(md, path)

  res <- tryCatch(validate_model_metadata(hub_path = hub_path, file_path = basename(path)),
                  error = function(e) e)
  ok <- if (inherits(res, "error")) FALSE else
    !any(vapply(res, function(x) inherits(x, c("check_failure", "check_error", "check_exec_error")), logical(1)))
  msg <- if (inherits(res, "error")) conditionMessage(res) else if (ok) "ok" else
    paste(vapply(res[vapply(res, function(x) inherits(x, c("check_failure", "check_error", "check_exec_error")), logical(1))],
                 function(x) x$message %||% "", ""), collapse = "; ")
  cat(sprintf("  %-28s %s\n", basename(path), msg))
  log[[length(log) + 1L]] <- data.frame(file = basename(path), zoltar_model = abbr,
                                        license = md$license %||% NA_character_,
                                        zoltar_license = md$zoltar$license %||% NA_character_,
                                        ok = ok, message = msg, stringsAsFactors = FALSE)
}
log <- do.call(rbind, log)
dir.create(here::here("src", "logs"), showWarnings = FALSE)
write.csv(log, here::here("src", "logs", "model_metadata.csv"), row.names = FALSE)
cat(sprintf("\n%d of %d metadata files valid\n", sum(log$ok), nrow(log)))
