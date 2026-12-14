#!/usr/bin/env Rscript
# Step 3. Build hub-config/admin.json.
#
# hubAdmin has no builder for admin.json, so it is written as a list and
# checked with hubAdmin::validate_config(). Cloud storage stays disabled until
# the bucket exists (hubverse-infrastructure PR, see src/README.md). Then set
# CLOUD_ENABLED to TRUE and rerun.

suppressPackageStartupMessages({
  library(jsonlite)
  library(hubAdmin)
  library(here)
})

source(here::here("src", "settings.R"))
options(hubAdmin.schema_version = SCHEMA_VERSION)

CLOUD_ENABLED <- TRUE  # bucket created by hubverse-infrastructure PR #137

admin <- list(
  schema_version = sprintf(
    "https://raw.githubusercontent.com/hubverse-org/schemas/main/%s/admin-schema.json",
    SCHEMA_VERSION),
  name       = HUB_NAME,
  maintainer = MAINTAINER,
  contact    = CONTACT,
  repository = list(host = "github", owner = HUB_OWNER, name = HUB_REPO),
  file_format = list("parquet"),
  timezone   = TIMEZONE,
  cloud = list(
    enabled = CLOUD_ENABLED,
    host = list(name = "aws", storage_service = "s3", storage_location = HUB_REPO)
  )
)

dir.create(here::here("hub-config"), showWarnings = FALSE)
dest <- here::here("hub-config", "admin.json")
write_json(admin, dest, pretty = TRUE, auto_unbox = TRUE)
cat(sprintf("wrote %s\n", dest))

cat("\n--- validate_config ---\n")
v <- validate_config(hub_path = here::here(), config = "admin")
print(v)
if (!isTRUE(v)) stop("admin.json is not valid; see view_config_val_errors(v).", call. = FALSE)
