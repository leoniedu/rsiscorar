#!/usr/bin/env Rscript
# =============================================================================
# SISCORAR Daily GRIB Update
#
# Generates rolling X-day forecast GRIBs and uploads to GitHub releases.
# Run via cron:
#   0 6 * * * Rscript /path/to/daily_update.R
# =============================================================================

library(rsiscorar)
# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

FORECAST_DAYS <- 90
LOOKBACK_DAYS <- 7
AREAS <- c("baiatos")
RESOLUTION <- 0.005
GEOJSON_RESOLUTION <- 0.005
RESOLUTION_STR <- sprintf("%03d", RESOLUTION * 1000)
GEOJSON_RESOLUTION_STR <- sprintf("%03d", GEOJSON_RESOLUTION * 1000)
OUTPUT_DIR <- "output/gribs"
GITHUB_REPO <- "leoniedu/siscorar_gribs"
UPLOAD_TO_GITHUB <- nzchar(GITHUB_REPO)
CLEANUP_OLD <- TRUE
release_tag <- RESOLUTION_STR
geojson_release_tag <- paste0("geojson", GEOJSON_RESOLUTION_STR)


# Ensure releases exist (gh CLI)
.ensure_release <- function(tag, repo) {
  existing <- system2("gh", c("release", "view", tag, "--repo", repo),
                      stdout = FALSE, stderr = FALSE)
  if (existing != 0L) {
    cli::cli_inform("Creating release {.val {tag}}")
    system2("gh", c("release", "create", tag, "--repo", repo,
                    "--title", tag, "--notes", "Data release"))
  }
}
.ensure_release(release_tag, GITHUB_REPO)
.ensure_release(geojson_release_tag, GITHUB_REPO)

.list_release_assets <- function(tag) {
  out <- system2("gh", c("release", "view", tag, "--repo", GITHUB_REPO,
                         "--json", "assets", "--jq", ".assets[].name"),
                 stdout = TRUE, stderr = FALSE)
  if (length(out) > 0L) out else character(0)
}

# Oldest date before the lookback window missing from either release (max 1)
.find_backfill_date <- function(area, before) {
  asset_dates <- function(assets, res, ext) {
    pat <- sprintf("^%s_(\\d{8})_%s\\.%s$", area, res, ext)
    as.Date(sub(pat, "\\1", grep(pat, assets, value = TRUE)), "%Y%m%d")
  }
  grib <- asset_dates(.list_release_assets(release_tag), RESOLUTION_STR, "grib2")
  geojson <- asset_dates(.list_release_assets(geojson_release_tag),
                         GEOJSON_RESOLUTION_STR, "geojson")
  online <- c(grib, geojson)
  if (length(online) == 0L || min(online) >= before) return(NULL)
  candidates <- seq(min(online), before - 1, by = "day")
  missing <- candidates[!(candidates %in% grib & candidates %in% geojson)]
  if (length(missing) > 0L) missing[1] else NULL
}


# -----------------------------------------------------------------------------
# Setup
# -----------------------------------------------------------------------------

cli::cli_h1("SISCORAR Daily Update - {Sys.time()}")


if (!dir.exists(OUTPUT_DIR)) {
  dir.create(OUTPUT_DIR, recursive = TRUE)
}

from <- Sys.Date() - LOOKBACK_DAYS

dates <- seq(from, Sys.Date() + FORECAST_DAYS - 1, by = "day")
cli::cli_inform(
  "Generating forecasts: {min(dates)} to {max(dates)} ({length(dates)} days)"
)
cli::cli_inform("Areas: {paste(AREAS, collapse = ', ')}")

# -----------------------------------------------------------------------------
# Generate GRIBs and GeoJSONs
# -----------------------------------------------------------------------------

generated_grib_files <- character(0)
generated_geojson_files <- character(0)

for (area in AREAS) {
  cli::cli_h2("Processing: {toupper(area)}")

  area_dates <- dates
  if (UPLOAD_TO_GITHUB) {
    backfill <- .find_backfill_date(area, before = min(dates))
    if (!is.null(backfill)) {
      cli::cli_inform("Backfilling missing day: {backfill}")
      area_dates <- c(backfill, dates)
    }
  }

  for (d in area_dates) {
    d <- as.Date(d, origin = "1970-01-01")
    output_file <- file.path(
      OUTPUT_DIR,
      sprintf("%s_%s_%s.grib2", area, format(d, "%Y%m%d"), RESOLUTION_STR)
    )
    geojson_file <- file.path(
      OUTPUT_DIR,
      sprintf(
        "%s_%s_%s.geojson",
        area,
        format(d, "%Y%m%d"),
        GEOJSON_RESOLUTION_STR
      )
    )

    need_grib <- !file.exists(output_file)
    need_geojson <- !file.exists(geojson_file)

    if (!need_grib && !need_geojson) {
      cli::cli_inform("  {format(d, '%Y-%m-%d')}: both files present, skipping")
      next
    }

    cli::cli_inform(
      "  {format(d, '%Y-%m-%d')}: generating (grib={need_grib}, geojson={need_geojson})..."
    )

    tryCatch(
      {
        dt <- predict_currents(d, area)

        if (nrow(dt) > 0) {
          if (need_grib) {
            write_grib(dt, output_file, hours = 0:23, resolution = RESOLUTION,
                       area = area)
            generated_grib_files <- c(generated_grib_files, output_file)
            cli::cli_inform(
              "  {basename(output_file)}: done ({round(file.info(output_file)$size / 1024, 1)} KB)"
            )
          }

          if (need_geojson) {
            write_uv_geojson(
              dt,
              geojson_file,
              resolution = GEOJSON_RESOLUTION,
              area = area
            )
            generated_geojson_files <- c(generated_geojson_files, geojson_file)
            cli::cli_inform(
              "  {basename(geojson_file)}: done ({round(file.info(geojson_file)$size / 1024, 1)} KB)"
            )
          }
        } else {
          cli::cli_warn("  {format(d, '%Y-%m-%d')}: no data returned")
        }
      },
      error = function(e) {
        cli::cli_warn("  {format(d, '%Y-%m-%d')}: failed - {e$message}")
      }
    )
  }
}

# -----------------------------------------------------------------------------
# Upload to GitHub Releases (optional)
# -----------------------------------------------------------------------------

upload_to_release <- function(files, tag, label) {
  if (length(files) == 0L) return(invisible(0L))

  cli::cli_inform("  Release [{tag}]: {length(files)} {label} file(s)")
  n_uploaded <- 0L
  for (f in files) {
    cli::cli_inform("    Uploading: {basename(f)}")
    rc <- system2("gh", c("release", "upload", tag, f,
                          "--repo", GITHUB_REPO, "--clobber"),
                  stdout = FALSE, stderr = FALSE)
    if (rc == 0L) {
      n_uploaded <- n_uploaded + 1L
    } else {
      cli::cli_warn("    Failed: {basename(f)}")
    }
  }
  n_uploaded
}

if (UPLOAD_TO_GITHUB) {
  # Retry local files that never made it online (e.g. failed uploads)
  local_files <- list.files(OUTPUT_DIR, pattern = "\\.(grib2|geojson)$",
                            full.names = TRUE)
  online <- c(.list_release_assets(release_tag),
              .list_release_assets(geojson_release_tag))
  pending <- local_files[!basename(local_files) %in% online]
  generated_grib_files <- union(generated_grib_files,
                                grep("\\.grib2$", pending, value = TRUE))
  generated_geojson_files <- union(generated_geojson_files,
                                   grep("\\.geojson$", pending, value = TRUE))
}

n_total <- length(generated_grib_files) + length(generated_geojson_files)

if (UPLOAD_TO_GITHUB && n_total > 0L) {
  cli::cli_h2("Uploading to GitHub")
  n_up <- upload_to_release(generated_grib_files, release_tag, "GRIB") +
          upload_to_release(generated_geojson_files, geojson_release_tag, "GeoJSON")
  cli::cli_alert_success("Upload complete: {n_up}/{n_total} files")
}

# -----------------------------------------------------------------------------
# Verify uploads and cleanup old files
# -----------------------------------------------------------------------------

if (CLEANUP_OLD && UPLOAD_TO_GITHUB) {
  cli::cli_h2("Verifying uploads & cleanup")

  github_grib_files <- .list_release_assets(release_tag)
  cli::cli_inform("Verified {length(github_grib_files)} GRIB file(s) on GitHub [{release_tag}]")

  github_geojson_files <- .list_release_assets(geojson_release_tag)
  cli::cli_inform("Verified {length(github_geojson_files)} GeoJSON file(s) on GitHub [{geojson_release_tag}]")

  all_local <- list.files(OUTPUT_DIR, pattern = "\\.(grib2|geojson)$", full.names = TRUE)

  for (f in all_local) {
    date_str <- gsub(".*_(\\d{8})_.*$", "\\1", basename(f))
    if (nchar(date_str) == 8L) {
      file_date <- as.Date(date_str, format = "%Y%m%d")
      if (file_date < Sys.Date()) {
        is_on_github <- if (grepl("\\.geojson$", f)) {
          basename(f) %in% github_geojson_files
        } else {
          basename(f) %in% github_grib_files
        }
        if (is_on_github) {
          cli::cli_inform("  Removing: {basename(f)}")
          unlink(f)
        } else {
          cli::cli_warn("  Skipping removal (not on GitHub): {basename(f)}")
        }
      }
    }
  }
}

# -----------------------------------------------------------------------------
# Summary
# -----------------------------------------------------------------------------

cli::cli_h2("Summary")
cli::cli_bullets(c(
  "*" = "GRIBs:   {length(generated_grib_files)} file(s) -> release [{release_tag}]",
  "*" = "GeoJSON: {length(generated_geojson_files)} file(s) -> release [{geojson_release_tag}]",
  "*" = "Output: {normalizePath(OUTPUT_DIR, mustWork = FALSE)}",
  "*" = "GitHub upload: {if (UPLOAD_TO_GITHUB) 'enabled' else 'disabled'}"
))
