#!/usr/bin/env Rscript
# =============================================================================
# CHM tide tables -> GitHub releases
#
# Parses new or changed tide table PDFs saved (from a browser) into
# data-raw/tabuas/ and publishes to leoniedu/siscorar_gribs:
#   - release "tabuas":       tabua_<slug>_<year>.json and tabuas_index.json
#   - release "tabuas-fonte": the source PDF, renamed tabua_<slug>_<year>.pdf
# Local files missing from the releases are uploaded again on every run.
# Run from the package root (launchd sets WorkingDirectory).
#
# Flags:
#   --no-upload  parse and write local files only
#   --reparse    download PDFs from "tabuas-fonte" that are not in the folder,
#                then reprocess every PDF (use after a parser fix)
# =============================================================================

library(rsiscorar)

WATCH_DIR <- "data-raw/tabuas"
OUTPUT_DIR <- "output/tabuas"
JSON_DIR <- file.path(OUTPUT_DIR, "json")
PDF_DIR <- file.path(OUTPUT_DIR, "pdf")
STATE_FILE <- file.path(OUTPUT_DIR, "state.csv")
LOCK_DIR <- file.path(OUTPUT_DIR, "lock")
GITHUB_REPO <- "leoniedu/siscorar_gribs"
JSON_TAG <- "tabuas"
PDF_TAG <- "tabuas-fonte"

args <- commandArgs(trailingOnly = TRUE)
UPLOAD <- !"--no-upload" %in% args
REPARSE <- "--reparse" %in% args

read_state <- function() {
  if (!file.exists(STATE_FILE)) {
    return(data.table::data.table(
      file = character(), md5 = character(), station_years = character(),
      status = character(), message = character(), processed_at = character()
    ))
  }
  data.table::fread(STATE_FILE, colClasses = "character", encoding = "UTF-8")
}

# Takes the lock, or returns FALSE if another run holds it (stale after 1 h)
take_lock <- function() {
  if (dir.create(LOCK_DIR, showWarnings = FALSE)) return(TRUE)
  age <- difftime(Sys.time(), file.mtime(LOCK_DIR), units = "hours")
  if (isTRUE(age < 1)) return(FALSE)
  cli::cli_warn("Taking over a stale lock from {format(file.mtime(LOCK_DIR))}.")
  Sys.setFileTime(LOCK_DIR, Sys.time())
  TRUE
}

process_pdf <- function(path, md5) {
  dt <- tryCatch(
    withCallingHandlers(
      read_tide_table(path),
      rsiscorar_tide_table_gap = function(w) {
        cli::cli_inform(c("!" = conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) e
  )
  row <- data.table::data.table(
    file = basename(path), md5 = md5, station_years = "", status = "ok",
    message = "", processed_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  )
  if (inherits(dt, "error")) {
    msg <- gsub("\\s+", " ", conditionMessage(dt))
    cli::cli_inform(c("x" = "{basename(path)}: not published. {msg}"))
    row[, `:=`(status = "failed", message = msg)]
    return(list(row = row, files = character()))
  }

  json <- write_tide_table_json(dt, JSON_DIR, source_md5 = md5)
  keys <- unique(paste0(dt$slug, "_", dt$year))
  dir.create(PDF_DIR, showWarnings = FALSE, recursive = TRUE)
  pdfs <- file.path(PDF_DIR, paste0("tabua_", keys, ".pdf"))
  file.copy(path, pdfs, overwrite = TRUE)
  row[, station_years := paste(keys, collapse = ";")]
  cli::cli_inform(c("v" = "{basename(path)}: {.val {keys}} ({nrow(dt)} events)"))
  list(row = row, files = c(json, pdfs))
}

write_index <- function() {
  files <- sort(list.files(JSON_DIR, pattern = "^tabua_.*\\.json$", full.names = TRUE))
  meta <- data.table::rbindlist(lapply(files, function(f) {
    js <- jsonlite::read_json(f)
    data.table::data.table(station = js$station, slug = js$slug,
                           lat = js$lat, lon = js$lon, year = js$year)
  }))
  stations <- lapply(split(meta, by = "slug", sorted = TRUE), function(s) {
    list(station = s$station[1], slug = s$slug[1], lat = s$lat[1],
         lon = s$lon[1], years = I(sort(unique(s$year))))
  })
  path <- file.path(JSON_DIR, "tabuas_index.json")
  jsonlite::write_json(unname(stations), path, auto_unbox = TRUE, digits = NA)
  path
}

# Uploads changed files plus local files missing from the release
publish <- function(dir, tag, changed) {
  local <- list.files(dir, full.names = TRUE)
  changed <- intersect(changed, local)
  online <- rsiscorar:::gh_release_assets(tag, GITHUB_REPO)
  todo <- union(changed, local[!basename(local) %in% online])
  if (length(todo) == 0L) return(invisible(0L))
  ok <- rsiscorar:::gh_upload(todo, tag, GITHUB_REPO)
  cli::cli_inform("Release {.val {tag}}: uploaded {sum(ok)}/{length(ok)} file{?s}")
  if (any(!ok)) cli::cli_warn("Upload failed, retried next run: {.file {basename(todo[!ok])}}")
  invisible(sum(ok))
}

# Station-years whose source PDF is already in the watch folder
local_station_years <- function(state) {
  present <- state[status == "ok" & file.exists(file.path(WATCH_DIR, file))]
  unlist(strsplit(present$station_years, ";", fixed = TRUE))
}

download_sources <- function(state) {
  online <- grep("^tabua_.*\\.pdf$", rsiscorar:::gh_release_assets(PDF_TAG, GITHUB_REPO),
                 value = TRUE)
  keys <- sub("^tabua_(.*)\\.pdf$", "\\1", online)
  missing <- online[!keys %in% local_station_years(state) &
                      !file.exists(file.path(WATCH_DIR, online))]
  if (length(missing) == 0L) return(invisible(0L))
  ok <- rsiscorar:::gh_download(missing, PDF_TAG, GITHUB_REPO, WATCH_DIR)
  cli::cli_inform("Downloaded {sum(ok)}/{length(ok)} source PDF{?s} from {.val {PDF_TAG}}")
  if (any(!ok)) cli::cli_warn("Download failed: {.file {missing[!ok]}}")
  invisible(sum(ok))
}

main <- function() {
  cli::cli_inform("Tide tables update: {format(Sys.time(), '%Y-%m-%d %H:%M:%S')}")
  dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
  dir.create(WATCH_DIR, showWarnings = FALSE, recursive = TRUE)
  if (!take_lock()) {
    cli::cli_inform("Another run holds {.path {LOCK_DIR}}; exiting.")
    return(invisible())
  }
  on.exit(unlink(LOCK_DIR, recursive = TRUE), add = TRUE)

  state <- read_state()
  if (REPARSE) download_sources(state)

  pdfs <- list.files(WATCH_DIR, pattern = "\\.pdf$", ignore.case = TRUE, full.names = TRUE)
  # Oldest first, so a newer PDF for the same station-year wins
  pdfs <- pdfs[order(file.mtime(pdfs))]
  md5 <- unname(tools::md5sum(pdfs))
  todo <- if (REPARSE) rep(TRUE, length(pdfs)) else !md5 %in% state[status == "ok"]$md5

  changed <- character()
  for (i in which(todo)) {
    res <- process_pdf(pdfs[i], md5[i])
    state <- rbind(state[file != res$row$file], res$row)
    changed <- c(changed, res$files)
  }
  if (any(todo)) {
    data.table::fwrite(state[order(file)], STATE_FILE)
  }
  if (length(changed)) changed <- c(changed, write_index())

  if (!UPLOAD) {
    if (!any(todo)) cli::cli_inform("Nothing changed.")
    return(invisible())
  }
  uploaded <- tryCatch({
    rsiscorar:::gh_ensure_release(JSON_TAG, GITHUB_REPO,
      notes = "High and low waters from the CHM tide tables, one JSON per station-year (times in UTC).")
    rsiscorar:::gh_ensure_release(PDF_TAG, GITHUB_REPO,
      notes = "Source PDFs of the CHM tide tables in the tabuas release.")
    publish(JSON_DIR, JSON_TAG, changed) + publish(PDF_DIR, PDF_TAG, changed)
  }, error = function(e) {
    cli::cli_warn(c("GitHub upload skipped, retried next run.", "x" = conditionMessage(e)))
    NA
  })
  if (!any(todo) && identical(uploaded, 0L)) cli::cli_inform("Nothing changed.")
  invisible()
}

main()
