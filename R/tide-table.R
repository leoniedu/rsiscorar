.tide_months <- c(
  "Janeiro", "Fevereiro", "Mar\u00e7o", "Abril", "Maio", "Junho", "Julho",
  "Agosto", "Setembro", "Outubro", "Novembro", "Dezembro"
)

# Ordered as POSIXlt$wday (0 = Sunday)
.tide_weekdays <- c("DOM", "SEG", "TER", "QUA", "QUI", "SEX", "S\u00c1B")

#' Read a CHM tide table PDF
#'
#' Parses a yearly tide table ("Tábua de Maré") published by the
#' Brazilian Navy's Centro de Hidrografia da Marinha (CHM) into high and low
#' water events. Local times are converted to UTC with the table's *Fuso*.
#'
#' The parser validates the table and aborts (class
#' `rsiscorar_tide_table_error`) on: missing header fields, an implausible
#' Fuso, unexpected tokens, a missing or duplicated day, a weekday that does
#' not match its date, times not increasing in reading order, gaps longer
#' than 18 hours,
#' heights outside -2 to 10 m, more than 10 events in a day, or more than 5%
#' of events that are neither a high nor a low water.
#'
#' A gap much longer than usual means the table itself skips an event (the
#' 2026 Salvador table drops a low water at a page break). It warns, with
#' class `rsiscorar_tide_table_gap`, and with `impute = TRUE` the missing
#' event is filled from a harmonic curve (29 constituents) fitted to the
#' year's listed highs and lows. Held-out days of the Salvador table come
#' back within about 10 minutes and 4 cm. Nothing is filled when the curve
#' misses the listed heights by more than 5 cm (standard deviation).
#'
#' Requires the `pdftools` package.
#'
#' @param path Character: path to the PDF.
#' @param impute Logical: fill events the table skips. Default: `TRUE`.
#' @return A data.table with one row per event and columns `station`, `slug`,
#'   `lat`, `lon`, `year`, `utc_offset_h`, `mean_level_m`, `chart`, `time`
#'   (POSIXct, UTC), `height_m` (above chart datum), `high` (`TRUE` for
#'   high water, `FALSE` for low water, `NA` for the occasional listed event
#'   that is neither) and `imputed` (`TRUE` for an event not in the table).
#'   A PDF holding several stations or years yields all of them.
#'
#' @examples
#' \dontrun{
#' tides <- read_tide_table("data-raw/tabuas/porto-de-salvador-2026.pdf")
#' tides[high == TRUE]
#' }
#' @export
read_tide_table <- function(path, impute = TRUE) {
  rlang::check_installed("pdftools")
  if (!file.exists(path)) {
    cli::cli_abort("File not found: {.path {path}}")
  }
  .parse_tide_pages(pdftools::pdf_data(path), impute = impute)
}

#' Write tide table events as JSON
#'
#' Writes one `tabua_<slug>_<year>.json` file per station-year in `dt`:
#' `{station, slug, lat, lon, year, utc_offset_h, mean_level_m, chart,
#' source_md5, events: [{t, h, high}]}`, with `t` an ISO 8601 UTC time. An
#' imputed event also carries `"imputed": true`.
#'
#' Requires the `jsonlite` package.
#'
#' @param dt data.table from [read_tide_table()].
#' @param dir Character: output directory (created if needed).
#' @param source_md5 Character: MD5 of the source PDF, recorded in the file.
#'   Default: `NULL` (written as `null`).
#' @return Invisibly, the paths of the files written.
#' @export
write_tide_table_json <- function(dt, dir, source_md5 = NULL) {
  rlang::check_installed("jsonlite")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)

  groups <- unique(dt[, .(slug, year)])
  paths <- character(nrow(groups))
  for (i in seq_len(nrow(groups))) {
    g <- dt[slug == groups$slug[i] & year == groups$year[i]][order(time)]
    out <- list(
      station = g$station[1],
      slug = g$slug[1],
      lat = round(g$lat[1], 5),
      lon = round(g$lon[1], 5),
      year = g$year[1],
      utc_offset_h = g$utc_offset_h[1],
      mean_level_m = g$mean_level_m[1],
      chart = g$chart[1],
      source_md5 = source_md5,
      events = .tide_json_events(g)
    )
    paths[i] <- file.path(dir, sprintf("tabua_%s_%d.json", g$slug[1], g$year[1]))
    jsonlite::write_json(out, paths[i], auto_unbox = TRUE, digits = NA,
                         na = "null", null = "null")
  }
  invisible(paths)
}

.tide_json_events <- function(g) {
  t <- format(g$time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  imputed <- if ("imputed" %in% names(g)) g$imputed else logical(nrow(g))
  lapply(seq_len(nrow(g)), function(j) {
    e <- list(t = t[j], h = g$height_m[j], high = g$high[j])
    if (isTRUE(imputed[j])) e$imputed <- TRUE
    e
  })
}

.tide_abort <- function(msg, .envir = parent.frame()) {
  cli::cli_abort(msg, class = "rsiscorar_tide_table_error", .envir = .envir)
}

.tide_slug <- function(x) {
  x <- chartr(
    "\u00e1\u00e0\u00e2\u00e3\u00e4\u00e9\u00e8\u00ea\u00eb\u00ed\u00ec\u00ee\u00ef\u00f3\u00f2\u00f4\u00f5\u00f6\u00fa\u00f9\u00fb\u00fc\u00e7\u00c1\u00c0\u00c2\u00c3\u00c4\u00c9\u00c8\u00ca\u00cb\u00cd\u00cc\u00ce\u00cf\u00d3\u00d2\u00d4\u00d5\u00d6\u00da\u00d9\u00db\u00dc\u00c7",
    "aaaaaeeeeiiiiooooouuuucAAAAAEEEEIIIIOOOOOUUUUC",
    x
  )
  x <- gsub("[^a-z0-9]+", "-", tolower(x))
  gsub("^-+|-+$", "", x)
}

.tide_title_case <- function(x) {
  words <- strsplit(tolower(x), " ", fixed = TRUE)[[1]]
  small <- c("de", "da", "do", "das", "dos", "e")
  words <- ifelse(
    words %in% small & seq_along(words) > 1L,
    words,
    paste0(toupper(substr(words, 1, 1)), substr(words, 2, nchar(words)))
  )
  paste(words, collapse = " ")
}

.tide_number <- function(x) as.numeric(sub(",", ".", x, fixed = TRUE))

# Group positions into rows: consecutive sorted values within `tol` share a row
.tide_rows <- function(y, tol = 3) {
  o <- order(y)
  g <- integer(length(y))
  g[o] <- cumsum(c(TRUE, diff(y[o]) > tol))
  g
}

.tide_header <- function(words, page) {
  lines <- words[order(y, x)][, .(text = paste(text, collapse = " ")),
                              by = .(row = .tide_rows(y))]$text
  header <- paste(lines, collapse = "\n")

  title <- grep("-\\s*\\d{4}\\s*$", lines, value = TRUE)
  if (length(title) != 1L) {
    .tide_abort("Page {page}: no station title ending in a year.")
  }
  year <- as.integer(sub(".*-\\s*(\\d{4})\\s*$", "\\1", title))
  station <- sub("\\s*-\\s*\\d{4}\\s*$", "", title)
  station <- gsub("\\s*\\([^)]*\\)", "", station)
  station <- trimws(sub("\\s+-\\s+.*$", "", station))
  if (!nzchar(station)) .tide_abort("Page {page}: empty station name.")

  coord <- function(label, hemis) {
    re <- paste0(label, "\\s+(\\d+)\u00b0\\s*(\\d+)'?(?:[.,](\\d+))?'?\\s*([", hemis, "])")
    m <- regmatches(header, regexec(re, header, perl = TRUE))[[1]]
    if (length(m) == 0L) .tide_abort("Page {page}: missing {label}.")
    minutes <- .tide_number(paste0(m[3], ".", if (nzchar(m[4])) m[4] else "0"))
    value <- as.numeric(m[2]) + minutes / 60
    if (m[5] %in% c("S", "W")) -value else value
  }
  lat <- coord("Latitude", "NS")
  lon <- coord("Longitude", "EW")

  m <- regmatches(header, regexec(
    "Fuso\\s+(UTC\\s*)?([+-]?\\d+(?:[.,]\\d+)?)\\s*h", header, perl = TRUE
  ))[[1]]
  if (length(m) == 0L) .tide_abort("Page {page}: missing Fuso header.")
  # "UTC -03.0" is an offset from UTC; a bare "+03.0" is the nautical zone
  # description (UTC = local + 3), i.e. the same offset with the sign flipped.
  utc_offset_h <- .tide_number(m[3])
  if (!nzchar(m[2])) utc_offset_h <- -utc_offset_h
  if (utc_offset_h < -5 || utc_offset_h > -2) {
    .tide_abort("Page {page}: implausible Fuso for Brazil ({utc_offset_h} h).")
  }

  m <- regmatches(header, regexec(
    "N\u00edvel M\u00e9dio\\s+(-?\\d+[.,]\\d+)\\s*m", header
  ))[[1]]
  mean_level_m <- if (length(m)) .tide_number(m[2]) else NA_real_
  m <- regmatches(header, regexec("Carta\\s+(\\d+)", header))[[1]]
  chart <- if (length(m)) m[2] else NA_character_

  months <- words[text %in% .tide_months][order(x)]
  list(
    station = .tide_title_case(station), year = year, lat = lat, lon = lon,
    utc_offset_h = utc_offset_h, mean_level_m = mean_level_m, chart = chart,
    months = match(months$text, .tide_months)
  )
}

.tide_page_events <- function(words, page) {
  hora <- words[text == "HORA"]
  if (nrow(hora) == 0L) .tide_abort("Page {page}: no HORA column headers.")
  data_top <- max(hora$y) + 2
  info <- .tide_header(words[y < min(hora$y) - 2], page)

  anchors <- sort(hora$x)
  if (length(anchors) != 2L * length(info$months)) {
    .tide_abort(
      "Page {page}: {length(anchors)} HORA columns for {length(info$months)} month{?s}."
    )
  }

  is_time <- function(t) grepl("^\\d{4}$", t)
  is_height <- function(t) grepl("^-?\\d+[.,]\\d+$", t)
  is_day <- function(t) grepl("^\\d{1,2}$", t)

  body <- words[y > data_top]
  last_row <- max(body[is_time(text)]$y) + 3
  body <- body[y <= last_row]
  bad <- body[!(is_time(text) | is_height(text) | is_day(text) |
                  text %in% .tide_weekdays)]
  if (nrow(bad)) {
    .tide_abort("Page {page}: unexpected token{?s} {.val {bad$text}}.")
  }

  # Day labels sit ~16 pt left of their column's HORA header
  body[, col := findInterval(x, anchors - 20)]
  if (any(body$col == 0L)) .tide_abort("Page {page}: token left of the first column.")

  events <- list()
  days <- list()
  for (k in seq_along(anchors)) {
    month <- info$months[ceiling(k / 2)]
    cw <- body[col == k]
    tm <- cw[is_time(text)][order(y)]
    ht <- cw[is_height(text)]
    dl <- cw[is_day(text)][order(y)]
    wd <- cw[text %in% .tide_weekdays]
    if (nrow(tm) == 0L && nrow(ht) == 0L && nrow(dl) == 0L && nrow(wd) == 0L) next

    # Each time pairs with the one height on its line
    pair <- vapply(tm$y, function(yy) {
      j <- which(abs(ht$y - yy) <= 2)
      if (length(j) == 1L) j else NA_integer_
    }, integer(1))
    if (anyNA(pair) || anyDuplicated(pair) || length(pair) != nrow(ht)) {
      .tide_abort("Page {page}, column {k}: times and heights do not pair up.")
    }

    # The day label is on the line of the day's first event; the weekday
    # label sits just below it
    date <- as.Date(sprintf("%d-%02d-%02d", info$year, month, as.integer(dl$text)),
                    optional = TRUE)
    if (anyNA(date)) {
      .tide_abort("Page {page}, column {k}: invalid day {.val {dl$text[is.na(date)]}} in month {month}.")
    }
    day_of_event <- findInterval(tm$y + 2, dl$y)
    if (any(day_of_event == 0L)) {
      .tide_abort("Page {page}, column {k}: event before the first day label.")
    }
    empty <- setdiff(seq_along(date), day_of_event)
    if (length(empty)) {
      .tide_abort("Page {page}: no events on {.val {format(date[empty])}}.")
    }
    day_of_wd <- findInterval(wd$y, dl$y)
    if (any(day_of_wd == 0L) || anyDuplicated(day_of_wd)) {
      .tide_abort("Page {page}, column {k}: weekday labels do not match day labels.")
    }
    expected <- .tide_weekdays[as.POSIXlt(date[day_of_wd])$wday + 1L]
    wrong <- wd$text != expected
    if (any(wrong)) {
      .tide_abort(
        "Page {page}: weekday {wd$text[wrong][1]} does not match {date[day_of_wd][wrong][1]} ({expected[wrong][1]})."
      )
    }

    hhmm <- as.integer(tm$text)
    hh <- hhmm %/% 100L
    mm <- hhmm %% 100L
    if (any(hh > 23L | mm > 59L)) {
      .tide_abort("Page {page}, column {k}: invalid time{?s} {.val {tm$text[hh > 23L | mm > 59L]}}.")
    }

    days[[k]] <- date
    events[[k]] <- data.table::data.table(
      date = date[day_of_event], hh = hh, mm = mm,
      height_m = .tide_number(ht$text[pair])
    )
  }

  list(
    info = info,
    days = do.call(c, days),
    events = data.table::rbindlist(events)
  )
}

.tide_station_year <- function(parts, impute = TRUE) {
  info <- parts[[1]]$info
  label <- paste(info$station, info$year)
  days <- do.call(c, lapply(parts, `[[`, "days"))
  ev <- data.table::rbindlist(lapply(parts, `[[`, "events"))

  all_days <- seq(as.Date(sprintf("%d-01-01", info$year)),
                  as.Date(sprintf("%d-12-31", info$year)), by = "day")
  missing <- all_days[!all_days %in% days]
  if (length(missing)) .tide_abort("{label}: missing day{?s} {.val {format(missing)}}.")
  dup <- days[duplicated(days)]
  if (length(dup)) .tide_abort("{label}: duplicated day{?s} {.val {format(dup)}}.")

  per_day <- ev[, .N, by = date][N > 10L]
  if (nrow(per_day)) .tide_abort("{label}: more than 10 events on {.val {format(per_day$date)}}.")

  # Events arrive in reading order (page, column, line), which must already
  # be chronological
  ev[, local := as.POSIXct(date, tz = "UTC") + hh * 3600 + mm * 60]
  gaps <- diff(as.numeric(ev$local)) / 3600
  if (any(gaps <= 0)) {
    at <- format(ev$local[which(gaps <= 0)[1]], "%Y-%m-%d %H:%M")
    .tide_abort("{label}: times out of order after {.val {at}}.")
  }
  if (any(gaps > 18)) {
    at <- format(ev$local[which(gaps > 18)], "%Y-%m-%d %H:%M")
    .tide_abort("{label}: gap over 18 h after {.val {at}}.")
  }
  ev[, time := local - info$utc_offset_h * 3600]
  out_of_range <- ev[height_m < -2 | height_m > 10]
  if (nrow(out_of_range)) {
    .tide_abort("{label}: implausible height{?s} {.val {out_of_range$height_m}}.")
  }

  # A gap much longer than the typical one means the table skips an event
  # (the 2026 Salvador table drops a low water at a page break), so
  # neighbours across it are not compared.
  typical <- sort(gaps)[ceiling(length(gaps) / 2)]
  skipped <- gaps > 1.6 * typical
  h <- ev$height_m
  prev <- c(NA, h[-length(h)])
  prev[c(TRUE, skipped)] <- NA
  nxt <- c(h[-1], NA)
  nxt[c(skipped, TRUE)] <- NA
  is_high <- (is.na(prev) | h > prev) & (is.na(nxt) | h > nxt)
  is_low <- (is.na(prev) | h < prev) & (is.na(nxt) | h < nxt)
  # Some tables (Rio de Janeiro) list a few events that are neither, e.g. a
  # stand on the rising tide; many of them means the table was misread
  high <- ifelse(is_high == is_low, NA, is_high)
  n_neither <- sum(is.na(high))
  if (n_neither > 0.05 * length(h)) {
    .tide_abort("{label}: {n_neither} events are neither a high nor a low water.")
  }

  events <- data.table::data.table(time = ev$time, height_m = h, high = high,
                                   imputed = FALSE)
  if (any(skipped)) {
    at <- format(ev$local[skipped], "%Y-%m-%d %H:%M")
    note <- "not imputed"
    if (impute) {
      fill <- .tide_impute_gaps(ev$time, h, which(skipped), info$year)
      if (nrow(fill$events)) {
        events <- rbind(events, fill$events[, imputed := TRUE])
        data.table::setorder(events, time)
        note <- paste0("imputed ", paste0(
          ifelse(fill$events$high, "high", "low"), " water ",
          format(fill$events$time + info$utc_offset_h * 3600, "%Y-%m-%d %H:%M", tz = "UTC"),
          " (", fill$events$height_m, " m)", collapse = ", "
        ), " from a harmonic fit")
      } else {
        note <- sprintf("not imputed, the harmonic fit is off by %.2f m", fill$fit_sd)
      }
    }
    cli::cli_warn(
      "{label}: the table seems to skip an event after {.val {at}} (local time); {note}.",
      class = "rsiscorar_tide_table_gap"
    )
  }

  data.table::data.table(
    station = info$station,
    slug = .tide_slug(info$station),
    lat = info$lat,
    lon = info$lon,
    year = info$year,
    utc_offset_h = info$utc_offset_h,
    mean_level_m = info$mean_level_m,
    chart = info$chart,
    events
  )
}

# Speeds (degrees per hour) of the constituents fitted to fill skipped events
.tide_speeds <- c(
  SA = 0.0410686, SSA = 0.0821373, MM = 0.5443747, MSF = 1.0158958,
  MF = 1.0980331, Q1 = 13.3986609, O1 = 13.9430356, P1 = 14.9589314,
  K1 = 15.0410686, J1 = 15.5854433, OO1 = 16.1391017, `2N2` = 27.8953548,
  MU2 = 27.9682084, N2 = 28.4397295, NU2 = 28.5125831, M2 = 28.9841042,
  L2 = 29.5284789, T2 = 29.9589333, S2 = 30, K2 = 30.0821373,
  M3 = 43.4761563, MK3 = 44.0251729, MN4 = 57.4238337, M4 = 57.9682084,
  MS4 = 58.9841042, S4 = 60, M6 = 86.9523127, `2MS6` = 87.9682084,
  M8 = 115.9364166
)

.tide_design <- function(t, slope = FALSE) {
  w <- .tide_speeds * pi / 180
  cols <- lapply(w, function(o) {
    if (slope) cbind(-o * sin(o * t), o * cos(o * t)) else cbind(cos(o * t), sin(o * t))
  })
  cbind(if (slope) 0 else 1, do.call(cbind, cols))
}

# Fits a harmonic curve to the listed events (their heights, and zero slope
# at each, since they are highs and lows) and returns the curve's highs and
# lows inside each skipped gap. `gaps` indexes the event before each gap.
.tide_impute_gaps <- function(time, h, gaps, year, max_sd = 0.05) {
  none <- data.table::data.table(time = time[0], height_m = numeric(), high = logical())
  t0 <- as.POSIXct(sprintf("%d-01-01", year), tz = "UTC")
  th <- as.numeric(difftime(time, t0, units = "hours"))
  if (length(th) < 4L * ncol(.tide_design(0))) {
    return(list(events = none, fit_sd = NA_real_))
  }
  # Slope rows are in m/h; doubling weighs them like the height rows
  a <- rbind(.tide_design(th), 2 * .tide_design(th, slope = TRUE))
  beta <- qr.coef(qr(a), c(h, numeric(length(th))))
  beta[is.na(beta)] <- 0
  fit_sd <- stats::sd(h - drop(.tide_design(th) %*% beta))
  if (fit_sd > max_sd) return(list(events = none, fit_sd = fit_sd))

  filled <- lapply(gaps, function(i) {
    # Minute grid, an hour clear of the listed events at either end
    tt <- seq(th[i] + 1, th[i + 1] - 1, by = 1 / 60)
    curve <- drop(.tide_design(tt) %*% beta)
    k <- which(diff(sign(diff(curve))) != 0) + 1L
    data.table::data.table(
      time = t0 + round(tt[k] * 60) * 60,
      height_m = round(curve[k], 2),
      high = diff(curve)[k] < 0
    )
  })
  list(events = data.table::rbindlist(c(list(none), filled)), fit_sd = fit_sd)
}

.parse_tide_pages <- function(pages, impute = TRUE) {
  parts <- lapply(seq_along(pages), function(p) {
    words <- data.table::as.data.table(pages[[p]])[, .(x, y, text = as.character(text))]
    .tide_page_events(words, p)
  })
  keys <- vapply(parts, function(pt) paste(pt$info$station, pt$info$year), "")
  data.table::rbindlist(lapply(split(parts, factor(keys, unique(keys))),
                               .tide_station_year, impute = impute))
}
