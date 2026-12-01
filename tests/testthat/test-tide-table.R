# Fixtures are pdftools::pdf_data() word positions of the CHM tide table PDFs
# (page, x, y, text), so the parser runs without pdftools or the PDFs.

read_fixture_pages <- function(year, slug = "porto-de-salvador") {
  path <- test_path("fixtures", sprintf("tabua_%s_%s_words.csv", slug, year))
  words <- data.table::fread(path, encoding = "UTF-8", colClasses = list(character = "text"))
  lapply(split(words, by = "page", keep.by = FALSE), as.data.frame)
}

utc <- function(x) as.POSIXct(x, tz = "UTC")

# The 2026 table skips the low water around midnight 31 Aug / 1 Sep
parse_quietly <- function(pages) {
  withCallingHandlers(
    .parse_tide_pages(pages),
    rsiscorar_tide_table_gap = function(w) invokeRestart("muffleWarning")
  )
}

test_that("parses the 2026 Salvador table header", {
  dt <- parse_quietly(read_fixture_pages(2026))
  expect_s3_class(dt, "data.table")
  expect_equal(unique(dt$station), "Porto de Salvador")
  expect_equal(unique(dt$slug), "porto-de-salvador")
  expect_equal(unique(dt$year), 2026L)
  expect_equal(unique(dt$lat), -(12 + 58.4 / 60))
  expect_equal(unique(dt$lon), -(38 + 31 / 60))
  expect_equal(unique(dt$utc_offset_h), -3)
  expect_equal(unique(dt$mean_level_m), 1.34)
  expect_equal(unique(dt$chart), "1102")
})

test_that("2026 events read by eye from the PDF, converted to UTC", {
  dt <- parse_quietly(read_fixture_pages(2026))

  first <- dt[1]
  expect_equal(first$time, utc("2026-01-01 05:01"))
  expect_equal(first$height_m, 2.22)
  expect_true(first$high)

  last <- dt[.N]
  expect_equal(last$time, utc("2027-01-01 01:29"))
  expect_equal(last$height_m, 1.91)
  expect_true(last$high)

  # 1 July 2026 (QUA): 0436 2.27, 1051 0.36, 1708 2.20, 2301 0.56 local
  jul1 <- dt[time >= utc("2026-07-01 03:00") & time < utc("2026-07-02 03:00")]
  expect_equal(format(jul1$time, "%H%M", tz = "UTC"), c("0736", "1351", "2008", "0201"))
  expect_equal(jul1$height_m, c(2.27, 0.36, 2.20, 0.56))
  expect_equal(jul1$high, c(TRUE, FALSE, TRUE, FALSE))

  # 6 January 2026 has only three tides: 0606 2.29, 1157 0.45, 1817 2.39
  jan6 <- dt[time >= utc("2026-01-06 03:00") & time < utc("2026-01-07 03:00")]
  expect_equal(jan6$height_m, c(2.29, 0.45, 2.39))
  expect_equal(jan6$high, c(TRUE, FALSE, TRUE))

  # Negative heights are kept
  expect_true(any(dt$height_m < 0))
})

test_that("2027 table with decimal commas and nautical Fuso '+03.0'", {
  dt <- .parse_tide_pages(read_fixture_pages(2027))
  expect_equal(unique(dt$year), 2027L)
  expect_equal(unique(dt$station), "Porto de Salvador")
  expect_equal(unique(dt$utc_offset_h), -3)
  expect_equal(unique(dt$mean_level_m), 1.34)
  expect_equal(unique(dt$chart), "1112")

  expect_equal(dt[1]$time, utc("2027-01-01 07:42"))
  expect_equal(dt[1]$height_m, 0.85)
  expect_false(dt[1]$high)

  # 31 December 2027 (SEX) has three tides: 0559 2,14 / 1146 0,55 / 1802 2,23
  expect_equal(dt[.N]$time, utc("2027-12-31 21:02"))
  expect_equal(dt[.N]$height_m, 2.23)
})

test_that("events are increasing and alternate high/low", {
  for (yr in c(2026, 2027)) {
    dt <- parse_quietly(read_fixture_pages(yr))
    expect_true(all(diff(as.numeric(dt$time)) > 0))
    expect_gt(nrow(dt), 1300)
    expect_false(anyNA(dt$high))
    expect_true(all(dt$high[-1] != dt$high[-nrow(dt)]))
  }
  expect_false(any(parse_quietly(read_fixture_pages(2027))$imputed))
})

test_that("Rio de Janeiro: many events a day, small fonts, non-extremum entries", {
  dt <- parse_quietly(read_fixture_pages(2027, "porto-do-rio-de-janeiro"))
  expect_equal(unique(dt$station), "Porto do Rio de Janeiro")
  expect_equal(unique(dt$slug), "porto-do-rio-de-janeiro")
  expect_equal(unique(dt$lat), -(22 + 53.8 / 60))
  expect_equal(unique(dt$mean_level_m), 0.73)

  # 29 Jan 2027, read from the rendered page (small font, seven events);
  # 1502 0,60 lies between a low (0,52) and a high (1,01)
  jan29 <- dt[time >= utc("2027-01-29 03:00") & time < utc("2027-01-30 03:00")]
  expect_equal(format(jan29$time - 3 * 3600, "%H%M", tz = "UTC"),
               c("0102", "0301", "0657", "1102", "1502", "1919", "2312"))
  expect_equal(jan29$height_m, c(0.65, 0.61, 0.96, 0.52, 0.60, 1.01, 0.67))
  expect_equal(jan29$high, c(TRUE, FALSE, TRUE, FALSE, NA, TRUE, FALSE))

  expect_lt(mean(is.na(dt$high)), 0.05)
})

test_that("an event skipped by the table is imputed from a harmonic fit", {
  expect_warning(
    dt <- .parse_tide_pages(read_fixture_pages(2026)),
    "2026-08-31 18:01.*imputed",
    class = "rsiscorar_tide_table_gap"
  )
  # The 2026 table skips the low water between 31 Aug 18:01 2.30 and
  # 1 Sep 06:16 2.34 (local); the fitted curve puts it at 23:58, 0.32 m
  expect_equal(nrow(dt), 1411L)
  imp <- dt[imputed == TRUE]
  expect_equal(nrow(imp), 1L)
  expect_equal(imp$time, utc("2026-09-01 02:58"))
  expect_equal(imp$height_m, 0.32)
  expect_false(imp$high)
  expect_equal(sum(dt$imputed), 1L)
})

test_that("imputation can be turned off", {
  dt <- parse_quietly(read_fixture_pages(2026))
  pages <- read_fixture_pages(2026)
  expect_warning(
    off <- .parse_tide_pages(pages, impute = FALSE),
    "not imputed",
    class = "rsiscorar_tide_table_gap"
  )
  expect_equal(nrow(off), 1410L)
  expect_false(any(off$imputed))
  same <- which(off$high[-1] == off$high[-nrow(off)])
  expect_equal(off$time[same], utc("2026-08-31 21:01"))
  expect_equal(off$high[same + 0:1], c(TRUE, TRUE))
})

test_that("a poor harmonic fit leaves the gap empty", {
  dt <- parse_quietly(read_fixture_pages(2026))
  ev <- dt[imputed == FALSE]
  gap <- which(diff(as.numeric(ev$time)) / 3600 > 10)
  res <- .tide_impute_gaps(ev$time, ev$height_m, gap, year = 2026L, max_sd = 0.001)
  expect_equal(nrow(res$events), 0L)
  expect_gt(res$fit_sd, 0.001)

  res <- .tide_impute_gaps(ev$time, ev$height_m, gap, year = 2026L)
  expect_equal(nrow(res$events), 1L)
  expect_lt(res$fit_sd, 0.05)
})

test_that("many events that are neither high nor low abort", {
  pages <- read_fixture_pages(2027)
  p <- pages[[1]]
  # January-April heights shuffled
  i <- which(grepl("^-?[0-9]+,[0-9]+$", p$text) & p$y > 105)
  set.seed(1)
  p$text[i] <- p$text[sample(i)]
  pages[[1]] <- p
  expect_error(parse_quietly(pages), "neither", class = "rsiscorar_tide_table_error")
})

test_that("times out of reading order abort", {
  pages <- read_fixture_pages(2027)
  p <- pages[[1]]
  # 1 Jan 2027: 0442 and 1104 swapped
  i <- which(p$text %in% c("0442", "1104") & p$x < 90)
  i <- i[order(p$y[i])][1:2]
  p$text[i] <- p$text[rev(i)]
  pages[[1]] <- p
  expect_error(parse_quietly(pages), "order", class = "rsiscorar_tide_table_error")
})

test_that("a missing height aborts", {
  pages <- read_fixture_pages(2026)
  p <- pages[[2]]
  drop <- which(grepl("^-?[0-9]+[.,][0-9]+$", p$text) & p$y > 300)[1]
  pages[[2]] <- p[-drop, ]
  expect_error(.parse_tide_pages(pages), class = "rsiscorar_tide_table_error")
})

test_that("a missing day block aborts", {
  pages <- read_fixture_pages(2026)
  p <- pages[[1]]
  pages[[1]] <- p[!(p$x < 130 & p$y > 300 & p$y < 360), ]
  expect_error(.parse_tide_pages(pages), class = "rsiscorar_tide_table_error")
})

test_that("a weekday that does not match the date aborts", {
  pages <- read_fixture_pages(2026)
  p <- pages[[1]]
  i <- which(p$text == "QUI")[1]
  p$text[i] <- "SEX"
  pages[[1]] <- p
  expect_error(.parse_tide_pages(pages), "weekday", class = "rsiscorar_tide_table_error")
})

test_that("missing Fuso header aborts", {
  pages <- read_fixture_pages(2026)
  pages <- lapply(pages, function(p) p[p$text != "Fuso", ])
  expect_error(.parse_tide_pages(pages), "Fuso", class = "rsiscorar_tide_table_error")
})

test_that("an implausible Fuso aborts", {
  pages <- read_fixture_pages(2027)
  pages <- lapply(pages, function(p) {
    p$text[p$text == "+03.0"] <- "-03.0"
    p
  })
  expect_error(.parse_tide_pages(pages), "Fuso", class = "rsiscorar_tide_table_error")
})

test_that(".tide_slug makes ASCII hyphenated slugs", {
  expect_equal(.tide_slug("Porto de Salvador"), "porto-de-salvador")
  expect_equal(.tide_slug("Terminal de São Francisco do Sul"), "terminal-de-sao-francisco-do-sul")
  expect_equal(.tide_slug("Ilha Guaíba (TIG)"), "ilha-guaiba-tig")
})

test_that("write_tide_table_json writes one file per station-year", {
  skip_if_not_installed("jsonlite")
  dt <- parse_quietly(read_fixture_pages(2026))
  dir <- withr::local_tempdir()
  out <- write_tide_table_json(dt, dir, source_md5 = "abc123")
  expect_equal(basename(out), "tabua_porto-de-salvador_2026.json")

  js <- jsonlite::read_json(out, simplifyVector = TRUE)
  expect_equal(js$station, "Porto de Salvador")
  expect_equal(js$slug, "porto-de-salvador")
  expect_equal(js$year, 2026L)
  expect_equal(js$utc_offset_h, -3)
  expect_equal(js$source_md5, "abc123")
  expect_equal(nrow(js$events), nrow(dt))
  expect_equal(js$events$t[1], "2026-01-01T05:01:00Z")
  expect_equal(js$events$h[1], 2.22)
  expect_true(js$events$high[1])

  # "imputed": true only on the imputed event; the key is absent elsewhere
  raw <- readLines(out, warn = FALSE)
  expect_equal(lengths(regmatches(raw, gregexpr('"imputed"', raw))), 1L)
  expect_true(grepl('{"t":"2026-09-01T02:58:00Z","h":0.32,"high":false,"imputed":true}', raw, fixed = TRUE))

  # NA high is written as null
  rio <- parse_quietly(read_fixture_pages(2027, "porto-do-rio-de-janeiro"))
  js_rio <- jsonlite::read_json(write_tide_table_json(rio, dir), simplifyVector = TRUE)
  expect_equal(sum(is.na(js_rio$events$high)), sum(is.na(rio$high)))

  # deterministic output
  out2 <- write_tide_table_json(dt, withr::local_tempdir(), source_md5 = "abc123")
  expect_equal(unname(tools::md5sum(out)), unname(tools::md5sum(out2)))
})
