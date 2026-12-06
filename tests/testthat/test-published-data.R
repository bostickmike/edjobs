# "Last seen on its board" (Mike 2026-12-04): the K-12 Jobs table's date from the daily presence check, read from the
# state's presence branch when the table is drawn, else the run date.

sightings <- data.frame(
  Board = "Albany County School District 1", Platform = "SchoolSpring", District = "Albany County School District 1",
  Link_Key = c("schoolspring:1", "schoolspring:1", "schoolspring:2"), List_Key = NA_character_,
  First_Day = as.Date(c("2026-11-14", "2026-11-25", "2026-11-14")),
  Last_Day = as.Date(c("2026-11-20", "2026-12-04", "2026-12-01")),
  Days_Seen = 1L, Title = "x", URL = "x", stringsAsFactors = FALSE)

test_that("posting_last_seen() takes the later of the run date and the daily check's last sighting", {
  got <- posting_last_seen(c("schoolspring:1", "schoolspring:2", "opi:feed-key", NA),
                           c("2026-12-03", "2026-12-03", "2026-12-03", "2026-12-03"), sightings)
  # Key 1: its latest stretch (12-04). Key 2 was last seen 12-01, before the 12-03 run, so the run date stands;
  # a feed row and a posting with no key keep the run date.
  expect_equal(got, as.Date(c("2026-12-04", "2026-12-03", "2026-12-03", "2026-12-03")))
  expect_s3_class(got, "Date")
})

test_that("posting_last_seen() falls back to the run date without sightings", {
  expect_equal(posting_last_seen("schoolspring:1", "2026-12-03", NULL), as.Date("2026-12-03"))
  expect_equal(posting_last_seen("schoolspring:1", "2026-12-03", sightings[0, ]), as.Date("2026-12-03"))
})

test_that("read_published_csv() returns NULL on a failed read, keeps it, and keeps a good read", {
  rm(list = ls(edjobs:::published_cache), envir = edjobs:::published_cache)
  calls <- 0
  local_mocked_bindings(req_perform = function(req, path = NULL, ...) {
    calls <<- calls + 1
    if (grepl("missing", req$url)) stop("HTTP 404")
    writeLines(c("a,b", "1,2"), path)
    invisible(NULL)
  }, .package = "httr2")
  expect_null(read_published_csv("owner/repo", "missing.csv"))
  expect_null(read_published_csv("owner/repo", "missing.csv"))
  expect_equal(calls, 1)  # the failure is kept for retry_minutes
  good <- read_published_csv("owner/repo", "good.csv", branch = "presence")
  expect_equal(good, data.frame(a = 1L, b = 2L))
  expect_equal(read_published_csv("owner/repo", "good.csv", branch = "presence"), good)
  expect_equal(calls, 2)  # the good read is kept too
  expect_true(exists("https://raw.githubusercontent.com/owner/repo/presence/good.csv", envir = edjobs:::published_cache))
})

test_that("read_published_presence_sightings() parses the presence check's file", {
  rm(list = ls(edjobs:::published_cache), envir = edjobs:::published_cache)
  local_mocked_bindings(req_perform = function(req, path = NULL, ...) {
    utils::write.csv(sightings, path, row.names = FALSE, na = "")
    invisible(NULL)
  }, .package = "httr2")
  got <- read_published_presence_sightings("owner/repo")
  expect_s3_class(got$Last_Day, "Date")
  expect_equal(got$Link_Key, sightings$Link_Key)
})

# ---- published_app_dir(): the app's whole data set from the `data` branch (0.174.0) ----

test_that("published_app_dir() reads the bundled copy, without the network, under testthat or when told to", {
  local_mocked_bindings(req_perform = function(...) stop("no network expected"), .package = "httr2")
  dir <- withr::local_tempdir()
  got <- published_app_dir("owner/repo", bundled = dir)
  expect_equal(attr(got, "source"), "bundled")
  expect_null(attr(got, "reason"))
  expect_null(published_data_note(got))
})

withr::local_envvar(EDJOBS_APP_DATA = "published")  # the rest of this file tests the download

# A bundled app folder and a published copy of it (with its manifest), both in temporary folders.
make_set <- function(run_date = "2026-12-03", extra = NULL) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  utils::write.csv(data.frame(District = "A", Archive_Date = c("2026-11-26", run_date), n = 1:2),
                   file.path(dir, "k12_district_weekly_totals.csv"), row.names = FALSE)
  utils::write.csv(data.frame(x = 1:3), file.path(dir, "allnow.csv"), row.names = FALSE)
  for (f in extra) writeLines("a", file.path(dir, f))
  dir
}
# Serves `published`'s files as the data branch, optionally garbling one.
serve <- function(published, garble = NULL, fail = NULL) {
  copy <- function(url, path) {
    f <- basename(url)
    if (identical(f, fail)) stop("HTTP 500")
    file.copy(file.path(published, f), path, overwrite = TRUE)
    if (identical(f, garble)) cat("x", file = path, append = TRUE)
  }
  local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) { copy(req$url, path); invisible(NULL) },
    req_perform_parallel = function(reqs, paths = NULL, ...) {
      for (i in seq_along(reqs)) copy(reqs[[i]]$url, paths[[i]])
      invisible(NULL)
    }, .package = "httr2", .env = parent.frame())
}

test_that("write_published_manifest() lists every data file with its size, MD5 and the run date", {
  pub <- make_set(extra = "hedata.xlsx")
  writeLines("x", file.path(pub, "notes.txt"))
  m <- write_published_manifest(pub)
  expect_equal(m$File, c("allnow.csv", "hedata.xlsx", "k12_district_weekly_totals.csv"))
  expect_equal(unique(m$Data_Date), "2026-12-03")
  expect_equal(m$Bytes[2], file.size(file.path(pub, "hedata.xlsx")))
  # Rewriting it doesn't list the manifest itself.
  expect_false("published_manifest.csv" %in% write_published_manifest(pub)$File)
})

test_that("published_app_dir() returns the downloaded set when it is complete and current", {
  bundled <- make_set("2026-11-26"); pub <- make_set("2026-12-03"); write_published_manifest(pub)
  serve(pub)
  got <- published_app_dir("owner/repo", bundled = bundled)
  expect_equal(attr(got, "source"), "published")
  expect_equal(attr(got, "data_date"), as.Date("2026-12-03"))
  expect_equal(utils::read.csv(file.path(got, "allnow.csv")), data.frame(x = 1:3))
  expect_null(published_data_note(got))
})

test_that("published_app_dir() falls back to the bundled copy, whole, and says why", {
  bundled <- make_set("2026-12-03"); pub <- make_set("2026-12-03"); write_published_manifest(pub)
  serve(pub, garble = "allnow.csv")
  got <- published_app_dir("owner/repo", bundled = bundled)
  expect_equal(as.character(got), bundled)
  expect_match(attr(got, "reason"), "don't match the manifest: allnow.csv")
  expect_match(as.character(published_data_note(got)), "Showing data from December 03, 2026; the latest update couldn't be loaded")

  serve(pub, fail = "k12_district_weekly_totals.csv")
  expect_equal(attr(published_app_dir("owner/repo", bundled = bundled), "source"), "bundled")
  serve(pub, fail = "published_manifest.csv")
  expect_equal(attr(published_app_dir("owner/repo", bundled = bundled), "source"), "bundled")

  # A bundled data file the published set lacks (an app change shipped before the run that publishes its file).
  writeLines("a", file.path(bundled, "new_table.csv"))
  serve(pub)
  expect_match(attr(published_app_dir("owner/repo", bundled = bundled), "reason"), "lacks new_table.csv")
})

test_that("published_app_dir() keeps a bundled copy newer than the published set, with no footnote", {
  bundled <- make_set("2026-12-10"); pub <- make_set("2026-12-03"); write_published_manifest(pub)
  serve(pub)
  got <- published_app_dir("owner/repo", bundled = bundled)
  expect_equal(attr(got, "source"), "bundled")
  expect_match(attr(got, "reason"), "older than the bundled copy")
  expect_null(published_data_note(got))
})

test_that("published_app_dir() refuses a manifest naming a file outside its folder", {
  bundled <- make_set(); pub <- make_set(); m <- write_published_manifest(pub)
  m$File[1] <- "../app.R"
  utils::write.csv(m, file.path(pub, "published_manifest.csv"), row.names = FALSE)
  serve(pub)
  expect_match(attr(published_app_dir("owner/repo", bundled = bundled), "reason"), "outside its folder")
})
