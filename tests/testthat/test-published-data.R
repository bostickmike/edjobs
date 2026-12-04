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
