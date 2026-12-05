write_archive <- function(dir, date, rows) {
  utils::write.csv(rows, file.path(dir, paste0("combined_", date, ".csv")), row.names = FALSE)
}

test_that("board_unchanged_since: a board unchanged 8+ weeks and still unchanged; any posting count", {
  runs <- seq(as.Date("2026-08-25"), by = 7, length.out = 12)
  rows <- do.call(rbind, lapply(seq_along(runs), function(i) rbind(
    data.frame(Run_Date = runs[i], District = "Scobey", Posting_Source = "page", title = "Math Teacher"),
    # Changed in week 6: unchanged only 7 weeks by the last run.
    data.frame(Run_Date = runs[i], District = "Malta", Posting_Source = "page",
               title = if (i < 6) "Cheer Coach" else "Music Teacher"),
    # Unchanged for 9 weeks, then changed in the last run: not still unchanged.
    data.frame(Run_Date = runs[i], District = "Chinook", Posting_Source = "page",
               title = if (i < 12) "ELA Teacher" else "Custodian"))))
  un <- board_unchanged_since(rows)
  expect_equal(un$District, "Scobey")
  expect_equal(un$Since, "2026-08-25")
  expect_true(un$At_Least)  # the first run read
  expect_equal(nrow(board_unchanged_since(rows, min_weeks = 13)), 0)
  # Malta's stretch from week 6 is 7 weeks: in with min_weeks = 7, not at least (it changed into it).
  m <- board_unchanged_since(rows, min_weeks = 7)
  expect_false(m$At_Least[m$District == "Malta"])
  expect_equal(m$Since[m$District == "Malta"], format(runs[6]))
  expect_equal(nrow(board_unchanged_since(rows[0, ])), 0)
})

test_that("add_board_unchanged_since: only undated rows of an unchanged board; archives without Posting_Source skipped", {
  dir <- withr::local_tempdir()
  runs <- seq(as.Date("2026-08-04"), by = 7, length.out = 12)
  for (i in seq_along(runs)) {
    rows <- data.frame(District = c("Scobey", "Scobey", "Lame Deer", "Malta"),
                       Posting_Source = c("Scobey page", "OPI Jobs for Teachers", "AppliTrack", "Malta page"),
                       title = c("Math Teacher", if (i %% 2) "Art" else "Science", "Bus Monitor",
                                 if (i < 8) "Cheer Coach" else "Music Teacher"),
                       date_posted = c(NA, "2026-11-01", "2024-06-03", NA))
    # The first two archives predate Posting_Source (as WY's and MT's early archives do).
    if (i <= 2) rows$Posting_Source <- NULL
    write_archive(dir, runs[i], rows)
  }
  cc <- data.frame(District = c("Scobey", "Scobey", "Lame Deer", "Malta"),
                   Posting_Source = c("Scobey page", "OPI Jobs for Teachers", "AppliTrack", "Malta page"),
                   title = c("Math Teacher", "Science", "Bus Monitor", "Music Teacher"),
                   date_posted = c(NA, "2026-11-01", "2024-06-03", ""), stringsAsFactors = FALSE)
  out <- add_board_unchanged_since(cc, dir)
  # Scobey's page: unchanged in all 10 archives with Posting_Source, so "at least" their first run.
  expect_equal(out$Board_Unchanged_Since[1], paste("at least", format(runs[3])))
  # The OPI rows change every run; Lame Deer's AppliTrack ad is unchanged but dated; Malta changed 5 weeks ago.
  expect_true(all(is.na(out$Board_Unchanged_Since[2:4])))
  expect_equal(out$title, cc$title)
  # No archives, or no Posting_Source column: the column is added, all NA.
  expect_true(all(is.na(add_board_unchanged_since(cc, withr::local_tempdir())$Board_Unchanged_Since)))
  expect_true(all(is.na(add_board_unchanged_since(cc[, c("District", "title", "date_posted")], dir)$Board_Unchanged_Since)))
  expect_equal(nrow(add_board_unchanged_since(cc[0, ], dir)), 0)
})

test_that("note_board_unchanged and board_unchanged_note", {
  expect_equal(note_board_unchanged(c("First seen 2026-08-25", "2026-11-01", NA), c("2026-09-01", NA, "at least 2026-08-25")),
               c("First seen 2026-08-25 · board unchanged since 2026-09-01", "2026-11-01",
                 "Board unchanged since at least 2026-08-25"))
  # The date already shown: "since then" (Scobey's cell read "...at least 2026-08-25 · board unchanged since 2026-08-25").
  expect_equal(note_board_unchanged(c("On the board since at least 2026-08-25", "First seen 2026-09-15"),
                                    c("2026-08-25", "at least 2026-09-15")),
               c("On the board since at least 2026-08-25 · board unchanged since then",
                 "First seen 2026-09-15 · board unchanged since then"))
  expect_equal(board_unchanged_note(0), "")
  expect_match(board_unchanged_note(1), "^1 posting comes from .* lists it, so it counts")
  expect_match(board_unchanged_note(91), "^91 postings come from .* 8 weeks or more")
})
