# The reclassify machinery's pure parts. reclassify_committed_data() itself installs a previous pin and rebuilds a
# state's whole history in child processes; it is checked on the real states (MT, WY, Utah) when it changes.

test_that("in_committed_order() keeps committed rows, their order and text; new rows go after their week", {
  old <- data.frame(Posting_ID = c("a", "b", "c"), Archive_Date = c("2026-12-01", "2026-12-01", "2026-12-04"),
                    position = c("Teacher", "", "Aide"), Note = c("x\r\ny", "k", "z"), stringsAsFactors = FALSE)
  new <- data.frame(Posting_ID = c("c", "d", "a", "b"), Archive_Date = as.Date(c("2026-12-04", "2026-12-01", "2026-12-01", "2026-12-01")),
                    position = c("Paraprofessional", "Cook", "Teacher", NA), Note = c("z", "n", "x\ny", "k"),
                    Extra = "e", stringsAsFactors = FALSE)
  out <- in_committed_order(new, old, c("Posting_ID", "Archive_Date"))
  expect_equal(out$Posting_ID, c("a", "b", "d", "c"))
  expect_equal(out$position, c("Teacher", "", "Cook", "Paraprofessional"))   # "" kept where the rebuild has NA
  expect_equal(out$Note[1], "x\r\ny")                                         # committed text kept
  expect_equal(names(out), c("Posting_ID", "Archive_Date", "position", "Note", "Extra"))
  expect_type(out$Archive_Date, "character")
})

test_that("committed_history_files() names every file reclassify_committed_data() compares", {
  k12 <- list(combinedclean = 1, k12jobs = 2, allsum = 3, allnow = 4, k12_district_weekly_totals = 5,
              k12_jobtype_weekly_totals = 6)
  he <- list(facultydata = 7, allsum_he = 8, allnow_he = 9, he_institution_weekly_totals = 10, he_jobtype_weekly_totals = 11)
  f <- committed_history_files(k12, he)
  expect_setequal(names(f), names(HISTORY_ROW_IDENTITY))
  expect_equal(f[["k12jobanalysis.csv"]], 2)
})

test_that("rebuild_history_main() saves the rebuild for a parent process and writes with --write", {
  app <- withr::local_tempdir()
  rebuilt <- list("allnow.csv" = data.frame(District = "A", Archive_Date = as.Date("2026-12-01"), n = 2))
  rds <- tempfile(fileext = ".rds")
  capture.output(rebuild_history_main(function() rebuilt, app, args = c("--rds", rds)))
  expect_equal(readRDS(rds), rebuilt)
  expect_false(file.exists(file.path(app, "allnow.csv")))
  printed <- capture.output(rebuild_history_main(function() rebuilt, app, args = "--write"))
  expect_equal(utils::read.csv(file.path(app, "allnow.csv"))$Archive_Date, "2026-12-01")
  expect_true(any(grepl("allnow.csv 1", printed)))
})

test_that("reclassify_committed_data() refuses to run without the pinned edjobs installed", {
  st <- withr::local_tempdir()
  writeLines("0.0.1", file.path(st, "EDJOBS_VERSION"))
  withr::with_dir(st, expect_error(reclassify_committed_data(app_dir = "app"), "Install the pinned edjobs first"))
})
