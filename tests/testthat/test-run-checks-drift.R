# The drift-family weekly checks (run_checks_drift.R; package review step 6, slice 2). Parity with the states' old
# scripts was checked on their committed data and archives (claude-notes/2026-11-19_step6-parity/parity2.sh); these
# tests cover the state hooks and one small end-to-end run.

test_that("state_config validates the new hooks", {
  expect_error(state_config("T", "00", "app", k12_source_names = "District"), "k12_source_names must be a function")
  expect_error(state_config("T", "00", "app", direct_registry = list()), "direct_registry must be a function")
  expect_error(state_config("T", "00", "app", drift_min_mean = -1), "drift_min_mean")
  expect_equal(state_config("T", "00", "app")$drift_min_mean, 3)
})

test_that("source names: District by default, the state's function otherwise, NULL leaves an archive out", {
  df <- data.frame(District = c("A", "B"), Posting_Source = c("feed", "board"))
  expect_equal(state_k12_source_names(df, state_config("T", "00", "app")), c("A", "B"))
  cfg <- state_config("T", "00", "app", k12_source_names = function(d) ifelse(d$Posting_Source == "feed", "Feed", d$District))
  expect_equal(state_k12_source_names(df, cfg), c("Feed", "B"))
  cfg <- state_config("T", "00", "app", k12_source_names = function(d) if (!"Posting_Source" %in% names(d)) NULL else d$District)
  expect_null(state_k12_source_names(data.frame(District = "A"), cfg))
})

test_that("the drift step flags a source that went quiet, at the state's floor, and writes its table", {
  root <- withr::local_tempdir(); withr::local_dir(root)
  dir.create("app"); dir.create("Archivek12_Data"); dir.create("Archived_HE_Data")
  weeks <- format(as.Date("2026-10-01") + 7 * 0:3)
  for (w in weeks) {
    write.csv(data.frame(District = c(rep("A", 5), rep("B", 2))), file.path("Archivek12_Data", paste0("combined_", w, ".csv")), row.names = FALSE)
    writexl::write_xlsx(data.frame(Institution = rep("U", 4)), file.path("Archived_HE_Data", paste0("hedata_", w, ".xlsx")))
  }
  write.csv(data.frame(District = c("B", "B"), Posting_Source = "board"), file.path("app", "combinedclean.csv"), row.names = FALSE)
  writexl::write_xlsx(data.frame(Institution = rep("U", 4)), file.path("app", "hedata.xlsx"))
  feed <- list(short_name = "F", label = "Feed", url = "https://example.org", discrepancy_file = "none.csv")
  old <- current_state_config(); withr::defer(set_state_config(old))

  set_state_config(state_config("T", "00", "app", feed = feed))
  out <- capture.output(f <- check_drift_step(today = "2026-11-01", out_csv = file.path(root, "flagged.csv")))
  expect_equal(f$name, "A")                     # 5 a week, now 0
  expect_true(file.exists(file.path(root, "flagged.csv")))
  expect_match(out[1], "^Drift check: 2 K-12 baseline sources, 1 HE baseline sources, 1 flagged")

  # A district moved to a no-board Platform keeps its old baseline: skipped, and said so.
  write.csv(data.frame(District = c("A", "B"), Platform = c("OPIOnly", "Board")), "k12_district_registry.csv", row.names = FALSE)
  out <- capture.output(f <- check_drift_step(today = "2026-11-01", out_csv = file.path(root, "flagged.csv"),
                                              skip_platforms = "OPIOnly"))
  expect_equal(nrow(f), 0)
  expect_true(any(grepl("not judged (no board of their own, Platform OPIOnly): A", out, fixed = TRUE)))
  capture.output(f <- check_drift_step(today = "2026-11-01", out_csv = file.path(root, "flagged.csv")))
  expect_equal(f$name, "A")                     # without the argument, as before
  unlink("k12_district_registry.csv")

  # A floor above A's average: nothing is judged.
  set_state_config(state_config("T", "00", "app", feed = feed, drift_min_mean = 6))
  capture.output(f <- check_drift_step(today = "2026-11-01", out_csv = file.path(root, "flagged.csv")))
  expect_equal(nrow(f), 0)
})

test_that("the archives' stale rows stay out of the drift and pay-coverage history, as out of combinedclean.csv", {
  # MT's Poplar (12-01): 8 of 11 archived board rows were old ads, 5 of them with pay; the 3 counted ones had none,
  # so a history with the old ads in it flagged a pay drop that wasn't there. Archives written before the rule (no
  # Stale_Reason) are judged now with their own run date; the feed's rows aren't judged by their dates.
  root <- withr::local_tempdir(); withr::local_dir(root)
  dir.create("app"); dir.create("Archivek12_Data"); dir.create("Archived_HE_Data")
  weeks <- format(as.Date("2026-10-01") + 7 * 0:3)
  arch <- data.frame(District = c(rep("P", 11), rep("Q", 5), rep("R", 4)),
                     title = "Teacher",
                     date_posted = c(rep("2023-03-01", 8), rep("2026-09-15", 12)),
                     Posting_Source = c(rep("board", 16), rep("Feed", 4)),
                     Pay_Min = c(rep(40000, 5), rep(NA, 6), rep(50000, 5), rep(NA, 4)))
  arch$date_posted[17:20] <- "2023-03-01"   # feed rows: old dates, still counted
  for (w in weeks) {
    write.csv(arch, file.path("Archivek12_Data", paste0("combined_", w, ".csv")), row.names = FALSE)
    writexl::write_xlsx(data.frame(Institution = rep("U", 4), Pay_Min = 1), file.path("Archived_HE_Data", paste0("hedata_", w, ".xlsx")))
  }
  feed <- list(short_name = "F", label = "Feed", url = "https://example.org", discrepancy_file = "none.csv")
  old <- current_state_config(); withr::defer(set_state_config(old))
  set_state_config(state_config("T", "00", "app", feed = feed))
  counted <- counted_archive_rows(arch, "2026-11-01")
  expect_equal(as.vector(table(counted$District)[c("P", "Q", "R")]), c(3, 5, 4))
  expect_identical(counted_archive_rows(transform(arch, Stale_Reason = NA), "2026-11-01")$District, arch$District)  # its own flags stand

  write.csv(counted[c("District", "Pay_Min", "Posting_Source")], file.path("app", "combinedclean.csv"), row.names = FALSE)
  writexl::write_xlsx(data.frame(Institution = rep("U", 4), Pay_Min = 1), file.path("app", "hedata.xlsx"))
  capture.output(pay <- check_pay_coverage_step(today = "2026-11-01", out_csv = file.path(root, "pay.csv"),
                                                report_path = file.path(root, "report.md")))
  expect_equal(nrow(pay), 0)
  expect_false(file.exists(file.path(root, "report.md")))   # nor any Location section: no archive has Location

  # Location coverage (0.152.0): "U" always had Locations and lost them today; "N" never had any (Utah's uvu).
  he_week <- data.frame(Institution = rep(c("U", "N"), each = 4), Pay_Min = 1, Location = rep(c("Main", NA), each = 4))
  for (w in weeks) writexl::write_xlsx(he_week, file.path("Archived_HE_Data", paste0("hedata_", w, ".xlsx")))
  writexl::write_xlsx(transform(he_week, Location = NA_character_), file.path("app", "hedata.xlsx"))
  out <- capture.output(check_pay_coverage_step(today = "2026-11-01", out_csv = file.path(root, "pay.csv"),
                                                report_path = file.path(root, "report.md")))
  expect_true(any(grepl("Location coverage: 4 HE archived weeks with Location, 1 college(s) flagged.", out, fixed = TRUE)))
  report <- readLines(file.path(root, "report.md"))
  expect_true(any(grepl("**U** (Higher Ed): usually 100% of postings have a Location, now 0 of 4", report, fixed = TRUE)))
  expect_false(any(grepl("**N**", report, fixed = TRUE)))
  capture.output(drift <- check_drift_step(today = "2026-11-01", out_csv = file.path(root, "drift.csv")))
  expect_equal(nrow(drift), 0)
})
