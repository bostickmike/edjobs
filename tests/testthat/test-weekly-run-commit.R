test_that("the weekly run commits district_towns.csv and never loses its push to an unlisted changed file", {
  path <- test_path("../../.github/workflows/weekly-run.yml")
  skip_if_not(file.exists(path), "weekly-run.yml is not in this tree (installed package)")
  wf <- paste(readLines(path), collapse = "\n")
  # MT 2026-12-10: refresh_district_towns() rewrote district_towns.csv, which nothing committed; the dirty tree
  # made `git pull --rebase` refuse and the run's data was never pushed.
  expect_match(wf, '"$APP_DIR/district_towns.csv"', fixed = TRUE)
  expect_match(wf, "git pull --rebase --autostash origin", fixed = TRUE)
  expect_false(grepl("git pull --rebase origin", wf, fixed = TRUE))
  expect_match(wf, "not in its commit list", fixed = TRUE)
})

test_that("the weekly run commits boards_not_read.csv", {
  path <- test_path("../../.github/workflows/weekly-run.yml")
  skip_if_not(file.exists(path), "weekly-run.yml is not in this tree (installed package)")
  wf <- paste(readLines(path), collapse = "\n")
  # MT 2026-12-14 (first run on 0.201.0): write_boards_not_read() wrote it, but no commit list named it (a new,
  # untracked file draws no "not in its commit list" warning), so the Data tab card never appeared.
  expect_match(wf, '"$APP_DIR/boards_not_read.csv"', fixed = TRUE)
})
