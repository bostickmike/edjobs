# The weekly run's guard skips a scheduled run that GitHub started on a later Mountain-time day than its cron was due
# (Mike 2026-12-09). These run the workflow's own Python (between the PY markers) with a faked start time.

guard_day_code <- function() {
  path <- test_path("../../.github/workflows/weekly-run.yml")
  skip_if_not(file.exists(path), "weekly-run.yml is not in this tree (installed package)")
  skip_if_not_installed("yaml")
  skip_if(Sys.which("python3") == "", "no python3")
  ok <- system2("python3", c("-c", shQuote("import zoneinfo; zoneinfo.ZoneInfo('America/Denver')")),
                stdout = FALSE, stderr = FALSE)
  skip_if(ok != 0, "python3 has no zoneinfo time zone data")
  steps <- yaml::read_yaml(path)$jobs$guard$steps
  step <- Filter(function(s) identical(s$id, "day"), steps)[[1]]
  lines <- strsplit(step$run, "\n", fixed = TRUE)[[1]]
  from <- grep("<<'PY'$", lines); to <- which(lines == "PY")
  expect_length(from, 1); expect_length(to, 1)
  lines[(from + 1):(to - 1)]
}

run_guard_day <- function(code, cron, now_utc, tz = "America/Denver") {
  py <- withr::local_tempfile(fileext = ".py"); out <- withr::local_tempfile()
  writeLines(code, py); file.create(out)
  log <- withr::with_envvar(c(CRON = cron, NOW_UTC = now_utc, TZ = tz, GITHUB_OUTPUT = out),
                            system2("python3", py, stdout = TRUE, stderr = TRUE))
  list(wrong_day = sub("^wrong_day=", "", readLines(out)), log = log)
}

test_that("a scheduled run that starts on its cron's Mountain day goes ahead", {
  code <- guard_day_code()
  # Utah on time (Wednesday 00:20 MST).
  expect_equal(run_guard_day(code, "17 7 * * 3,6", "2026-12-09T07:20:00+00:00")$wrong_day, "false")
  # MT's Thursday 12-03 run started 23:46 MST the same day: still Thursday.
  expect_equal(run_guard_day(code, "17 7 * * 1,4", "2026-12-04T06:46:54+00:00")$wrong_day, "false")
  # A backup cron (12:17 MST) started 5 h late, same day.
  expect_equal(run_guard_day(code, "17 19 * * 1,4", "2026-12-07T23:50:00+00:00")$wrong_day, "false")
  # Summer time: 07:17 UTC is 01:17 MDT Monday.
  expect_equal(run_guard_day(code, "17 7 * * 1,4", "2026-07-06T07:20:00+00:00")$wrong_day, "false")
  # Every day ("*"), as the presence check's crons.
  expect_equal(run_guard_day(code, "17 13 * * *", "2026-12-08T19:33:34+00:00")$wrong_day, "false")
})

test_that("a scheduled run that GitHub started the next day or later is skipped", {
  code <- guard_day_code()
  # Utah's Wednesday 12-02 run started Thursday 02:03 MST (wrote a 12-03 update).
  r <- run_guard_day(code, "17 7 * * 3,6", "2026-12-03T09:03:03+00:00")
  expect_equal(r$wrong_day, "true")
  expect_true(any(grepl("due on 2026-12-02 but GitHub started it on 2026-12-03", r$log, fixed = TRUE)))
  # A backup cron due Monday 12:17 MST, started Tuesday 00:10 MST.
  expect_equal(run_guard_day(code, "17 19 * * 1,4", "2026-12-08T07:10:00+00:00")$wrong_day, "true")
  # Ranges: Monday-Friday cron due Friday, started Saturday.
  expect_equal(run_guard_day(code, "17 7 * * 1-5", "2026-12-12T08:00:00+00:00")$wrong_day, "true")
})

test_that("a cron the guard can't read lets the run go ahead, with a warning", {
  code <- guard_day_code()
  r <- run_guard_day(code, "*/15 7 * * 3", "2026-12-09T08:00:00+00:00")
  expect_equal(r$wrong_day, "false")
  expect_true(any(grepl("::warning::", r$log, fixed = TRUE)))
})
