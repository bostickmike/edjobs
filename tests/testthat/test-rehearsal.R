# rehearse() runs rehearsal_steps(); these keep that list in step with the reusable workflow it rehearses.

workflow_step_names <- function() {
  path <- test_path("../../.github/workflows/weekly-run.yml")
  skip_if_not(file.exists(path), "weekly-run.yml is not in this tree (installed package)")
  skip_if_not_installed("yaml")
  jobs <- yaml::read_yaml(path)$jobs
  unlist(lapply(jobs, function(j) vapply(j$steps, function(s) if (is.null(s$name)) NA_character_ else s$name, "")),
         use.names = FALSE)
}

test_that("every named step of weekly-run.yml is rehearsed or listed as GitHub-only", {
  wf <- stats::na.omit(workflow_step_names())
  covered <- c(rehearsal_steps()$name, rehearsal_github_only_steps())
  expect_equal(setdiff(wf, covered), character(0))
})

test_that("every rehearsed and GitHub-only step is still in weekly-run.yml, in the workflow's order", {
  wf <- stats::na.omit(workflow_step_names())
  st <- rehearsal_steps()
  expect_equal(setdiff(st$name[!st$rehearsal_only], wf), character(0))
  expect_equal(setdiff(rehearsal_github_only_steps(), wf), character(0))
  expect_equal(intersect(wf, st$name), st$name[!st$rehearsal_only])
  expect_false(any(duplicated(st$name)))
})

test_that("the rehearsal blocks where the workflow does (continue-on-error)", {
  path <- test_path("../../.github/workflows/weekly-run.yml")
  skip_if_not(file.exists(path))
  skip_if_not_installed("yaml")
  steps <- yaml::read_yaml(path)$jobs$scrape$steps
  coe <- vapply(steps, function(s) isTRUE(s$`continue-on-error`), TRUE)
  nm <- vapply(steps, function(s) if (is.null(s$name)) NA_character_ else s$name, "")
  st <- rehearsal_steps()
  st <- st[!st$rehearsal_only, ]
  expect_equal(st$blocking, !coe[match(st$name, nm)])
})

test_that("read_weekly_inputs() reads a state's caller workflow", {
  skip_if_not_installed("yaml")
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, ".github", "workflows"), recursive = TRUE)
  writeLines(c(
    "name: Weekly job data refresh",
    "on:",
    "  workflow_dispatch: {}",
    "jobs:",
    "  weekly:",
    "    uses: bostickmike/edjobs/.github/workflows/weekly-run.yml@v0.168.0",
    "    with:",
    "      app_dir: Mt_Ed_Jobs",
    "      rmd: Mt_ED_Jobs.Rmd",
    "      state_checks: |",
    "        .github/scripts/check_opi_crosscheck.R",
    "        .github/scripts/check_frozen_boards.R"
  ), file.path(dir, ".github", "workflows", "weekly-scrape.yml"))
  x <- read_weekly_inputs(dir)
  expect_equal(x$app_dir, "Mt_Ed_Jobs")
  expect_equal(x$rmd, "Mt_ED_Jobs.Rmd")
  expect_true(is.na(x$timezone))
  expect_equal(x$state_checks, c(".github/scripts/check_opi_crosscheck.R", ".github/scripts/check_frozen_boards.R"))
  expect_match(x$uses, "@v0.168.0$")

  writeLines(c("jobs:", "  weekly:", "    uses: bostickmike/edjobs/.github/workflows/weekly-run.yml@v0.167.0",
               "    with:", "      app_dir: Ut_Ed_Jobs", "      rmd: Ut_ED_Jobs.Rmd", "      timezone: America/Boise"),
             file.path(dir, ".github", "workflows", "weekly-scrape.yml"))
  x <- read_weekly_inputs(dir)
  expect_equal(x$state_checks, character(0))
  expect_equal(x$timezone, "America/Boise")
})

test_that("each state repo next to this one parses (when the workspace is here)", {
  skip_if_not_installed("yaml")
  repos <- Sys.glob(test_path("../../../*-Education-Jobs-Dashboard"))
  skip_if(!length(repos), "no state repos beside edjobs")
  for (r in repos) {
    x <- read_weekly_inputs(r)
    expect_true(file.exists(file.path(r, x$app_dir)), info = r)
    expect_true(file.exists(file.path(r, x$app_dir, x$rmd)) || file.exists(file.path(r, x$rmd)), info = r)
    for (s in x$state_checks) expect_true(file.exists(file.path(r, s)), info = paste(r, s))
  }
})

test_that("rehearse() refuses a folder that isn't a state repo checkout", {
  dir <- withr::local_tempdir()
  expect_error(rehearse(dir), "not a state repo checkout")
})

test_that("the rehearsal copy starts without scrape_log.csv, as GitHub's checkout does", {
  skip_if(Sys.which("rsync") == "")
  from <- withr::local_tempdir()
  dir.create(file.path(from, "tests", "testthat"), recursive = TRUE)
  for (f in c("scrape_log.csv", "tests/testthat/scrape_log.csv", "keep.csv")) writeLines("x", file.path(from, f))
  to <- file.path(withr::local_tempdir(), "copy")
  rehearsal_copy(from, to)
  expect_true(file.exists(file.path(to, "keep.csv")))
  expect_false(file.exists(file.path(to, "scrape_log.csv")))
  expect_false(file.exists(file.path(to, "tests/testthat/scrape_log.csv")))
})
