# The auto-fix issue step (run_checks_autofix.R; package review step 6, slice 5). Old-vs-new parity on five
# scenarios in each state, through a fake gh that logs every call: claude-notes/2026-11-19_step6-parity/slice5/.
# Here: a shell stub for gh, for the cap, the recovery close and the "still flagged" comment.

local_fake_gh <- function(issues_json, env = parent.frame()) {
  skip_on_os("windows")
  dir <- withr::local_tempdir(.local_envir = env)
  log <- file.path(dir, "gh.log")
  writeLines(issues_json, file.path(dir, "issues.json"))
  writeLines(c("#!/bin/sh", sprintf("echo \"$*\" >> '%s'", log),
               sprintf("case \"$1 $2\" in \"issue list\") cat '%s' ;; \"issue create\") echo https://github.com/o/r/issues/100 ;; esac",
                       file.path(dir, "issues.json"))),
             file.path(dir, "gh"))
  Sys.chmod(file.path(dir, "gh"), "755")
  withr::local_envvar(PATH = paste(dir, Sys.getenv("PATH"), sep = .Platform$path.sep), GITHUB_REPOSITORY = "o/r",
                      AUTOFIX_ENGINE = "none", COPILOT_TOKEN = "", .local_envir = env)
  log
}

test_that("new issues are capped, a still-flagged source gets a comment, a recovered one is closed", {
  old <- current_state_config(); withr::defer(set_state_config(old))
  set_state_config(state_config("T", "00", "app"))
  log <- local_fake_gh(jsonlite::toJSON(data.frame(
    number = c(7L, 8L), createdAt = "2026-11-10T00:00:00Z",
    body = c("<!-- autofix-source: Old A -->", "<!-- autofix-source: Recovered B -->"))))
  results <- withr::local_tempfile(fileext = ".csv")
  write.csv(data.frame(name = c("Old A", "N1", "N2", "N3"), type = "K-12", mean_count = 5, count = 0,
                       url = NA, verdict = "likely_broken", error_message = NA, llm_note = NA, llm_titles = "",
                       page_text = NA), results, row.names = FALSE)
  out <- capture.output(file_autofix_issues_step(results, max_new_issues = 2, today = as.Date("2026-11-19")))
  expect_true(any(grepl("Commented on #7 (Old A)", out, fixed = TRUE)))
  expect_equal(sum(grepl("^Created #100 for N[12]$", out)), 2)
  expect_true(any(grepl("Cap of 2 new auto-fix issues reached; skipping N3", out, fixed = TRUE)))
  expect_true(any(grepl("Closed #8 (Recovered B: not_flagged)", out, fixed = TRUE)))
  calls <- readLines(log)
  expect_true(any(grepl("^issue close 8 --comment Closing: Recovered B is no longer flagged", calls)))
  expect_false(any(grepl("assignee|workflow run", calls)))   # engine none: filed, not handed off
})

test_that("no results file closes every open issue", {
  old <- current_state_config(); withr::defer(set_state_config(old))
  set_state_config(state_config("T", "00", "app"))
  log <- local_fake_gh(jsonlite::toJSON(data.frame(number = 9L, createdAt = "2026-11-10T00:00:00Z",
                                                   body = "<!-- autofix-source: C -->")))
  out <- capture.output(file_autofix_issues_step(file.path(tempdir(), "no-such-results.csv")))
  expect_true(any(grepl("Closed #9 (C: not_flagged)", out, fixed = TRUE)))
})

test_that("state_config validates canonical_source_name and drift_intro", {
  expect_error(state_config("T", "00", "app", canonical_source_name = "x"), "canonical_source_name")
  expect_error(state_config("T", "00", "app", drift_intro = c("a", "b")), "drift_intro")
})

test_that("corroboration: scrape errors, missing URLs and rendered pages get their verdicts; names go through the state's canonicalizer", {
  old <- current_state_config(); withr::defer(set_state_config(old))
  root <- withr::local_tempdir(); withr::local_dir(root); dir.create("app")
  set_state_config(state_config("T", "00", "app",
    feed = list(short_name = "FEED", label = "Statewide feed", url = "https://feed.example", discrepancy_file = "d.csv"),
    scraper_sources = list(scraper_calls(list(
      "Alpha Schools Raw" = list(fn = "f", args = list(), url = "https://alpha.example"),
      "Beta Schools" = list(fn = "f", args = list(), url = "https://beta.example")), where = "a test")),
    canonical_source_name = function(x) sub(" Raw$", "", x), drift_intro = "Custom intro."))
  write.csv(data.frame(District = "Alpha Schools", title = "Math Teacher", Posting_Source = "board"),
            file.path("app", "combinedclean.csv"), row.names = FALSE)
  write.csv(data.frame(name = c("Alpha Schools", "Beta Schools", "Gamma Schools"), mean_count = c(6, 4, 3),
                       n_weeks = 4, count = 0, type = "K-12", scrape_error = c(NA, "HTTP 500", NA),
                       safety_net_vacancies = 0), "flagged.csv", row.names = FALSE)
  rendered <- character(0)
  render <- function(url) { rendered <<- c(rendered, url); "" }
  withr::local_envvar(GEMINI_API_KEY = "")
  out <- capture.output(res <- corroborate_drift_step("flagged.csv", "results.csv", "report.md", render = render,
                                                      today = as.Date("2026-11-19")))
  expect_equal(rendered, "https://alpha.example")   # canonicalized name found its URL; the errored one isn't rendered
  expect_equal(res$verdict, c("inconclusive", "confirmed_broken", "no_url_available"))   # no LLM: stays inconclusive
  expect_equal(read.csv("results.csv")$name, res$name)
  report <- readLines("report.md")
  expect_true(any(grepl("Custom intro.", report, fixed = TRUE)))
})

test_that("corroboration: nothing flagged does nothing", {
  root <- withr::local_tempdir(); withr::local_dir(root)
  write.csv(data.frame(name = character(0)), "flagged.csv", row.names = FALSE)
  expect_output(res <- corroborate_drift_step("flagged.csv", "results.csv", "report.md"), "Nothing flagged")
  expect_null(res)
  expect_false(file.exists("results.csv"))
})

test_that("corroboration: a source judged genuinely empty is still named in the report", {
  # University of Providence dropped to 0 on 2026-11-10, its page was judged empty, and it appeared in no drift
  # comment (claude-notes/2026-11-21_step8-review/, section B; test-kit item 7).
  old <- current_state_config(); withr::defer(set_state_config(old))
  root <- withr::local_tempdir(); withr::local_dir(root); dir.create("app")
  set_state_config(state_config("T", "00", "app",
    feed = list(short_name = "FEED", label = "Statewide feed", url = "https://feed.example", discrepancy_file = "d.csv"),
    scraper_sources = list(scraper_calls(list(
      "Delta College" = list(fn = "f", args = list(), url = "https://delta.example/jobs")), where = "a test"))))
  write.csv(data.frame(District = "Other", title = "Cook", Posting_Source = "board"),
            file.path("app", "combinedclean.csv"), row.names = FALSE)
  write.csv(data.frame(name = "Delta College", mean_count = 4, n_weeks = 4, count = 0, type = "Higher Ed",
                       scrape_error = NA, safety_net_vacancies = 0), "flagged.csv", row.names = FALSE)
  withr::local_envvar(GEMINI_API_KEY = "")
  capture.output(res <- corroborate_drift_step("flagged.csv", "results.csv", "report.md",
                                               render = function(url) "Careers. There are currently no open positions.",
                                               today = as.Date("2026-11-22")))
  expect_equal(res$verdict, "looks_genuinely_empty")
  report <- readLines("report.md")
  expect_true(any(grepl("flagged 1 source(s) as of 2026-11-22. 1 of them looked genuinely empty", report, fixed = TRUE)))
  expect_true(any(grepl("### Judged genuinely empty", report, fixed = TRUE)))
  expect_false(any(grepl("still need a human look", report, fixed = TRUE)))
  expect_true(any(grepl("- **Delta College** (Higher Ed): averaged 4.0/week, now 0 -- https://delta.example/jobs",
                        report, fixed = TRUE)))
})

test_that("corroborate_drift_step: a page with no body text (render gives NULL) is inconclusive, not a crash", {
  # MT's 2026-12-03 run: innerText was undefined for one page, so the step stopped and the sources after it went unchecked.
  old <- current_state_config(); withr::defer(set_state_config(old))
  root <- withr::local_tempdir(); withr::local_dir(root); dir.create("app")
  set_state_config(state_config("T", "00", "app",
    feed = list(short_name = "FEED", label = "Statewide feed", url = "https://feed.example", discrepancy_file = "d.csv"),
    scraper_sources = list(scraper_calls(list(
      "Delta College" = list(fn = "f", args = list(), url = "https://delta.example/jobs"),
      "Echo College" = list(fn = "f", args = list(), url = "https://echo.example/jobs")), where = "a test"))))
  write.csv(data.frame(District = "Other", title = "Cook", Posting_Source = "board"),
            file.path("app", "combinedclean.csv"), row.names = FALSE)
  write.csv(data.frame(name = c("Delta College", "Echo College"), mean_count = 4, n_weeks = 4, count = 0,
                       type = "Higher Ed", scrape_error = NA, safety_net_vacancies = 0), "flagged.csv", row.names = FALSE)
  withr::local_envvar(GEMINI_API_KEY = "")
  render <- function(url) if (grepl("delta", url)) NULL else "Careers. There are currently no open positions."
  capture.output(res <- corroborate_drift_step("flagged.csv", "results.csv", "report.md", render = render,
                                               today = as.Date("2026-12-03")))
  expect_equal(res$name, c("Delta College", "Echo College"))
  expect_equal(res$verdict, c("inconclusive", "looks_genuinely_empty"))
  expect_true(is.na(res$page_text[1]))
})

test_that("drift report: judged-empty sources come after the ones needing a look; none of either gives no report", {
  row <- function(name, verdict) data.frame(name = name, type = "Higher Ed", mean_count = 3, count = 0,
                                            url = NA_character_, verdict = verdict, error_message = NA_character_,
                                            llm_note = NA_character_, stringsAsFactors = FALSE)
  lines <- build_drift_report_markdown(row("Broken U", "likely_broken"), judged_empty = row("Quiet U", "looks_genuinely_empty"),
                                       date = as.Date("2026-11-22"), feed_short_name = "FEED")
  expect_equal(lines[1], "Automated drift check flagged 2 source(s) as of 2026-11-22. 1 of them looked genuinely empty on the live page (listed last).")
  expect_lt(grep("Broken U", lines), grep("Quiet U", lines))
  expect_lt(grep("### Likely broken", lines), grep("### Judged genuinely empty", lines))
  expect_equal(build_drift_report_markdown(row("x", "likely_broken")[0, ], judged_empty = row("y", "looks_genuinely_empty")[0, ]),
               character(0))
  # Without judged_empty the report is as before.
  expect_equal(build_drift_report_markdown(row("Broken U", "likely_broken"), date = as.Date("2026-11-22"))[1],
               "Automated drift check flagged 1 source(s) as of 2026-11-22.")
})

test_that("corroboration: a parser's 'page changed' error is rendered and can get an auto-fix issue", {
  # edjobs 0.77.0: a classic CyberSchool page with no jobs list stops the parser. That is a redesign or a moved
  # page (a fix in code or the registry), unlike a site failure, so it isn't confirmed_broken.
  old <- current_state_config(); withr::defer(set_state_config(old))
  root <- withr::local_tempdir(); withr::local_dir(root); dir.create("app")
  set_state_config(state_config("T", "00", "app",
    feed = list(short_name = "FEED", label = "Statewide feed", url = "https://feed.example", discrepancy_file = "d.csv"),
    scraper_sources = list(scraper_calls(list(
      "Highwood" = list(fn = "f", args = list(), url = "https://highwood.example/District/Jobs/")), where = "a test"))))
  write.csv(data.frame(District = "Other", title = "Cook", Posting_Source = "board"),
            file.path("app", "combinedclean.csv"), row.names = FALSE)
  write.csv(data.frame(name = "Highwood", mean_count = 4, n_weeks = 4, count = 0, type = "K-12",
                       scrape_error = "CyberSchool page has no jobs list (div.pageData > div.listItem_list): not the jobs page, or the site changed",
                       safety_net_vacancies = 0), "flagged.csv", row.names = FALSE)
  rendered <- character(0)
  withr::local_envvar(GEMINI_API_KEY = "")
  capture.output(res <- corroborate_drift_step("flagged.csv", "results.csv", "report.md",
                                               render = function(url) { rendered <<- c(rendered, url); "Jobs" },
                                               today = as.Date("2026-11-22")))
  expect_equal(rendered, "https://highwood.example/District/Jobs/")
  expect_equal(res$verdict, "likely_broken")
  expect_match(res$llm_note, "the scraper says the page changed", fixed = TRUE)
})

test_that("corroboration: a college read from a shared board that was read fine isn't sent for a fix", {
  # MT's Helena College, 2026-11-30 and 12-01: 2 of UM's 35 shared-board postings matched its location; rendering
  # the shared page (UM's postings) made it look broken, and it was filed twice (MT #181, #185).
  old <- current_state_config(); withr::defer(set_state_config(old))
  root <- withr::local_tempdir(); withr::local_dir(root); dir.create("app")
  set_state_config(state_config("T", "00", "app",
    scraper_sources = list(scraper_calls(list(
      "Helena College" = list(fn = "f", args = list(), url = "https://board.example/um"),
      "Other College" = list(fn = "f", args = list(), url = "https://board.example/other")), where = "a test"))))
  write.csv(data.frame(Institution = c("University of Montana", "Helena College", "Other College", "Owner Two"),
                       Platform = c("Neogov", "SharesBoard", "SharesBoard", "Neogov"),
                       Feed_URL = c("um", "um", "two", "two")), "he_institution_registry.csv", row.names = FALSE)
  write.csv(data.frame(timestamp = 1:3, source = c("University of Montana", "Owner Two", "Owner Two"),
                       status = c("ok", "ok", "error")), "scrape_log.csv", row.names = FALSE)
  write.csv(data.frame(name = c("Helena College", "Other College"), mean_count = 10.8, n_weeks = 8, count = c(2, 0),
                       type = "Higher Ed", scrape_error = NA, safety_net_vacancies = 0), "flagged.csv", row.names = FALSE)
  rendered <- character(0)
  withr::local_envvar(GEMINI_API_KEY = "")
  capture.output(res <- corroborate_drift_step("flagged.csv", "results.csv", "report.md",
                                               render = function(url) { rendered <<- c(rendered, url); "" },
                                               today = as.Date("2026-12-01")))
  expect_equal(res$verdict[res$name == "Helena College"], "looks_genuinely_empty")
  expect_match(res$llm_note[res$name == "Helena College"], "University of Montana's shared board, which this run read fine; 2 posting")
  # Its owner's latest scrape failed: rendered and judged as before.
  expect_equal(rendered, "https://board.example/other")
  expect_equal(shared_board_owner_read("Nope", read.csv("he_institution_registry.csv"), read.csv("scrape_log.csv")), NA_character_)
})
