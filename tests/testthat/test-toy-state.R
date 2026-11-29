# The toy state (inst/toystate/): a made-up state with four districts (AppliTrack, SchoolSpring, TedK12, Apptegy),
# two colleges (PeopleAdmin, NEOGOV), and no statewide feed (feed = NULL), run end to end through the package as a
# third state would run it. HTTP answers come from real captured fixtures (the schools' names are made up; the postings
# are real), and the Apptegy page from a stand-in browser session. 2026-11-17 package review, step 3: it measures what
# a new state still has to write (the functions in pipeline.R) and checks the package stages and no-feed checks.

toy_fixture <- function(name) test_path("fixtures", name)

toy_state_env <- function() {
  toy_dir <- system.file("toystate", package = "edjobs")
  # Only the package's exports, as a state attaching library(edjobs) sees them.
  env <- new.env(parent = as.environment("package:edjobs"))
  env$toy_dir <- toy_dir
  sys.source(file.path(toy_dir, "state_config.R"), envir = env)
  sys.source(file.path(toy_dir, "pipeline.R"), envir = env)
  env
}

# Run 1 serves every fixture as captured; run 2 drops SchoolSpring's first posting (filled) and serves empty
# TedK12 and PeopleAdmin boards.
toy_http <- function(run) {
  applitrack <- readBin(toy_fixture("applitrack_output_park1_pay.bin"), "raw", file.size(toy_fixture("applitrack_output_park1_pay.bin")))
  spring <- jsonlite::fromJSON(toy_fixture("schoolspring_lewistown.json"), simplifyVector = FALSE)
  if (run == 2) spring$value$jobsList <- spring$value$jobsList[-1]
  spring_page <- jsonlite::toJSON(spring, auto_unbox = TRUE, null = "null")
  spring_empty <- '{"success":true,"message":"","validationErrors":[],"value":{"page":2,"size":50,"jobsList":[]}}'
  tedk12 <- paste(readLines(toy_fixture("tedk12_goshen.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  if (run == 2) tedk12 <- sub("(?s)<table.*</table>", "<table></table>", tedk12, perl = TRUE)
  pa_atom <- paste(readLines(toy_fixture("peopleadmin_atom_mt.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  if (run == 2) pa_atom <- '<?xml version="1.0" encoding="UTF-8"?><feed xml:lang="en-US" xmlns="http://www.w3.org/2005/Atom"><title>Empty</title></feed>'
  pa_page <- paste(readLines(toy_fixture("peopleadmin_posting_msu_51221_2026-11-01.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  neogov_p1 <- paste(readLines(toy_fixture("neogov_cwc.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  neogov_empty <- '<div class="jobs-not-found-container"><h2 class="not-found-text">No jobs at this time.</h2></div>'
  neogov_detail <- paste(readLines(toy_fixture("neogov_posting_cwc_5473025_jsonld_2026-11-12.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  function(req) {
    u <- req$url
    if (grepl("applitrack\\.com/aldercreek/", u)) {
      return(httr2::response(status_code = 200, url = u, body = applitrack))
    } else if (grepl("schoolspring\\.com/api/", u)) {
      return(httr2::response(status_code = 200, url = u, body = charToRaw(if (grepl("[?&]page=1(&|$)", u)) spring_page else spring_empty)))
    } else if (grepl("cedarflats\\.tedk12\\.com", u)) {
      return(httr2::response(status_code = 200, url = u, body = charToRaw(enc2utf8(tedk12))))
    } else if (grepl("jobs\\.aldercollege\\.example/postings/search\\.atom", u)) {
      return(httr2::response(status_code = 200, url = u, headers = list("Content-Type" = "application/atom+xml; charset=utf-8"),
                             body = charToRaw(enc2utf8(pa_atom))))
    } else if (grepl("jobs\\.gfcmsu\\.edu/postings/", u)) {
      return(httr2::response(status_code = 200, url = u, body = charToRaw(enc2utf8(pa_page))))
    } else if (grepl("schooljobs\\.com/careers/home/index", u)) {
      return(httr2::response(status_code = 200, url = u, body = charToRaw(enc2utf8(if (grepl("[?&]page=1(&|$)", u)) neogov_p1 else neogov_empty))))
    } else if (grepl("schooljobs\\.com/careers/cwc/jobs/", u)) {
      return(httr2::response(status_code = 200, url = u, body = charToRaw(enc2utf8(neogov_detail))))
    }
    stop("toy state: unexpected request ", u)
  }
}

toy_session_factory <- function() {
  text <- paste(readLines(toy_fixture("apptegy_plevna_rendered.txt"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  function() list(Page = list(navigate = function(...) NULL, loadEventFired = function(...) NULL),
                  Runtime = list(evaluate = function(js) list(result = list(value = text))),
                  close = function() NULL)
}

toy_run <- function(env, out, run, run_date) {
  httr2::local_mocked_responses(toy_http(run))
  list(
    k12 = suppressMessages(env$toy_k12_run(out, as.Date(run_date), session_factory = toy_session_factory())),
    he = suppressMessages(env$toy_he_run(out, as.Date(run_date)))
  )
}

test_that("the toy state runs end to end: K-12 and colleges, two runs, a same-day re-run, its run expectations", {
  skip_if_not_installed("writexl")
  withr::defer(set_state_config(NULL))
  env <- toy_state_env()
  out <- withr::local_tempdir()
  app <- file.path(out, "app")

  r1 <- toy_run(env, out, 1, "2026-11-02")
  c1 <- r1$k12; h1 <- r1$he
  expect_named(c1, K12_POSTING_COLUMNS)
  by_district <- table(c1$District)
  expect_setequal(names(by_district), read_k12_registry(env$toy_registry_csv)$District)
  expect_true(all(by_district > 0))
  methods <- tapply(c1$Posting_Identity_Method, c1$Posting_Source, unique)
  lab <- function(p) k12_posting_source_label(p)   # the labels k12_raw_rows() writes (0.114.0)
  link <- "Stable per-posting ID"; fallback <- "Source fallback: district + board + title + posted date"
  expect_equal(methods[[lab("AppliTrack")]], link); expect_equal(methods[[lab("SchoolSpring")]], link)
  expect_equal(methods[[lab("TedK12")]], link); expect_equal(methods[[lab("Apptegy")]], fallback)
  expect_true(any(c1$position == "Teacher"))
  expect_true(any(!is.na(c1$Pay_Min) & c1$Posting_Source == lab("AppliTrack")))      # posted pay read and kept
  expect_true(any(!is.na(c1$Est_Pay)))                                          # the state's own OEWS areas used

  expect_setequal(unique(h1$Institution), read_he_registry(env$toy_he_registry_csv)$Institution)
  expect_true("other_town" %in% h1$Place_Basis)                                   # Riverton placed off main campus
  expect_true(file.exists(file.path(app, "hedata.xlsx")))
  expect_true(file.exists(file.path(app, "facultydata.csv")))
  expect_true(file.exists(file.path(app, "he_institution_weekly_totals.csv")))

  r2 <- toy_run(env, out, 2, "2026-11-09")
  c2 <- r2$k12; h2 <- r2$he
  expect_false("Cedar Flats School District" %in% c2$District)                  # an empty board: no rows, no error
  expect_false("Alder Creek College" %in% h2$Institution)                         # an empty college board: no rows, no error
  spring1 <- c1$Posting_ID[c1$Posting_Source == lab("SchoolSpring")]
  spring2 <- c2$Posting_ID[c2$Posting_Source == lab("SchoolSpring")]
  expect_equal(length(spring2), length(spring1) - 1)
  expect_true(all(spring2 %in% spring1))                                         # ids stay put across runs
  expect_setequal(c2$Posting_ID[c2$Posting_Source == lab("Apptegy")], c1$Posting_ID[c1$Posting_Source == lab("Apptegy")])
  log <- utils::read.csv(file.path(out, "scrape_log.csv"))
  expect_true(any(log$status == "empty"))

  teacher_rows <- nrow(utils::read.csv(file.path(app, "k12jobanalysis.csv")))
  faculty_rows <- nrow(utils::read.csv(file.path(app, "facultydata.csv")))
  totals <- utils::read.csv(file.path(app, "k12_district_weekly_totals.csv"))
  he_totals <- utils::read.csv(file.path(app, "he_institution_weekly_totals.csv"))
  expect_setequal(unique(totals$Archive_Date), c("2026-11-02", "2026-11-09"))
  expect_setequal(unique(he_totals$Archive_Date), c("2026-11-02", "2026-11-09"))
  toy_run(env, out, 2, "2026-11-09")                                             # same-day re-run replaces
  expect_equal(nrow(utils::read.csv(file.path(app, "k12jobanalysis.csv"))), teacher_rows)
  expect_equal(nrow(utils::read.csv(file.path(app, "facultydata.csv"))), faculty_rows)

  exp <- read_run_expectations(file.path(env$toy_dir, "run_expectations.csv"))
  expect_equal(validate_run_expectations(exp, root = out, check_files = TRUE), character(0))
  res <- evaluate_run_expectations(exp, "2026-11-09", root = out)
  expect(all(res$Status == "pass"), paste(res$id[res$Status != "pass"], res$Status[res$Status != "pass"], res$Detail[res$Status != "pass"], collapse = "; "))
})

test_that("weekly checks and canaries run cleanly with no statewide feed (feed = NULL)", {
  skip_if_not_installed("writexl")
  withr::defer(set_state_config(NULL))
  env <- toy_state_env()
  out <- withr::local_tempdir()

  r1 <- toy_run(env, out, 1, "2026-11-02")
  file.copy(file.path(out, "app", "combinedclean.csv"), file.path(out, "baseline_combinedclean.csv"))
  file.copy(file.path(out, "app", "hedata.xlsx"), file.path(out, "baseline_hedata.xlsx"))
  # Add a second prior week so Cedar Flats (weeks 1-2, 0 in week 3) clears min_mean_count = 3.
  file.copy(file.path(out, "Archivek12_Data", "combined_2026-11-02.csv"),
            file.path(out, "Archivek12_Data", "combined_2026-10-26.csv"))
  file.copy(file.path(out, "Archived_HE_Data", "hedata_2026-11-02.xlsx"),
            file.path(out, "Archived_HE_Data", "hedata_2026-10-26.xlsx"))
  r2 <- toy_run(env, out, 2, "2026-11-09")

  withr::local_dir(out)
  cfg <- current_state_config()
  cfg$app_dir <- "app"
  set_state_config(cfg)
  file.copy(env$toy_registry_csv, "k12_district_registry.csv")
  file.copy(env$toy_he_registry_csv, "he_institution_registry.csv")

  expect_output(check_run_row_counts("app", baseline_dir = out, threshold = 0.5), "Sanity check passed")
  drift_out <- capture.output(flagged <- check_drift_step("app", today = "2026-11-09", out_csv = file.path(out, "drift_flagged.csv")))
  expect_false(any(grepl("Statewide feed", drift_out)))
  expect_true("Cedar Flats School District" %in% flagged$name)

  report <- file.path(out, "drift_report.md")
  capture.output(corr <- corroborate_drift_step(flagged_path = file.path(out, "drift_flagged.csv"),
                                                results_path = file.path(out, "drift_results.csv"), report_path = report,
                                                render = function(url) "Jobs and careers available here",
                                                today = "2026-11-09"))
  md <- paste(readLines(report), collapse = "\n")
  expect_false(grepl("Statewide feed|statewide feed|On NULL", md))
  expect_true(grepl("Cedar Flats School District", md))

  expect_output(check_pay_coverage_step("app", today = "2026-11-09", out_csv = file.path(out, "pay_cov.csv"), report_path = report), "Pay coverage:")
  expect_output(check_title_quality_step("app", today = "2026-11-09", out_dir = out, report_path = report), "Title lint:")
  expect_output(check_silent_sources_step("app", today = "2026-11-09", n_runs = 2, out_csv = file.path(out, "silent.csv"), report_path = report), "Silent sources:")
  cal <- suppressMessages(refresh_coverage_calendar("coverage_calendar.csv", "scrape_log.csv",
                                                    k12_entities = read_k12_registry()$District,
                                                    he_entities = read_he_registry()$Institution,
                                                    data_k12 = unique(r2$k12$District),
                                                    data_he = unique(r2$he$Institution)))
  expect_false("Feed" %in% cal$Segment)

  exp_out <- capture.output(exp_res <- run_expectations_step(file.path(env$toy_dir, "run_expectations.csv"),
                                                            run_date = as.Date("2026-11-09"),
                                                            out_csv = file.path(out, "run_exp.csv"),
                                                            report_path = report))
  expect_true(all(exp_res$Status == "pass"))
  expect_true(any(grepl("Run expectations", exp_out)))

  utils::write.csv(data.frame(
    District = c("Alder Creek School District", "Cedar Flats School District"),
    County = c("North County", "South County"),
    BA_Base = c(48000, 46000),
    Median_Household_Income = c(62000, 58000),
    Median_Gross_Rent = c(950, 900),
    Mining_Employment_Share = c(0.02, 0.04),
    Population_Change_Pct = c(0.03, -0.01),
    Child_Poverty_Rate = c(0.11, 0.14),
    stringsAsFactors = FALSE
  ), file.path("app", "salarymap2.csv"), row.names = FALSE)
  utils::write.csv(data.frame(
    Name = c("Alder Creek College", "Central Toyland College"),
    County = c("North County", "South County"),
    Median_Household_Income = c(62000, 58000),
    Median_Gross_Rent = c(950, 900),
    Mining_Employment_Share = c(0.02, 0.04),
    Population_Change_Pct = c(0.03, -0.01),
    stringsAsFactors = FALSE
  ), file.path("app", "salarymap.csv"), row.names = FALSE)
  cfg$salary_checks <- salary_checks(
    coverage = data.frame(name = "Base Pay", file = "salarymap2.csv", column = "BA_Base", stringsAsFactors = FALSE)
  )
  set_state_config(cfg)
  expect_output(salary_drift_step("app", report_path = report,
                                  previous = function(f) utils::read.csv(file.path("app", f), stringsAsFactors = FALSE)),
                "Salary source coverage and value plausibility look healthy")
  expect_output(check_census_step("app", report_path = report),
                "Census source coverage and value plausibility look healthy")

  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 200, url = req$url,
                    headers = list("Content-Type" = "text/html"),
                    body = charToRaw("<html><body>This job is no longer accepting applications</body></html>"))
  })
  ps <- suppressMessages(refresh_posting_status(
    k12_archive_dir = file.path(out, "Archivek12_Data"),
    he_archive_dir = file.path(out, "Archived_HE_Data"),
    status_path = file.path(out, "posting_status.csv"),
    extra_checks = NULL,
    run_date = as.Date("2026-11-09"),
    pause = 0
  ))
  expect_true(file.exists(file.path(out, "posting_status.csv")))
  expect_equal(names(ps), POSTING_STATUS_COLUMNS)

  withr::local_envvar(CENSUS_API_KEY = "")
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 200, url = req$url,
                    headers = list("Content-Type" = "application/json"),
                    body = charToRaw('{"results":[{"unitid":"990001","leaid":"9900001","year":2024}]}'))
  })
  canaries <- run_canaries(cfg)
  expect_length(canaries, 2)
  expect_true(all(vapply(canaries, `[[`, logical(1), "ok")))
})

test_that("what a new state still writes: the toy's own functions (shrinks as stages move into the package)", {
  toy_dir <- system.file("toystate", package = "edjobs")
  defined <- function(f) {
    e <- parse(f, keep.source = FALSE)
    unlist(lapply(e, function(x) if (is.call(x) && identical(x[[1]], as.name("<-")) && is.call(x[[3]]) &&
                                       identical(x[[3]][[1]], as.name("function"))) as.character(x[[2]])))
  }
  expect_setequal(c(defined(file.path(toy_dir, "state_config.R")), defined(file.path(toy_dir, "pipeline.R"))),
                  c("toy_k12_run", "toy_he_run"))
})

test_that("a state's own OEWS area rows come in through state_config()", {
  withr::defer(set_state_config(NULL))
  set_state_config(NULL)
  expect_error(oews_area_definitions("ZZ"), "No OEWS area definitions")
  areas <- system.file("toystate", "oews_areas.csv", package = "edjobs")
  set_state_config(state_config("Toyland", "99", "app", oews_areas = areas))
  expect_equal(oews_state_areas("ZZ")$code[1], "9900000")
  expect_equal(oews_area_for_county("North County", "ZZ"), "9900001")
  expect_true("MT" %in% oews_area_definitions()$state_abbr)                       # the package's own rows stay
  expect_error(state_config("Toyland", "99", "app", oews_areas = 3), "oews_areas")
})

test_that("scrape_k12() gives the toy's boards the rows its own per-row loop gives (gap 3 slice 2, 0.121.0)", {
  withr::defer(set_state_config(NULL))
  env <- toy_state_env()
  httr2::local_mocked_responses(toy_http(1))
  registry <- read_k12_registry(env$toy_registry_csv)
  out <- withr::local_tempdir(); withr::local_dir(out)
  boards <- registry[registry$Platform %in% c("AppliTrack", "SchoolSpring", "TedK12"), ]
  # The toy pipeline's loop (pipeline.R) for these rows.
  loop <- dplyr::bind_rows(lapply(seq_len(nrow(boards)), function(i) {
    row <- boards[i, ]
    call <- resolve_scraper_call(row$District)
    df <- suppressMessages(safe_scrape(row$District, function() run_scraper_call(call, NULL, envir = asNamespace("edjobs")),
                                       expected_cols = "title", log_path = "loop_log.csv"))
    k12_raw_rows(df, row)
  }))
  cfg <- current_state_config()
  cfg$k12 <- k12_config(platforms = list(applitrack = "AppliTrack", spring = "SchoolSpring", ted = "TedK12"),
                        expected_cols = list(AppliTrack = "title", SchoolSpring = "title", TedK12 = "title"),
                        after = list(TedK12 = function(df, row) { df$title <- df$title; df }),
                        extra_sources = list(extra = function(registry, scrape) data.frame(title = "Extra", District = "X")),
                        frame_order = c("spring", "applitrack", "ted", "extra"))
  frames <- suppressMessages(scrape_k12(cfg, registry, envir = asNamespace("edjobs")))
  expect_equal(names(frames), c("spring", "applitrack", "ted", "extra"))
  got <- dplyr::bind_rows(frames[c("applitrack", "spring", "ted")])
  expect_equal(names(got), K12_RAW_ROW_COLUMNS)
  key <- function(d) d[order(d$District, d$url, d$title), K12_RAW_ROW_COLUMNS]
  expect_equal(key(got), key(loop), ignore_attr = TRUE)
  expect_gt(nrow(got), 10)
  # platforms = NULL: one group per registry row in file order (named by the row), the old loop's order.
  cfg$k12 <- k12_config(expected_cols = list(AppliTrack = "title", SchoolSpring = "title", TedK12 = "title"))
  per_row <- suppressMessages(scrape_k12(cfg, boards, envir = asNamespace("edjobs")))
  expect_equal(names(per_row), boards$District)
  expect_equal(dplyr::bind_rows(per_row)[K12_RAW_ROW_COLUMNS], loop[K12_RAW_ROW_COLUMNS], ignore_attr = TRUE)
  # keep: a group keeps only its columns; an empty group still has them.
  cfg$k12 <- k12_config(platforms = list(none = "NoSuchPlatform", ted = "TedK12"), keep = list(TedK12 = c("title", "url")))
  f2 <- suppressMessages(scrape_k12(cfg, registry, envir = asNamespace("edjobs")))
  expect_equal(names(f2$ted), c("title", "url"))
  expect_equal(nrow(f2$none), 0)
})

test_that("k12_config() checks its arguments", {
  expect_error(k12_config(platforms = list("AppliTrack")), "named list")
  expect_error(k12_config(platforms = list(a = "X"), frame_order = "b"), "b")
  expect_error(state_config("Toyland", "99", "app", k12 = list()), "k12_config")
})
