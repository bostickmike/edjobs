test_that("offline, edjobs_request() fails before counting, with a 'Not requested' message", {
  withr::local_envvar(EDJOBS_OFFLINE = "true")
  before <- .request_state$counts
  err <- tryCatch(edjobs_request("https://morgansd.org/substitutes"), error = function(e) e)
  expect_s3_class(err, "edjobs_offline")
  expect_match(conditionMessage(err), "^Not requested: offline")
  expect_equal(.request_state$counts, before)
  withr::local_envvar(EDJOBS_OFFLINE = "")
  expect_s3_class(edjobs_request("https://morgansd.org/substitutes"), "httr2_request")
})

test_that("a replay takes saved results from the replayed run's date, not today's", {
  dir <- withr::local_tempdir()
  withr::local_envvar(EDJOBS_SCRAPE_CACHE = dir, EDJOBS_SCRAPE_REUSE = "true", EDJOBS_SCRAPE_REPLAY_DATE = "")
  scrape_cache_put("sources", "Morgan School District", data.frame(Title = "Aide"), today = as.Date("2026-12-12"))
  expect_null(scrape_cache_get("sources", "Morgan School District", today = as.Date("2026-12-15")))
  withr::local_envvar(EDJOBS_SCRAPE_REPLAY_DATE = "2026-12-12")
  expect_equal(scrape_cache_get("sources", "Morgan School District", today = as.Date("2026-12-15"))$value$Title, "Aide")
  expect_equal(saved_results_date(dir), "2026-12-12")
})

test_that("rehearsal_replay_env() copies a folder and reads its date; 'none' replays nothing", {
  src <- withr::local_tempdir()
  withr::local_envvar(EDJOBS_SCRAPE_CACHE = src)
  scrape_cache_put("sources", "A", data.frame(x = 1), today = as.Date("2026-12-09"))
  scrape_cache_put("sources", "B", data.frame(x = 2), today = as.Date("2026-12-09"))
  dest <- file.path(withr::local_tempdir(), "copy")
  env <- rehearsal_replay_env(".", src, dest)
  expect_equal(env[["EDJOBS_SCRAPE_REPLAY_DATE"]], "2026-12-09")
  expect_equal(env[["EDJOBS_SCRAPE_REUSE"]], "true")
  expect_length(list.files(env[["EDJOBS_SCRAPE_CACHE"]], pattern = "[.]rds$", recursive = TRUE), 2)
  expect_length(rehearsal_replay_env(".", "none", dest), 0)
  expect_error(rehearsal_replay_env(".", file.path(dest, "missing"), dest), "no folder")
  empty <- withr::local_tempdir()
  expect_error(rehearsal_replay_env(".", empty, file.path(withr::local_tempdir(), "c")), "no saved results")
})

test_that("the offline environment turns on edjobs_offline() and keeps loopback reachable", {
  env <- rehearsal_offline_env()
  expect_equal(env[["EDJOBS_OFFLINE"]], "true")
  expect_true(all(env[c("http_proxy", "https_proxy", "HTTPS_PROXY", "ALL_PROXY")] == "http://127.0.0.1:9"))
  expect_match(env[["no_proxy"]], "localhost")
  expect_true(any(grepl("^--proxy-server=http://127[.]0[.]0[.]1:9$", edjobs_offline_chrome_args())))
})

test_that("rehearsal_offline_sources() lists the sources that failed offline", {
  log <- withr::local_tempfile(fileext = ".csv")
  write.csv(data.frame(timestamp = "t", source = c("A", "B", "C"), status = c("ok", "error", "error"),
                       n_rows = c(3, 0, 0),
                       error_message = c(NA, "Not requested: offline (EDJOBS_OFFLINE, a zero-request rehearsal): x.org",
                                         "HTTP 500")), log, row.names = FALSE)
  expect_equal(rehearsal_offline_sources(log), "B")
  expect_equal(rehearsal_offline_sources(file.path(tempdir(), "none.csv")), character(0))
})

test_that("the steps an offline rehearsal skips are weekly-run.yml steps the rehearsal runs", {
  expect_true(all(REHEARSAL_LIVE_ONLY_STEPS %in% rehearsal_steps()$name))
})

test_that("offline, suites run without EDJOBS_OFFLINE, other steps with it, and only the render replays", {
  env <- c(EDJOBS_SCRAPE_CACHE = "/tmp/c", EDJOBS_SCRAPE_REUSE = "true", EDJOBS_SCRAPE_REPLAY_DATE = "2026-12-12")
  suite <- rehearsal_step_command("Run test suite (abort before touching real data if red)", "rehearsal_suite",
                                  "Rscript run_tests.R", replay_env = env)
  expect_equal(suite, "Rscript run_tests.R")
  render <- rehearsal_step_command("Run the scrape pipeline", "Rscript render.R", "x", replay_env = env)
  expect_match(render, "export EDJOBS_SCRAPE_CACHE='/tmp/c'", fixed = TRUE)
  expect_match(render, "export EDJOBS_SCRAPE_REPLAY_DATE='2026-12-12'", fixed = TRUE)
  expect_match(render, "export EDJOBS_OFFLINE='true'\nRscript render[.]R$")
  check <- rehearsal_step_command("Sanity-check the new data before committing anything", "Rscript s.R", "x",
                                  replay_env = env)
  expect_equal(check, "export EDJOBS_OFFLINE='true'\nRscript s.R")
  expect_equal(rehearsal_step_command("Run the scrape pipeline", "Rscript render.R", "x", live = TRUE, replay_env = env),
               "Rscript render.R")
})

test_that("every step's offline command is valid bash, loops and if-blocks included", {
  skip_if(!nzchar(Sys.which("bash")))
  env <- c(EDJOBS_SCRAPE_CACHE = "/tmp/c d", EDJOBS_SCRAPE_REUSE = "true", EDJOBS_SCRAPE_REPLAY_DATE = "2026-12-12")
  st <- rehearsal_steps()
  for (i in seq_len(nrow(st))) {
    cmd <- rehearsal_step_command(st$name[i], st$command[i], "Rscript run_tests.R", replay_env = env)
    f <- withr::local_tempfile(fileext = ".sh")
    writeLines(c("set -eo pipefail", sprintf("{ %s\n} 2>&1 | cat", cmd)), f)
    expect_equal(system2("bash", c("-n", f), stdout = FALSE, stderr = FALSE), 0L, info = st$name[i])
  }
})
