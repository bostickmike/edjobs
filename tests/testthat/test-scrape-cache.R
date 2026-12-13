local_scrape_cache <- function(reuse = FALSE, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(EDJOBS_SCRAPE_CACHE = dir, EDJOBS_SCRAPE_REUSE = if (reuse) "true" else "", .local_envir = env)
  dir
}

test_that("without a saved-results folder nothing is saved or reused", {
  withr::local_envvar(EDJOBS_SCRAPE_CACHE = "", EDJOBS_SCRAPE_REUSE = "true")
  expect_false(scrape_cache_put("sources", "A", data.frame(x = 1)))
  expect_null(scrape_cache_get("sources", "A"))
})

test_that("a saved result is reused only with EDJOBS_SCRAPE_REUSE, only the same day, only for its key", {
  dir <- local_scrape_cache(reuse = FALSE)
  scrape_cache_put("sources", "Morgan School District", data.frame(Title = "Aide"), today = as.Date("2026-12-12"))
  expect_null(scrape_cache_get("sources", "Morgan School District", today = as.Date("2026-12-12")))
  withr::local_envvar(EDJOBS_SCRAPE_REUSE = "TRUE")
  expect_equal(scrape_cache_get("sources", "Morgan School District", today = as.Date("2026-12-12"))$value$Title, "Aide")
  expect_null(scrape_cache_get("sources", "Morgan School District", today = as.Date("2026-12-13")))
  expect_null(scrape_cache_get("sources", "Murray School District", today = as.Date("2026-12-12")))
  expect_length(list.files(dir, recursive = TRUE, pattern = "[.]tmp"), 0)
})

test_that("an unreadable saved file is treated as not saved", {
  dir <- local_scrape_cache(reuse = TRUE)
  path <- scrape_cache_path("sources", "A")
  dir.create(dirname(path), recursive = TRUE)
  writeLines("not an rds", path)
  expect_null(scrape_cache_get("sources", "A"))
})

test_that("safe_scrape saves ok and empty results, and a re-run reuses them without calling the scraper", {
  local_scrape_cache(reuse = FALSE)
  log1 <- withr::local_tempfile(fileext = ".csv")
  cols <- c("Title", "Link")
  safe_scrape("Ok board", function() data.frame(Title = "Teacher", Link = "u"), cols, log_path = log1)
  safe_scrape("Empty board", function() data.frame(Title = character(0), Link = character(0)), cols, log_path = log1)
  safe_scrape("Broken board", function() stop("HTTP 500"), cols, log_path = log1)

  withr::local_envvar(EDJOBS_SCRAPE_REUSE = "true")
  log2 <- withr::local_tempfile(fileext = ".csv")
  calls <- character(0)
  fn <- function(name, value) function() { calls <<- c(calls, name); value }
  ok <- safe_scrape("Ok board", fn("ok", data.frame(Title = "Other", Link = "v")), cols, log_path = log2)
  empty <- safe_scrape("Empty board", fn("empty", data.frame(Title = "Other", Link = "v")), cols, log_path = log2)
  broken <- safe_scrape("Broken board", fn("broken", data.frame(Title = "Back", Link = "w")), cols, log_path = log2)

  expect_equal(calls, "broken")
  expect_equal(ok$Title, "Teacher")
  expect_equal(nrow(empty), 0)
  expect_named(empty, cols)
  expect_equal(broken$Title, "Back")
  l <- read.csv(log2)
  expect_equal(l$status, c("ok", "empty", "ok"))
  expect_equal(l$n_rows, c(1, 0, 1))
})

test_that("check_posting_pages reuses saved statuses and checks failed pages again", {
  local_scrape_cache(reuse = FALSE)
  urls <- c("https://jobs.example.org/a", "https://jobs.example.org/b")
  first <- function(u, platform, session) if (grepl("/b$", u)) stop("timeout") else "page text"
  local_mocked_bindings(
    posting_status_check_url = function(u) u,
    posting_status_platform = function(u) rep("tedk12", length(u)),
    parse_posting_status = function(platform, text, checked_on) data.frame(Status = "open", Signal = "job page",
                                                                         Stated_Close_Date = NA_character_)
  )
  d <- as.Date("2026-12-12")
  r1 <- check_posting_pages(urls, checked_on = d, pause = 0, fetch = first, max_host_failures = Inf)
  expect_equal(r1$Status, c("open", "unknown"))

  withr::local_envvar(EDJOBS_SCRAPE_REUSE = "true")
  fetched <- character(0)
  second <- function(u, platform, session) { fetched <<- c(fetched, u); "page text" }
  r2 <- check_posting_pages(urls, checked_on = d, pause = 0, fetch = second, max_host_failures = Inf)
  expect_equal(fetched, urls[2])
  expect_equal(r2$Status, c("open", "open"))
  expect_equal(r2$Check_URL, urls)
})

test_that("refresh_schoolspring_endings writes today's saved table instead of looking postings up again", {
  local_scrape_cache(reuse = FALSE)
  path <- withr::local_tempfile(fileext = ".csv")
  table1 <- SCHOOLSPRING_ENDINGS_EMPTY
  table1[1, ] <- c("1", "D", "Aide", "2026-11-01", "2026-11-01", "2026-12-09", "filled", "2026-12-12", "2026-12-12")
  looked <- 0L
  local_mocked_bindings(
    schoolspring_sightings = function(...) data.frame(),
    update_schoolspring_endings = function(...) { looked <<- looked + 1L; table1 }
  )
  refresh_schoolspring_endings(tempdir(), path, today = as.Date("2026-12-12"))
  unlink(path)
  withr::local_envvar(EDJOBS_SCRAPE_REUSE = "true")
  out <- refresh_schoolspring_endings(tempdir(), path, today = as.Date("2026-12-12"))
  expect_equal(looked, 1L)
  expect_equal(read.csv(path, colClasses = "character")$Job_Status, "filled")
  expect_equal(out$job_id, "1")
})
