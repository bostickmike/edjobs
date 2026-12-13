test_that("empty_df returns zero rows with the requested columns", {
  d <- empty_df(c("Title", "Location", "Link"))
  expect_equal(nrow(d), 0)
  expect_equal(names(d), c("Title", "Location", "Link"))
})

test_that("log_scrape_result creates a log with a header, then appends without repeating it", {
  log_path <- withr::local_tempfile(fileext = ".csv")

  log_scrape_result("Test Source", status = "ok", n_rows = 5, log_path = log_path)
  first <- read.csv(log_path)
  expect_equal(nrow(first), 1)
  expect_equal(first$source, "Test Source")
  expect_equal(first$status, "ok")
  expect_equal(first$n_rows, 5)

  log_scrape_result("Test Source", status = "error", n_rows = 0,
                     error_message = "boom", log_path = log_path)
  second <- read.csv(log_path)
  expect_equal(nrow(second), 2)
  expect_equal(second$status, c("ok", "error"))
  expect_equal(second$error_message[2], "boom")
})

test_that("safe_scrape returns the real result and logs 'ok' on success", {
  log_path <- withr::local_tempfile(fileext = ".csv")
  fake_scrape <- function() data.frame(Title = c("A", "B"), Location = c("X", "Y"))

  result <- safe_scrape("Fake College", fake_scrape, c("Title", "Location"), log_path = log_path)

  expect_equal(nrow(result), 2)
  expect_equal(result$Title, c("A", "B"))

  log <- read.csv(log_path)
  expect_equal(log$status, "ok")
  expect_equal(log$n_rows, 2)
})

test_that("safe_scrape degrades to an empty frame and logs 'error' when the scrape throws", {
  log_path <- withr::local_tempfile(fileext = ".csv")
  fake_scrape <- function() stop("selector not found")

  expect_message(
    result <- safe_scrape("Fake College", fake_scrape, c("Title", "Location"), log_path = log_path),
    "Fake College failed"
  )

  expect_equal(nrow(result), 0)
  expect_equal(names(result), c("Title", "Location"))

  log <- read.csv(log_path)
  expect_equal(log$status, "error")
  expect_equal(log$n_rows, 0)
  expect_equal(log$error_message, "selector not found")
})

test_that("safe_scrape logs 'empty' (not 'error') when the scrape succeeds with zero rows", {
  # This is the failure mode that matters most: a silently broken selector
  # returns 0 rows without throwing, and previously looked identical to a
  # genuinely empty week. It must be distinguishable in the log from both
  # a normal success and a hard error.
  log_path <- withr::local_tempfile(fileext = ".csv")
  fake_scrape <- function() data.frame(Title = character(0), Location = character(0))

  result <- safe_scrape("Fake College", fake_scrape, c("Title", "Location"), log_path = log_path)

  expect_equal(nrow(result), 0)
  log <- read.csv(log_path)
  expect_equal(log$status, "empty")
})

test_that("safe_scrape handles a scrape_fn that returns NULL the same as empty", {
  log_path <- withr::local_tempfile(fileext = ".csv")
  fake_scrape <- function() NULL

  result <- safe_scrape("Fake College", fake_scrape, c("Title", "Location"), log_path = log_path)

  expect_equal(nrow(result), 0)
  log <- read.csv(log_path)
  expect_equal(log$status, "empty")
})

# httr2's default req_retry() retries only 429/503. (The retry loop itself
# isn't exercised here: httr2 1.0.0 returns mocked responses before its
# retry loop runs, so a mock can't simulate "520, then 200".)
test_that("is_transient_gateway_error retries rate limits and gateway/Cloudflare 5xx, not real failures", {
  status_is_transient <- function(code) is_transient_gateway_error(httr2::response(status_code = code))
  for (code in c(429, 502, 503, 504, 520, 521, 522, 523, 524)) {
    expect_true(status_is_transient(code), info = code)
  }
  for (code in c(200, 403, 404, 500)) {
    expect_false(status_is_transient(code), info = code)
  }
})

test_that("fetch_json_paginated handles JSON nulls and heterogeneous fields across pages", {
  page1 <- '{"count": 3, "next": "https://api.example.com/p2", "results": [{"id": 1, "val": null}, {"id": 2, "val": "abc"}]}'
  page2 <- '{"count": 3, "next": null, "results": [{"id": 3, "val": "def", "extra": 42}]}'

  httr2::local_mocked_responses(list(
    httr2::response(200, headers = list("Content-Type" = "application/json"), body = charToRaw(page1)),
    httr2::response(200, headers = list("Content-Type" = "application/json"), body = charToRaw(page2))
  ))

  res <- fetch_json_paginated("https://api.example.com/p1")
  expect_equal(nrow(res), 3)
  expect_equal(res$id, c(1, 2, 3))
  expect_true(is.na(res$val[1]))
  expect_equal(res$val[2], "abc")
  expect_true(is.na(res$extra[1]))
  expect_equal(res$extra[3], 42)
})

test_that("fetch_json_paginated handles empty results and respects max_pages", {
  empty_page <- '{"count": 0, "next": null, "results": []}'
  httr2::local_mocked_responses(list(
    httr2::response(200, headers = list("Content-Type" = "application/json"), body = charToRaw(empty_page))
  ))
  res_empty <- fetch_json_paginated("https://api.example.com/empty")
  expect_equal(nrow(res_empty), 0)
  expect_true(is.data.frame(res_empty))

  page1 <- '{"count": 10, "next": "https://api.example.com/p2", "results": [{"id": 1}]}'
  httr2::local_mocked_responses(list(
    httr2::response(200, headers = list("Content-Type" = "application/json"), body = charToRaw(page1))
  ))
  res_limited <- fetch_json_paginated("https://api.example.com/p1", max_pages = 1)
  expect_equal(nrow(res_limited), 1)
})

test_that("safe_scrape logs a scraper that returns something other than a data frame (2026-11-17 review)", {
  log <- withr::local_tempfile(fileext = ".csv")
  out <- suppressMessages(safe_scrape("Odd source", function() c("a", "b"), c("Title", "Link"), log_path = log))
  expect_equal(names(out), c("Title", "Link"))
  expect_equal(nrow(out), 0)
  l <- read.csv(log)
  expect_equal(l$status, "error")
  expect_match(l$error_message, "not a data frame")
})

test_that("perform_with_retry retries over HTTP/1.1 when libcurl raises an HTTP/2 framing error", {
  seen_versions <- list()
  testthat::local_mocked_bindings(
    req_perform = function(req, path = NULL) {
      seen_versions[length(seen_versions) + 1] <<- list(req$options$http_version)
      if (length(seen_versions) == 1) {
        err <- simpleError("Stream error in the HTTP/2 framing layer")
        stop(structure(list(message = "Failed to perform HTTP request.", parent = err),
                       class = c("httr2_failure", "error", "condition")))
      }
      httr2::response(200)
    },
    .package = "httr2"
  )
  resp <- perform_with_retry(httr2::request("https://example.org"))
  expect_equal(httr2::resp_status(resp), 200)
  expect_null(seen_versions[[1]])
  expect_equal(seen_versions[[2]], 2L)
})

test_that("perform_with_retry gives each attempt a timeout unless the request has its own", {
  seen <- list()
  testthat::local_mocked_bindings(
    req_perform = function(req, path = NULL) {
      seen[length(seen) + 1] <<- list(req$options$timeout_ms)
      httr2::response(200)
    },
    .package = "httr2"
  )
  perform_with_retry(httr2::request("https://example.org"))
  perform_with_retry(httr2::req_timeout(httr2::request("https://example.org"), 30))
  perform_with_retry(httr2::request("https://example.org"), timeout = NULL)
  expect_equal(seen[[1]], PERFORM_TIMEOUT_SECS * 1000)
  expect_equal(seen[[2]], 30000)
  expect_null(seen[[3]])
})

test_that("a server that stops answering fails the attempt at the timeout instead of holding the update", {
  skip_on_cran()
  skip_if_not(nzchar(Sys.which("python3")), "python3 for a local server that never answers")
  # Accepts connections and never answers; binds a free port, writes it to a file, exits after 30 s.
  port_file <- tempfile()
  code <- paste(
    "import socket,time,sys", "s=socket.socket(); s.bind(('127.0.0.1',0)); s.listen(5); s.settimeout(1)",
    "open(sys.argv[1],'w').write(str(s.getsockname()[1])); c=[]; t=time.time()",
    "while time.time()-t<30:", "    try: c.append(s.accept()[0])", "    except socket.timeout: pass", sep = "\n")
  system2("python3", c("-c", shQuote(code), shQuote(port_file)), wait = FALSE)
  for (i in 1:50) if (file.exists(port_file) && length(readLines(port_file, warn = FALSE))) break else Sys.sleep(0.1)
  skip_if_not(file.exists(port_file), "local server did not start")
  url <- sprintf("http://127.0.0.1:%s/", readLines(port_file, warn = FALSE))
  t0 <- Sys.time()
  expect_error(perform_with_retry(httr2::request(url), max_tries = 2, timeout = 1), "Timeout|timed out")
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 15)
})
