#' One-command repro for a single scraper
#'
#' For a source named as the drift check names it (a registry district or institution, or a written-out call):
#' prints which scraper it resolves to ([resolve_scraper_call()]), its fixtures, runs the fixture tests of its
#' `fetch_*` / `parse_*` functions, then runs it against the live site ([run_scraper_call()], the PR live check's path,
#' so "works here" means "works there") and prints what it found. For an innerText-based chromote scraper it also
#' saves the rendered page text in the form a fixture takes. Written for the auto-fix agents. Merged from MT's and WY's
#' `scripts/repro_scraper.R` (2026-12-09), which now call it after sourcing the state's scraper files.
#'
#' @param source_name The source.
#' @param save_text Where to save the rendered page text. Default: `/tmp/<fetch_fn>_live.txt`.
#' @param test_dir The state's tests.
#' @section Fixture tests: those whose description names the scraper's `fetch_*` function, its `parse_*` twin or
#'   its own parser, or any `fetch_`/`parse_` function of the same stem.
#' @return The live result (or the error), invisibly.
#' @export
repro_scraper <- function(source_name, save_text = NULL, test_dir = "tests/testthat") {
  call <- resolve_scraper_call(source_name)
  if (is.null(call)) stop("No single-source scraper for '", source_name, "' (see edjobs::default_scraper_specs() and ",
                          "the scraper specs and scraper_sources in state_config.R)")
  evidence <- gather_autofix_evidence(call, source_name, NA_character_)
  live_url <- unname(build_source_url_lookup()[source_name])
  if (length(live_url) != 1 || !nzchar(live_url)) live_url <- NA_character_

  cat("== ", source_name, " ==\n", sep = "")
  cat("Platform:     ", call$platform, if (!is.null(call$where)) paste0("(from ", call$where, ")"), "\n")
  cat("Entry point:  ", describe_scraper_call(call), "\n")
  cat("fetch_* fn:   ", evidence$fetch_fn, "\n")
  cat("Parses:       ", if (evidence$inner_text) "document.body.innerText (text fixtures)" else "raw HTML / API response", "\n")
  cat("Live URL:     ", if (is.na(live_url)) "(none on file)" else live_url, "\n")
  cat("Fixtures:     ", if (length(evidence$fixtures)) paste(evidence$fixtures, collapse = ", ") else "(none found)", "\n")
  others <- setdiff(evidence$platform_fixtures, evidence$fixtures)
  if (length(others)) cat("Same parser:  ", paste(others, collapse = ", "), "\n")
  cat("\n")

  # ---- fixture tests: those naming the fetch_* function or its parse_* twin ----
  fns <- unique(c(evidence$fetch_fn, call$fn, sub("^fetch_", "parse_", c(evidence$fetch_fn, call$fn)), call$parse_fn))
  fns <- fns[!is.na(fns) & nzchar(fns)]
  # ... or any fetch_/parse_ function of the same stem (fetch_niobrara_postings: parse_niobrara_page).
  stem_pattern <- sprintf("(fetch|parse)_%s_", sub("^fetch_(.*?)_(postings|atom|jobs)$", "\\1", call$fn))
  for (f in list.files(test_dir, pattern = "^test-.*[.]R$", full.names = TRUE)) {
    lines <- readLines(f, warn = FALSE)
    descs <- sub('^\\s*test_that\\("(.*?)",.*$', "\\1", grep("^\\s*test_that\\(", lines, value = TRUE), perl = TRUE)
    descs <- descs[vapply(descs, function(d) any(vapply(fns, grepl, logical(1), x = d, fixed = TRUE)), logical(1)) |
                     grepl(stem_pattern, descs)]
    for (d in descs) {
      cat("-- test:", basename(f), "::", d, "\n")
      testthat::test_file(f, desc = d, reporter = "summary")
    }
  }

  # ---- live run ----
  # The Copilot agent's firewall intercepts TLS; headless Chrome rejects its certificate unless told not to.
  # Sandbox-only -- never in a scraper.
  in_copilot_sandbox <- identical(Sys.getenv("COPILOT_AGENT_FIREWALL_ENABLED"), "true")
  if (call$session && in_copilot_sandbox) {
    chromote::set_chrome_args(c(chromote::get_chrome_args(), "--ignore-certificate-errors"))
  }
  cat("\n-- live run of", describe_scraper_call(call), "\n")
  result <- tryCatch(run_scraper_call(call, session_factory = function() chromote::ChromoteSession$new()),
                     error = function(e) e)
  if (inherits(result, "condition")) {
    cat("ERRORED:", conditionMessage(result), "\n")
  } else {
    titles <- scraper_titles(result)
    cat(length(titles), "posting(s):\n")
    if (length(titles)) cat(paste0("  - ", titles), sep = "\n")
  }

  if (call$session && evidence$inner_text && !is.na(live_url)) {
    if (is.null(save_text)) save_text <- file.path("/tmp", paste0(if (is.na(evidence$fetch_fn)) call$fn else evidence$fetch_fn, "_live.txt"))
    s <- chromote::ChromoteSession$new()
    text <- tryCatch({
      s$Page$navigate(live_url, wait_ = TRUE)
      s$Page$loadEventFired(wait_ = TRUE, timeout_ = 30)
      Sys.sleep(2.5)
      s$Runtime$evaluate("document.body.innerText")$result$value
    }, error = function(e) NA_character_, finally = tryCatch(s$close(), error = function(e) NULL))
    if (length(text) == 1 && !is.na(text)) {
      writeLines(text, save_text, useBytes = TRUE)
      cat("\nRendered page text (", nchar(text), " chars) saved to ", save_text, "\n", sep = "")
    } else {
      cat("\nCouldn't render the page for its text.\n")
    }
    if (in_copilot_sandbox) {
      cat("NOTE: you're behind the Copilot firewall. If this render shows fewer postings than the issue's",
          "'Full page text captured in CI', trust the CI capture: a blocked asset host, not the site, is",
          "the likelier cause. Don't change how the scraper fetches the page to work around it.\n", sep = "\n")
    }
  }
  invisible(result)
}
