#' Probe a school or district page before adopting it
#'
#' Fetches a page and reports what a person needs before writing a registry row: whether a bot gate answered (HTTP
#' 403, Fastly Client Challenge, Cloudflare), which job-board platforms (ATS) and site builders (CMS) the page shows,
#' its title, job-like text lines and job-like links, and, when the state repo has them, the fixture-capture and
#' scaffold commands. Moved from the states' identical `scripts/probe_district.R` (2026-12-09); the request uses the
#' package's usual user agent ([POSTING_STATUS_UA]), as that script did.
#'
#' `probe_page()` does the reading on a page already fetched, so it can be tested on saved pages.
#'
#' @param url The page.
#' @param timeout Seconds for the request.
#' @return `probe_district()`: the `probe_page()` result, invisibly, after printing the report. `probe_page()`: a list
#'   with `status`, `final_url`, `gate` (`""` when none), `platforms`, `parsed` (the body read as HTML), `page_title`, `snippets` (job-like text lines),
#'   `links` (a data frame of `text`, `href`), `slug` and `cms` (suggestions for the scaffold command).
#' @export
probe_district <- function(url, timeout = 20) {
  resp <- httr2::request(url) %>%
    httr2::req_user_agent(POSTING_STATUS_UA) %>%
    httr2::req_timeout(timeout) %>%
    httr2::req_error(is_error = function(resp) FALSE) %>%
    httr2::req_perform()
  p <- probe_page(httr2::resp_body_string(resp), httr2::resp_status(resp), httr2::resp_url(resp))
  cat(format_probe(p, url), sep = "\n")
  invisible(p)
}

PROBE_JOB_REGEX <- paste0("(teacher|para|aide|substitute|driver|coach|custodian|clerk|superintendent|principal|",
                          "special education|certified|classified|vacancy|position|opening|employment|elementary|",
                          "middle|high school)")
PROBE_STOP_WORDS <- c("apply online", "click here", "job opportunities", "employment opportunities", "back to top",
                      "home", "calendar", "staff directory", "menu", "search", "district office", "mission statement",
                      "board of trustees")

#' @rdname probe_district
#' @param body The page's HTML, as text.
#' @param status Its HTTP status.
#' @param final_url Its URL after redirects.
#' @export
probe_page <- function(body, status = 200L, final_url = "") {
  gate <- if (status == 403) "HTTP 403 Forbidden"
    else if (grepl("Fastly Client Challenge|_fs-ch-", body, ignore.case = TRUE)) "Apptegy Fastly Client Challenge JS bot-gate"
    else if (grepl("cf-browser-verification|challenge-platform|Cloudflare", body, ignore.case = TRUE) && status >= 400) "Cloudflare Challenge"
    else ""
  has <- function(p) grepl(p, body, ignore.case = TRUE)
  platforms <- character(0)
  slug_m <- regmatches(body, regexec("applitrack\\.com/([A-Za-z0-9_-]+)/onlineapp", body, ignore.case = TRUE))[[1]]
  if (length(slug_m)) platforms <- c(platforms, sprintf("AppliTrack (ATS slug: %s)", slug_m[2]))
  checks <- c("([A-Za-z0-9-]+)\\.schoolspring\\.com" = "SchoolSpring (ATS)", "tedk12\\.com" = "TedK12 (ATS)",
              "tylerportico\\.com" = "TylerPortico (ATS)", "redroverk12\\.com" = "RedRoverK12 (ATS)",
              "edliocdn|uREC_ID=|/apps/pages/|\\bedlio\\b" = "Edlio (CMS)")
  for (p in names(checks)) if (has(p)) platforms <- c(platforms, checks[[p]])
  if (has("sites\\.google\\.com") || grepl("sites\\.google\\.com", final_url)) platforms <- c(platforms, "Google Sites (CMS)")
  checks <- c("weebly\\.com|wsite-" = "Weebly (CMS)", "apptegy\\.net|thrillshare|5il\\.co|aptg\\.co" = "Apptegy (CMS)",
              "wp-content|wp-json|divi" = "WordPress / Divi (CMS)", "schoolblocks" = "SchoolBlocks (CMS)",
              "gabbart" = "Gabbart (CMS)")
  for (p in names(checks)) if (has(p)) platforms <- c(platforms, checks[[p]])
  if (!length(platforms)) platforms <- "Custom / Unidentified HTML"

  out <- list(status = status, final_url = final_url, gate = gate, platforms = platforms, parsed = FALSE,
              page_title = NA_character_,
              snippets = character(0), links = data.frame(text = character(0), href = character(0)),
              slug = NA_character_, cms = NA_character_)
  doc <- tryCatch(xml2::read_html(body), error = function(e) NULL)
  if (is.null(doc)) return(out)
  out$parsed <- TRUE
  out$page_title <- rvest::html_text2(xml2::xml_find_first(doc, "//title"))

  texts <- trimws(rvest::html_text2(xml2::xml_find_all(doc, "//h1 | //h2 | //h3 | //h4 | //h5 | //li | //td | //p")))
  lines <- trimws(unlist(strsplit(texts[nzchar(texts)], "[\r\n]+")))
  keep <- nchar(lines) >= 4 & nchar(lines) <= 120 & grepl(PROBE_JOB_REGEX, lines, ignore.case = TRUE) &
    !tolower(lines) %in% PROBE_STOP_WORDS & !startsWith(tolower(lines), "http")
  out$snippets <- unique(lines[keep])

  a <- xml2::xml_find_all(doc, "//a[@href]")
  links <- data.frame(text = trimws(rvest::html_text2(a)), href = trimws(xml2::xml_attr(a, "href")), stringsAsFactors = FALSE)
  links <- links[nzchar(links$href), , drop = FALSE]
  job <- grepl(PROBE_JOB_REGEX, links$text, ignore.case = TRUE) |
    grepl("job|employ|career|opening|vacanc|application", links$href, ignore.case = TRUE) |
    grepl("\\.pdf$", links$href, ignore.case = TRUE)
  out$links <- unique(links[job, , drop = FALSE])
  rownames(out$links) <- NULL

  if (!nzchar(gate)) {
    domain <- sub("^www\\.", "", tolower(sub("^https?://([^/:?#]+).*$", "\\1", final_url)))
    out$slug <- tolower(gsub("[^a-zA-Z0-9]", "", strsplit(domain, "\\.")[[1]][1]))
    cms <- c(weebly = "weebly", "wordpress|divi" = "wordpress", edlio = "edlio", "google sites" = "google_sites",
             finalsite = "finalsite")
    hit <- vapply(names(cms), function(p) any(grepl(p, platforms, ignore.case = TRUE)), logical(1))
    out$cms <- if (any(hit)) cms[[which(hit)[1]]] else "generic"
  }
  out
}

# The printed report (the old script's layout). The scaffold commands are shown only where the state repo has the
# scripts (run from its root).
format_probe <- function(p, url = p$final_url, repo_root = ".") {
  out <- c(sprintf("=== Probing Target: %s ===", url), sprintf("HTTP Status: %d", as.integer(p$status)),
           sprintf("Final URL:   %s", p$final_url))
  if (nzchar(p$gate)) out <- c(out, sprintf("[WARNING] Bot-gate detected: %s!", p$gate),
    "  -> Static httr2 scraping will NOT work. Requires chromote headless session or dynamic bypass.", "")
  out <- c(out, sprintf("Detected Platform: %s", paste(p$platforms, collapse = ", ")), "")
  if (!isTRUE(p$parsed)) return(c(out, "[WARNING] Could not parse body as valid HTML XML document."))
  out <- c(out, sprintf("Page Title: %s", p$page_title), "", "--- Candidate Positions / Text Snippets (Top 15) ---")
  s <- utils::head(p$snippets, 15)
  out <- c(out, if (length(s)) sprintf("  [%02d] %s", seq_along(s), s) else "  (No direct job-like text found in static HTML)", "")
  l <- utils::head(p$links, 10)
  out <- c(out, "--- Relevant Links / Documents (Top 10) ---",
           if (nrow(l)) sprintf("  [%02d] %s -> %s", seq_len(nrow(l)), l$text, l$href) else "  (No direct job links found)")
  if (!nzchar(p$gate)) {
    cmds <- character(0)
    if (file.exists(file.path(repo_root, "scripts", "capture_fixture.R"))) cmds <- c(cmds, "Capture fixture:",
      sprintf("  Rscript scripts/capture_fixture.R --url \"%s\" --slug \"%s\"", p$final_url, p$slug), "")
    if (file.exists(file.path(repo_root, "scripts", "scaffold_district.R"))) cmds <- c(cmds, "Scaffold district:",
      sprintf(paste0("  Rscript scripts/scaffold_district.R --district \"<Name>\" --city \"<City>\" --county \"<County>\" ",
                     "--lat <lat> --lon <lon> --url \"%s\" --slug \"%s\" --cms \"%s\""), p$final_url, p$slug, p$cms))
    if (length(cmds)) out <- c(out, "", "--- Suggested Tool Commands ---", cmds)
  }
  c(out, "", "=== Probe Complete ===")
}
