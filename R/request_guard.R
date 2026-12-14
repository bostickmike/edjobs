# How edjobs identifies itself and counts its requests (2026-12-11).
#
# Reading must not push the job-board vendors many employers share (Frontline, PowerSchool, Workday, Finalsite) into
# tightening access for everyone: no bursts, limits per site and vendor. Step 1 (here): every request edjobs builds goes through edjobs_request(), which sends an honest User-Agent and
# counts the request by host and vendor, so an update can say how many requests each vendor got. The pace limits come
# next, set from those counts (a blanket per-host pause could push the weekly render past its time limit: one host
# serves many boards, e.g. www.applitrack.com). Step 2 (0.198.0): request_gap(), a 0.5 s floor per vendor, and posting
# pages read once (carry_posting_pages(), R/posting_records.R) for the readers that sent the most requests.
#
# Step 3 (also here, edjobs 0.193.0): a vendor (or a host no vendor owns) that answers HTTP 403 or 429 is not asked
# again for the rest of the R process, i.e. the update's render, the presence check or the drift check. Measured on
# every update to 2026-12-11 (MT 19, WY 9, UT 5): each 403/429 came from a host serving one board, so the stop would
# have cost no other board's postings; the one multi-board case is Workday (BYU's 429 on 12-09, from a burst on the
# Mac), where Ensign College's board would have been skipped too that day. A board skipped this way fails with a
# "Not requested" error (a gap in its coverage, not a blocked badge: it didn't refuse anything itself).
#
# The User-Agent: the fixed "Chrome 120 on Mac" string the plain-HTTP readers sent before is what bot detection looks
# for (a curl connection claiming to be Chrome). Measured 2026-12-11 on GitHub Actions: all 130 boards read that way
# (MT 90, WY 9, UT 31, TedK12 included) gave the same postings to this one (the workspace's
# claude-notes/2026-12-11_ua-measure/README.md).

#' The User-Agent every edjobs request sends
#'
#' The standard crawler form (`Mozilla/5.0 (compatible; <name>/<version>; +<url>)`): it names the reader, its version
#' and where to read about it, so a site owner can reach the project rather than only block it.
#' @return One string.
#' @export
edjobs_user_agent <- function() {
  sprintf("Mozilla/5.0 (compatible; edjobs/%s; +https://github.com/bostickmike/edjobs)", utils::packageVersion("edjobs"))
}

#' Job-board vendors by host suffix
#'
#' A host ending in one of these is counted under the vendor: one vendor serves many employers' boards from its own
#' hosts, and a vendor that tightens access does so for all of them. Other hosts count under their own name.
#' @export
REQUEST_VENDORS <- c(
  "applitrack.com" = "Frontline (AppliTrack)", "schoolspring.com" = "PowerSchool (SchoolSpring)",
  "tedk12.com" = "PowerSchool (TedK12)", "myworkdayjobs.com" = "Workday", "redroverk12.com" = "Red Rover",
  "tylerportico.com" = "Tyler (Portico)", "governmentjobs.com" = "NEOGOV", "schooljobs.com" = "NEOGOV",
  "peopleadmin.com" = "PeopleAdmin", "icims.com" = "iCIMS", "paycomonline.net" = "Paycom", "paycom.com" = "Paycom",
  "bamboohr.com" = "BambooHR", "smartrecruiters.com" = "SmartRecruiters", "applytojob.com" = "JazzHR",
  "paylocity.com" = "Paylocity", "adp.com" = "ADP", "teachers-teachers.com" = "Teachers-Teachers",
  "ultipro.com" = "UKG", "ukg.net" = "UKG", "hire.trakstar.com" = "Trakstar", "interfolio.com" = "Interfolio",
  "applicantpro.com" = "ApplicantPro", "taleo.net" = "Oracle (Taleo)", "oraclecloud.com" = "Oracle",
  "sites.google.com" = "Google", "docs.google.com" = "Google", "drive.google.com" = "Google",
  "isolvedhire.com" = "isolved", "nimblehcm.com" = "Nimble", "erplinq.com" = "ERPLinq"
)

#' The host of a URL, lower case
#' @param url URLs.
#' @return Hosts (`NA` where none).
#' @keywords internal
request_host <- function(url) {
  h <- tolower(sub("^[A-Za-z][A-Za-z0-9+.-]*://([^/:?#]+).*$", "\\1", url))
  h[!grepl("^[A-Za-z][A-Za-z0-9+.-]*://", url)] <- NA_character_
  h
}

#' The vendor a host belongs to
#' @param host Hosts.
#' @return The vendor from [REQUEST_VENDORS], or the host itself.
#' @export
request_vendor <- function(host) {
  vapply(host, function(h) {
    if (is.na(h)) return(NA_character_)
    hit <- names(REQUEST_VENDORS)[h == names(REQUEST_VENDORS) | endsWith(h, paste0(".", names(REQUEST_VENDORS)))]
    if (length(hit)) unname(REQUEST_VENDORS[hit[1]]) else h
  }, character(1), USE.NAMES = FALSE)
}

.request_state <- new.env(parent = emptyenv())
.request_state$counts <- integer(0)
.request_state$hooked <- FALSE
.request_state$stopped <- character(0)
.request_state$skipped <- integer(0)
.request_state$robots <- list()
.request_state$chrome_last <- list()
.request_state$robots_note <- character(0)

#' Count one request
#'
#' Adds one to the URL's host. The first count in an R process, when `EDJOBS_REQUEST_LOG` names a file, also arranges
#' for the counts to be appended there when R exits ([write_request_counts()]), so the weekly run's render, the
#' presence check and the drift check each add their own rows without any state code calling it.
#' @param url The request's URL.
#' @return Invisibly, the host.
#' @keywords internal
count_request <- function(url) {
  h <- request_host(url)
  if (is.na(h)) return(invisible(h))
  cur <- .request_state$counts[h]
  .request_state$counts[h] <- if (is.na(cur)) 1L else cur + 1L
  # Tests build requests against mocked responses; those aren't requests to anyone, so they aren't logged.
  if (!.request_state$hooked && nzchar(Sys.getenv("EDJOBS_REQUEST_LOG")) && !identical(Sys.getenv("TESTTHAT"), "true")) {
    .request_state$hooked <- TRUE
    reg.finalizer(.request_state, function(e) {
      tryCatch(write_request_counts(Sys.getenv("EDJOBS_REQUEST_LOG")), error = function(err) NULL)
    }, onexit = TRUE)
  }
  invisible(h)
}

#' Whether a refused request stops its vendor
#'
#' On by default; off under testthat, where responses are mocked and one test's 403 would stop the next test's host,
#' unless the option `edjobs.stop_refused_vendors` is set.
#' @return `TRUE` or `FALSE`.
#' @keywords internal
vendor_stop_active <- function() {
  isTRUE(getOption("edjobs.stop_refused_vendors", !identical(Sys.getenv("TESTTHAT"), "true")))
}

#' Note a response: a 403 or 429 stops its vendor
#'
#' Called on every response of a request built by [edjobs_request()] (through [edjobs_req_error()]). The first HTTP
#' 403 (Forbidden) or 429 (Too Many Requests) from a host stops the host's vendor ([request_vendor()]) for the rest
#' of the R process, with one message. The host is the one asked, not the response's final URL after redirects.
#' @param resp An httr2 response.
#' @param url The request's URL.
#' @return Invisibly, `resp`.
#' @keywords internal
note_response <- function(resp, url) {
  status <- httr2::resp_status(resp)
  if (status %in% c(403L, 429L) && vendor_stop_active()) {
    h <- request_host(url)
    v <- if (is.na(h)) NA_character_ else request_vendor(h)
    if (!is.na(v) && !v %in% names(.request_state$stopped)) {
      .request_state$stopped[v] <- sprintf("HTTP %d from %s", status, h)
      message("edjobs: ", v, " answered HTTP ", status, " (", h, "); not requested again in this update.")
    }
  }
  invisible(resp)
}

#' Set a request's error policy, keeping edjobs' response check
#'
#' Use this instead of [httr2::req_error()] on a request from [edjobs_request()]: `req_error()` replaces the whole
#' policy, so the check that stops a vendor after a 403 or 429 ([note_response()]) would be lost. A test fails on any
#' other `req_error(` call in the package.
#' @param req An httr2 request.
#' @param is_error As in [httr2::req_error()]: a function of the response, `TRUE` for an error; `NULL` for httr2's
#'   default (any 4xx or 5xx).
#' @param body As in [httr2::req_error()].
#' @return The request.
#' @export
edjobs_req_error <- function(req, is_error = NULL, body = NULL) {
  base <- if (is.null(is_error)) httr2::resp_is_error else is_error
  stopifnot(is.function(base))
  url <- req$url
  httr2::req_error(req, is_error = function(resp) {
    note_response(resp, url)
    base(resp)
  }, body = body)
}

#' An httr2 request with edjobs' User-Agent, counted
#'
#' Every request edjobs builds starts here: [httr2::request()] with [edjobs_user_agent()], counted by host and vendor
#' ([request_counts()]), at most one per [request_gap()] seconds per vendor. A caller may still set another User-Agent after it (the live dashboard check names itself).
#' The count is of requests built; a retry [perform_with_retry()] makes is not counted again. A vendor that refused an
#' earlier request in this R process (HTTP 403 or 429, [note_response()]) is not asked: the call fails with an error
#' of class `edjobs_vendor_stopped` whose message starts "Not requested", and the skip is counted. With
#' `EDJOBS_OFFLINE=true` ([edjobs_offline()], a zero-request rehearsal) every call fails with class `edjobs_offline`,
#' its message also starting "Not requested".
#' @param url The URL.
#' @return An httr2 request.
#' @export
edjobs_request <- function(url) {
  h <- request_host(url)
  # A zero-request rehearsal ([rehearse()]): nothing reaches a site.
  if (edjobs_offline()) {
    stop(structure(class = c("edjobs_offline", "error", "condition"), list(
      message = sprintf("Not requested: offline (EDJOBS_OFFLINE, a zero-request rehearsal): %s", format(h)),
      call = NULL)))
  }
  v <- if (is.na(h)) NA_character_ else request_vendor(h)
  if (!is.na(v) && v %in% names(.request_state$stopped)) {
    cur <- .request_state$skipped[h]
    .request_state$skipped[h] <- if (is.na(cur)) 1L else cur + 1L
    stop(structure(class = c("edjobs_vendor_stopped", "error", "condition"), list(
      message = sprintf("Not requested: %s refused an earlier request in this update (%s).", v,
                        .request_state$stopped[[v]]),
      call = NULL)))
  }
  robots <- robots_verdict(url)
  if (!robots$allowed) {
    cur <- .request_state$skipped[h]
    .request_state$skipped[h] <- if (is.na(cur)) 1L else cur + 1L
    stop(structure(class = c("edjobs_robots_disallowed", "error", "condition"), list(
      message = sprintf("Not requested: %s's robots.txt asks crawlers not to read %s (%s).", h, robots$path, robots$rule),
      call = NULL)))
  }
  count_request(url)
  req <- edjobs_req_error(httr2::req_user_agent(httr2::request(url), edjobs_user_agent()))
  throttle_request(req, h, v, robots$delay)
}

#' Pace a request: the vendor gap, or the host's Crawl-delay when longer
#'
#' One token bucket per realm ([httr2::req_throttle()] keeps a realm's first rate), so a host whose robots.txt sets a
#' Crawl-delay longer than [request_gap()] gets its own realm at that delay; every other request shares its vendor's.
#' @param req An httr2 request.
#' @param h,v Its host and vendor.
#' @param delay The host's Crawl-delay in seconds (`NA` for none).
#' @return The request.
#' @keywords internal
throttle_request <- function(req, h, v, delay = NA_real_) {
  gap <- request_gap()
  if (is.na(v) || (gap <= 0 && is.na(delay))) return(req)
  if (!is.na(delay) && delay > gap) {
    return(httr2::req_throttle(req, capacity = 1, fill_time_s = delay, realm = paste0("crawl-delay:", h)))
  }
  if (gap > 0) req <- httr2::req_throttle(req, capacity = 1, fill_time_s = gap, realm = v)
  req
}

#' Whether robots.txt is checked
#'
#' On by default; off under testthat, where responses are mocked, unless the option `edjobs.robots` is set.
#' @return `TRUE` or `FALSE`.
#' @keywords internal
robots_active <- function() {
  isTRUE(getOption("edjobs.robots", !identical(Sys.getenv("TESTTHAT"), "true")))
}

#' A host's robots.txt rules for edjobs, read once per R process
#'
#' Requests `<scheme>://<host>/robots.txt` the first time a host is asked for (counted like any request, paced by the
#' vendor gap; a 403 or 429 here doesn't stop the vendor). A 2xx text answer is parsed ([parse_robots()]); anything
#' else (4xx, 5xx, an HTML page, no answer) is read as no rules: RFC 9309 treats 4xx that way, and a host that is down
#' fails the request itself. Cached in the process.
#' @param url A URL on the host.
#' @return List: `rules` (data frame `type`, `path`), `delay` (seconds or `NA`).
#' @keywords internal
robots_rules <- function(url) {
  h <- request_host(url)
  if (!is.null(.request_state$robots[[h]])) return(.request_state$robots[[h]])
  scheme <- tolower(sub("://.*$", "", url))
  ru <- sprintf("%s://%s/robots.txt", scheme, h)
  count_request(ru)
  v <- request_vendor(h)
  req <- httr2::request(ru) |>
    httr2::req_user_agent(edjobs_user_agent()) |>
    httr2::req_timeout(15) |>
    httr2::req_error(is_error = function(resp) FALSE)
  req <- throttle_request(req, h, v)
  resp <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
  txt <- ""
  if (!is.null(resp) && httr2::resp_status(resp) < 300) {
    ct <- httr2::resp_content_type(resp)
    if (is.na(ct) || !grepl("html", ct, ignore.case = TRUE)) txt <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
  }
  out <- robots_for_agent(parse_robots(txt))
  .request_state$robots[[h]] <- out
  out
}

#' Parse a robots.txt into groups
#'
#' RFC 9309: consecutive `User-agent` lines start a group; `Allow`, `Disallow` and `Crawl-delay` lines belong to it.
#' @param txt The file's text.
#' @return A list of groups, each `agents` (lower case), `rules` (data frame `type`, `path`), `delay`.
#' @keywords internal
parse_robots <- function(txt) {
  lines <- trimws(sub("#.*$", "", strsplit(txt, "\r?\n|\r")[[1]]))
  lines <- lines[grepl(":", lines)]
  groups <- list()
  in_agents <- FALSE
  for (ln in lines) {
    k <- tolower(trimws(sub(":.*$", "", ln)))
    val <- trimws(sub("^[^:]*:", "", ln))
    n <- length(groups)
    if (k == "user-agent") {
      if (!in_agents) {
        groups[[n + 1]] <- list(agents = character(0), rules = data.frame(type = character(0), path = character(0)),
                                delay = NA_real_)
        n <- n + 1
      }
      groups[[n]]$agents <- c(groups[[n]]$agents, tolower(val))
      in_agents <- TRUE
    } else {
      in_agents <- FALSE
      if (n == 0) next
      if (k %in% c("allow", "disallow")) {
        groups[[n]]$rules <- rbind(groups[[n]]$rules, data.frame(type = k, path = val))
      } else if (k == "crawl-delay") {
        d <- suppressWarnings(as.numeric(val))
        if (!is.na(d) && d >= 0) groups[[n]]$delay <- d
      }
    }
  }
  groups
}

#' The rules that apply to edjobs
#'
#' The groups naming `edjobs` (case ignored), or else those naming `*`, merged.
#' @param groups From [parse_robots()].
#' @return List: `rules`, `delay` (the longest Crawl-delay set, or `NA`).
#' @keywords internal
robots_for_agent <- function(groups, agent = "edjobs") {
  mine <- Filter(function(g) agent %in% g$agents, groups)
  if (!length(mine)) mine <- Filter(function(g) "*" %in% g$agents, groups)
  rules <- do.call(rbind, c(list(data.frame(type = character(0), path = character(0))), lapply(mine, `[[`, "rules")))
  delays <- vapply(mine, `[[`, numeric(1), "delay")
  list(rules = rules[nzchar(rules$path), , drop = FALSE],
       delay = if (length(delays) && any(!is.na(delays))) max(delays, na.rm = TRUE) else NA_real_)
}

#' Whether a path is allowed by robots.txt rules
#'
#' RFC 9309: the longest matching rule decides, `Allow` on a tie; `*` matches any characters and a final `$` the end.
#' @param rules Data frame `type`, `path`.
#' @param path The URL's path and query.
#' @return List: `allowed`, `rule` (the deciding rule, "" when none matched).
#' @keywords internal
robots_path_allowed <- function(rules, path) {
  if (!nrow(rules)) return(list(allowed = TRUE, rule = ""))
  rx <- vapply(rules$path, function(p) {
    end <- endsWith(p, "$")
    if (end) p <- substr(p, 1, nchar(p) - 1)
    r <- gsub("([.+?^(){}|\\[\\]\\\\])", "\\\\\\1", p, perl = TRUE)
    paste0("^", gsub("*", ".*", r, fixed = TRUE), if (end) "$" else "")
  }, character(1))
  hit <- vapply(rx, function(r) grepl(r, path, perl = TRUE), logical(1))
  if (!any(hit)) return(list(allowed = TRUE, rule = ""))
  r <- rules[hit, , drop = FALSE]
  best <- r[nchar(r$path) == max(nchar(r$path)), , drop = FALSE]
  if (any(best$type == "allow")) list(allowed = TRUE, rule = paste("Allow:", best$path[best$type == "allow"][1]))
  else list(allowed = FALSE, rule = paste("Disallow:", best$path[1]))
}

#' Load a page in Chrome, under the same robots.txt check
#'
#' 0.200.0: Chrome (chromote) page loads go through robots.txt as [edjobs_request()] does: a disallowed URL is not
#' loaded (class `edjobs_robots_disallowed`), a load is counted for its host, and two loads on one host are at least
#' the host's Crawl-delay or the vendor gap ([request_gap()]) apart. Offline ([edjobs_offline()]) the browser's closed
#' proxy already stops it.
#' @param session A chromote session.
#' @param url The page.
#' @return What `session$Page$navigate()` returns, invisibly.
#' @keywords internal
edjobs_navigate <- function(session, url) {
  h <- request_host(url)
  robots <- robots_verdict(url)
  if (!robots$allowed) {
    cur <- .request_state$skipped[h]
    .request_state$skipped[h] <- if (is.na(cur)) 1L else cur + 1L
    stop(structure(class = c("edjobs_robots_disallowed", "error", "condition"), list(
      message = sprintf("Not requested: %s's robots.txt asks crawlers not to read %s (%s).", h, robots$path, robots$rule),
      call = NULL)))
  }
  if (!is.na(h)) {
    gap <- max(request_gap(), if (is.na(robots$delay)) 0 else robots$delay)
    last <- .request_state$chrome_last[[h]]
    if (!is.null(last) && gap > 0) {
      wait <- gap - as.numeric(difftime(Sys.time(), last, units = "secs"))
      if (wait > 0) Sys.sleep(wait)
    }
    .request_state$chrome_last[[h]] <- Sys.time()
    count_request(url)
  }
  invisible(session$Page$navigate(url))
}

#' Feeds read although robots.txt disallows them
#'
#' Mike 2026-12-14 (option a): a job board's public feed, published for programs to read, is read once per update as a
#' feed reader would, even where the host's robots.txt disallows every crawler. robots.txt (RFC 9309) is written for
#' crawlers; one feed request a week follows no links. Only the feed: the posting pages it links stay unrequested
#' (their pay and closing dates are lost for new postings). PeopleAdmin's hosts (`User-agent: *  Disallow: /`, with
#' Google, LinkedIn, Facebook and Twitter allowed) serve the feed at `/postings/search.atom`. A site owner who objects
#' (README "For site owners") ends the exception for that host. Named regular expressions on the URL's path and query.
#' @keywords internal
ROBOTS_FEED_EXCEPTIONS <- c(peopleadmin_atom_feed = "^/postings/search\\.atom(\\?|$)")

#' Whether robots.txt lets edjobs request a URL
#'
#' Reads the host's robots.txt once per R process ([robots_rules()]). Off ([robots_active()]) or a URL with no host: allowed, no delay.
#' A disallowed path that [ROBOTS_FEED_EXCEPTIONS] names is allowed, its rule noted.
#' @param url The URL.
#' @return List: `allowed`, `path`, `rule`, `delay` (the host's Crawl-delay or `NA`).
#' @keywords internal
robots_verdict <- function(url) {
  h <- request_host(url)
  ok <- list(allowed = TRUE, path = "", rule = "", delay = NA_real_)
  # Offline (a zero-request rehearsal) nothing is read, robots.txt included.
  if (is.na(h) || !robots_active() || edjobs_offline()) return(ok)
  rr <- robots_rules(url)
  path <- sub("#.*$", "", sub("^[A-Za-z][A-Za-z0-9+.-]*://[^/?#]+", "", url))
  if (!nzchar(path) || startsWith(path, "?")) path <- paste0("/", path)
  a <- robots_path_allowed(rr$rules, path)
  if (!a$allowed) {
    hit <- names(ROBOTS_FEED_EXCEPTIONS)[vapply(ROBOTS_FEED_EXCEPTIONS, grepl, logical(1), x = path, perl = TRUE)]
    if (length(hit)) return(list(allowed = TRUE, path = path, rule = paste0(a$rule, "; exception: ", hit[1]),
                                 delay = rr$delay))
    .request_state$robots_note[h] <- "disallowed"
  }
  list(allowed = a$allowed, path = path, rule = a$rule, delay = rr$delay)
}

#' The minimum gap between two requests to one vendor
#'
#' Guardrails step 2 (0.198.0, Mike 2026-12-13): every request [edjobs_request()] builds waits until at least this
#' many seconds have passed since the last one to the same vendor ([request_vendor()]; a host no vendor owns is its own),
#' through [httr2::req_throttle()], so no reader can send a burst, whatever its own pause. Retries count too. 0.5 s by
#' default (option `edjobs.request_gap`); off under testthat, where responses are mocked, unless the option is set.
#' Chrome (chromote) page loads don't go through it.
#' @return Seconds.
#' @keywords internal
request_gap <- function() {
  g <- getOption("edjobs.request_gap")
  if (is.null(g)) g <- if (identical(Sys.getenv("TESTTHAT"), "true")) 0 else 0.5
  as.numeric(g)
}

#' Vendors stopped in this R process
#' @return Named character: names the vendors, values the refusal that stopped each ("HTTP 429 from <host>").
#' @export
stopped_vendors <- function() {
  .request_state$stopped
}

#' The requests counted in this R process
#' @return Data frame: `Host`, `Vendor`, `Requests` (robots.txt included), `Skipped` (requests not made because the
#'   vendor was stopped or robots.txt disallows them), `Stopped_By` (for a stopped vendor's hosts, the refusal that
#'   stopped it; otherwise `NA`), `Robots` ("disallowed" when robots.txt disallowed a URL asked for; otherwise `NA`), most requests first.
#' @export
request_counts <- function() {
  n <- .request_state$counts
  sk <- .request_state$skipped
  hosts <- as.character(union(union(names(n), names(sk)), names(.request_state$robots_note)))   # none yet: character(0)
  out <- data.frame(Host = hosts, Vendor = request_vendor(hosts), Requests = as.integer(n[hosts]),
                    Skipped = as.integer(sk[hosts]), stringsAsFactors = FALSE)
  out$Requests[is.na(out$Requests)] <- 0L
  out$Skipped[is.na(out$Skipped)] <- 0L
  out$Stopped_By <- unname(.request_state$stopped[out$Vendor])
  out$Robots <- unname(.request_state$robots_note[out$Host])
  out[order(-out$Requests, out$Host), , drop = FALSE]
}

#' Forget the requests counted so far, and the vendors stopped
#' @return Invisibly, `NULL`.
#' @export
reset_request_counts <- function() {
  .request_state$counts <- integer(0)
  .request_state$skipped <- integer(0)
  .request_state$stopped <- character(0)
  .request_state$robots <- list()
  .request_state$chrome_last <- list()
  .request_state$robots_note <- character(0)
  invisible(NULL)
}

#' Append this process's request counts to a file
#'
#' One row per host: `Time` (UTC), `Process` (the R script running, or "R"), then [request_counts()]'s columns. Appends,
#' so the steps of one update share a file.
#' @param path The CSV file.
#' @return Invisibly, the rows written.
#' @export
write_request_counts <- function(path) {
  rc <- request_counts()
  if (nrow(rc) == 0 || !nzchar(path)) return(invisible(rc[0, , drop = FALSE]))
  file_arg <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  rows <- data.frame(Time = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                     Process = if (length(file_arg)) basename(file_arg[1]) else "R", rc, stringsAsFactors = FALSE)
  utils::write.table(rows, path, sep = ",", row.names = FALSE, col.names = !file.exists(path), append = file.exists(path),
                     qmethod = "double")
  invisible(rows)
}

#' Whether this R process may make no requests
#'
#' TRUE when `EDJOBS_OFFLINE` is "true" (any case): [rehearse()] sets it so a rehearsal replays saved results and
#' reaches no site. [edjobs_request()] then fails, and browser sessions started after edjobs loads use a proxy that
#' doesn't exist ([edjobs_offline_chrome_args()]).
#' @return `TRUE` or `FALSE`.
#' @export
edjobs_offline <- function() {
  tolower(Sys.getenv("EDJOBS_OFFLINE", "")) == "true"
}

#' Chrome arguments that keep a browser offline
#'
#' A proxy on a closed local port, so every page load fails; loopback (a local Shiny app) is still reachable.
#' @return Character vector of Chrome flags.
#' @keywords internal
edjobs_offline_chrome_args <- function() {
  c("--proxy-server=http://127.0.0.1:9", "--proxy-bypass-list=<-loopback>")
}
