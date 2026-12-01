# Nimble's salary_type codes, from its job board's own code (2026-12-01: 1 "per hour" ... 5 "per day").
NIMBLE_PAY_UNITS <- c(`1` = "hour", `2` = "week", `3` = "month", `4` = "year", `5` = "day")

#' Fetch a Nimble job board (app.hirenimble.com/jobs/<slug>)
#'
#' The public board page makes two calls, the same two made here: `api/jobboards/<slug>/` (the board's id and its
#' district's id) and `api/search/roles/?district=<id>&jobboard=<id>`, which returns every open role at once (46 for
#' Nebo on 2026-12-01). robots.txt allows both. The roles carry posted pay (`salary_min`, `salary_max`,
#' `salary_type`), school and deadline but no posted date, so the date shown is the first update that found a role.
#' @param slug The board's slug (`nebo`).
#' @param base_url Nimble's address.
#' @param tz Time zone for the deadline's date (the state's, [state_timezone()]).
#' @return Data frame, as from [parse_nimble_postings()].
#' @export
fetch_nimble_postings <- function(slug, base_url = "https://app.hirenimble.com", tz = state_timezone()) {
  board <- httr2::request(paste0(base_url, "/api/jobboards/", slug, "/")) |> perform_with_retry()
  board <- jsonlite::fromJSON(httr2::resp_body_string(board), simplifyVector = TRUE)
  if (is.null(board$id) || is.null(board$district_id)) stop("Nimble board '", slug, "': no board or district id")
  roles <- httr2::request(paste0(base_url, "/api/search/roles/")) |>
    httr2::req_url_query(query = "", district = board$district_id, jobboard = board$id) |>
    perform_with_retry()
  parse_nimble_postings(httr2::resp_body_string(roles), district_name = board$title, base_url = base_url, tz = tz)
}

#' Parse Nimble's `api/search/roles/` response
#'
#' One row per role; `internal_only` roles (current employees only) are dropped, since an outside candidate can't
#' apply. `Location` is the role's school (several joined with "; "), else the board's district name. Posted pay
#' as the board states it (a district's typo, such as an hourly figure marked "per year", is left for
#' `drop_implausible_pay()`).
#' @param json_text The response body (a JSON array of roles).
#' @param district_name Location for a role with no school.
#' @param base_url Nimble's address, for each role's link.
#' @param tz Time zone for the deadline's date (the state's, [state_timezone()]).
#' @return Data frame: `Title`, `Location`, `Posted_Date` (`NA`), `Posting_ID` (`"nimble:<id>"`), `Link`
#'   (`<base_url>/jobview/<id>`), `Close_Date` (the deadline's date, `YYYY-MM-DD`, or `NA`) and [POSTED_PAY_COLUMNS].
#' @export
parse_nimble_postings <- function(json_text, district_name = NA_character_, base_url = "https://app.hirenimble.com",
                                  tz = state_timezone()) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0),
                      Posting_ID = character(0), Link = character(0), Close_Date = character(0),
                      Pay_Min = numeric(0), Pay_Max = numeric(0), Pay_Unit = character(0), Pay_Text = character(0),
                      stringsAsFactors = FALSE)
  roles <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)
  if (is.list(roles) && !is.null(roles$results)) roles <- roles$results
  roles <- Filter(function(r) !isTRUE(r$internal_only), roles)
  if (!length(roles)) return(empty)
  num <- function(x) if (is.null(x)) NA_real_ else as.numeric(x)
  chr <- function(x) if (is.null(x)) NA_character_ else as.character(x)
  schools <- vapply(roles, function(r) {
    n <- vapply(r$schools, function(s) chr(s$name), character(1))
    n <- n[!is.na(n) & nzchar(n)]
    if (length(n)) paste(n, collapse = "; ") else district_name
  }, character(1))
  pay_min <- vapply(roles, function(r) num(r$salary_min), numeric(1))
  pay_max <- vapply(roles, function(r) num(r$salary_max), numeric(1))
  unit <- unname(NIMBLE_PAY_UNITS[vapply(roles, function(r) chr(r$salary_type), character(1))])
  has_pay <- !is.na(unit) & (!is.na(pay_min) | !is.na(pay_max))
  pay_min <- ifelse(has_pay, ifelse(is.na(pay_min), pay_max, pay_min), NA_real_)
  pay_max <- ifelse(has_pay, ifelse(is.na(pay_max), pay_min, pay_max), NA_real_)
  money <- function(x) vapply(x, function(v) {
    if (is.na(v)) NA_character_ else formatC(v, format = "f", digits = if (v == round(v)) 0 else 2, big.mark = ",")
  }, character(1))
  text <- ifelse(!has_pay, NA_character_,
                 paste0("$", money(pay_min), ifelse(pay_max > pay_min, paste0(" - $", money(pay_max)), ""), " per ", unit))
  ids <- vapply(roles, function(r) chr(r$id), character(1))
  # Deadlines are UTC instants ("2026-12-05T19:00:00Z"); the date is the one in the board's time zone.
  deadline_utc <- as.POSIXct(sub("Z$", "", vapply(roles, function(r) chr(r$deadline), character(1))),
                             format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  deadline <- format(deadline_utc, "%Y-%m-%d", tz = tz)
  data.frame(
    Title = trimws(gsub("\\s+", " ", vapply(roles, function(r) chr(r$title), character(1)))),
    Location = schools,
    Posted_Date = NA_character_,
    Posting_ID = paste0("nimble:", ids),
    Link = paste0(base_url, "/jobview/", ids),
    Close_Date = ifelse(is.na(deadline) | !nzchar(deadline), NA_character_, deadline),
    Pay_Min = pay_min, Pay_Max = pay_max,
    Pay_Unit = ifelse(has_pay, unit, NA_character_),
    Pay_Text = text,
    stringsAsFactors = FALSE
  )
}
