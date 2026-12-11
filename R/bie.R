#' Fetch the Bureau of Indian Education's current vacancies
#'
#' BIE-run schools (St. Stephens Indian School, WY; Aneth Community School, UT) hire through one national page,
#' `https://www.bie.edu/current-vacancies` (robots.txt allows it; 2026-12-10). It lists every open BIE job in two parts:
#' BIE's USAJOBS listings, and the schools' own vacancy announcements (applications on paper to the school). A school's
#' registry row keeps the jobs in its town: `Platform_Key` is a regular expression matched against each job's place
#' ("Saint Stephens, WY", "St. Stephens, Wyoming"). Measured 2026-12-10 (workspace
#' `claude-notes/2026-12-10_tribal-bie-schools/`): announcements that had closed were no longer on the page, and those
#' still open were all there, so the page is the open list; St. Stephens issued 10 announcements from September to
#' December 2024, 7 in 2025 and 7 in 2026. Most weeks a school has none.
#' @param place_pattern Regular expression (case-insensitive) for the school's town; `NA` or `""` keeps every job.
#' @param url The page.
#' @return Data frame, as from [parse_bie_vacancies()], only the rows whose `Location` matches.
#' @export
fetch_bie_vacancies <- function(place_pattern, url = "https://www.bie.edu/current-vacancies") {
  resp <- edjobs_request(url) |> perform_with_retry()
  keep_location_postings(parse_bie_vacancies(httr2::resp_body_string(resp)), place_pattern)
}

#' Parse the Bureau of Indian Education's current-vacancies page
#'
#' Both parts of the page, one row per job:
#' * a USAJOBS listing: title, place ("Lawrence, Kansas"), "Starting at" pay, "Open <date> to <date>"; `Posting_ID`
#'   `"usajobs:<job number>"`, `Link` the USAJOBS page. USAJOBS often lists one vacancy twice, once for each way to
#'   apply (two job numbers, the same title, place, pay and dates; 2 of 36 on 2026-12-10): such rows are kept once,
#'   the first.
#' * a school's announcement: "<title> / <announcement number>", place ("Anadarko, OK"), "Starting at $a to $b",
#'   open and close dates; `Posting_ID` `"bie:<announcement number>"` (lower case), `Link` its page on bie.edu.
#'
#' Pay is as stated. The page gives no unit, so it is read from the amount: under $200 an hour (BIE's school pay
#' plans are hourly), $10,000 or more a year, anything else unknown; `Pay_Text` keeps the page's words.
#' @param html_text The page.
#' @return Data frame: `Title`, `Location`, `Posted_Date` and `Close_Date` (YYYY-MM-DD), `Posting_ID`, `Link`,
#'   `Pay_Min`, `Pay_Max`, `Pay_Unit`, `Pay_Text`.
#' @export
parse_bie_vacancies <- function(html_text) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0),
                      Close_Date = character(0), Posting_ID = character(0), Link = character(0), Pay_Min = numeric(0),
                      Pay_Max = numeric(0), Pay_Unit = character(0), Pay_Text = character(0), stringsAsFactors = FALSE)
  doc <- rvest::read_html(html_text)
  squish <- function(x) trimws(gsub("\\s+", " ", x))
  mdy <- function(x) {
    d <- as.Date(x, format = "%m/%d/%Y")
    ifelse(is.na(d), NA_character_, format(d, "%Y-%m-%d"))
  }
  money <- function(x) suppressWarnings(as.numeric(gsub("[$,]", "", x)))
  unit <- function(a) ifelse(is.na(a), NA_character_, ifelse(a < 200, "hour", ifelse(a >= 10000, "year", "unknown")))

  # USAJOBS listings: each job is an <h3> link followed by its place, pay and dates.
  usa <- rvest::html_element(doc, ".usajobs-listing")
  usa_rows <- if (inherits(usa, "xml_missing")) NULL else {
    heads <- rvest::html_elements(usa, "h3 a")
    places <- rvest::html_text(rvest::html_elements(usa, ".usajobs-item-location"))
    pays <- rvest::html_text(rvest::html_elements(usa, ".usajobs-item-salary-min"))
    opens <- rvest::html_text(rvest::html_elements(usa, ".usajobs-item-end-date"))
    n <- length(heads)
    if (!n || length(places) != n || length(pays) != n || length(opens) != n) {
      if (n) warning("parse_bie_vacancies(): USAJOBS listings out of step (", n, " titles, ", length(places),
                     " places, ", length(pays), " pay amounts, ", length(opens), " date ranges); part skipped",
                     call. = FALSE)
      NULL
    } else {
      href <- rvest::html_attr(heads, "href")
      dates <- regmatches(squish(opens), regexec("Open ([0-9/]+) to ([0-9/]+)", squish(opens)))
      pay <- money(squish(pays))
      data.frame(Title = squish(rvest::html_text(heads)), Location = squish(places),
                 Posted_Date = mdy(vapply(dates, function(m) if (length(m) == 3) m[2] else NA_character_, "")),
                 Close_Date = mdy(vapply(dates, function(m) if (length(m) == 3) m[3] else NA_character_, "")),
                 Posting_ID = paste0("usajobs:", sub("^.*/job/(\\d+).*$", "\\1", href)),
                 Link = sub("^https://www\\.usajobs\\.gov:443/", "https://www.usajobs.gov/", href),
                 Pay_Min = pay, Pay_Max = NA_real_, Pay_Unit = unit(pay),
                 Pay_Text = ifelse(is.na(pay), NA_character_, paste("Starting at", squish(pays))),
                 stringsAsFactors = FALSE)
    }
  }
  if (!is.null(usa_rows) && nrow(usa_rows)) {
    same <- duplicated(usa_rows[c("Title", "Location", "Posted_Date", "Close_Date", "Pay_Min")])
    usa_rows <- usa_rows[!same, , drop = FALSE]
  }

  # The schools' announcements: one views-row block each.
  blocks <- rvest::html_elements(doc, xpath = "//div[contains(@class, 'views-row')][.//a[contains(@href, '/jobposting/')]]")
  ann_rows <- if (!length(blocks)) NULL else do.call(rbind, lapply(blocks, function(b) {
    a <- rvest::html_element(b, "a[href*='/jobposting/']")
    head <- squish(rvest::html_text(a))
    number <- if (grepl(" / ", head, fixed = TRUE)) sub("^.* / ", "", head) else sub("^.*/jobposting/", "", rvest::html_attr(a, "href"))
    title <- sub(" / [^/]*$", "", head)
    # Text lines after the heading: agency, department, place, pay, schedule, dates, vacancies.
    lines <- squish(strsplit(rvest::html_text2(b), "\n", fixed = TRUE)[[1]])
    lines <- lines[nzchar(lines)]
    place <- lines[grepl("^[A-Za-z .'-]+, [A-Z]{2}$", lines)][1]
    pay_line <- lines[grepl("^Starting at", lines)][1]
    amounts <- if (is.na(pay_line)) numeric(0) else money(regmatches(pay_line, gregexpr("\\$[0-9,.]+", pay_line))[[1]])
    times <- rvest::html_attr(rvest::html_elements(b, "time"), "datetime")
    data.frame(Title = title, Location = place, Posted_Date = if (length(times) >= 1) substr(times[1], 1, 10) else NA_character_,
               Close_Date = if (length(times) >= 2) substr(times[2], 1, 10) else NA_character_,
               Posting_ID = paste0("bie:", tolower(number)),
               Link = paste0("https://www.bie.edu", rvest::html_attr(a, "href")),
               Pay_Min = if (length(amounts)) amounts[1] else NA_real_,
               Pay_Max = if (length(amounts) >= 2) amounts[2] else NA_real_,
               Pay_Unit = unit(if (length(amounts)) amounts[1] else NA_real_),
               Pay_Text = if (is.na(pay_line)) NA_character_ else pay_line, stringsAsFactors = FALSE)
  }))
  out <- rbind(empty, if (!is.null(usa_rows)) usa_rows, if (!is.null(ann_rows)) ann_rows)
  rownames(out) <- NULL
  out
}
