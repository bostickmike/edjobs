#' Posting_Source labels for the K-12 registry platforms
#'
#' The board a K-12 row was read from, written into `Posting_Source` and archived with it, keyed by
#' `k12_district_registry.csv`'s `Platform`. The wording is the one Montana's and Wyoming's archives already carry:
#' `"<platform> (direct district board)"` for a platform board, `"<platform> district site (direct board)"` for a
#' district's own page. (Moved from Wyoming's `direct_api_scrapers.R`, edjobs 0.114.0; Tyler Portico from Montana's.)
#' @export
K12_PLATFORM_SOURCE_LABELS <- c(
  AppliTrack = "AppliTrack (direct district board)", TedK12 = "TedK12 (direct district board)",
  SchoolSpring = "SchoolSpring (direct district board)", RedRoverK12 = "Red Rover (direct district board)",
  TylerPortico = "Tyler Portico (direct district board)",
  TylerMunis = "Tyler Munis (direct district board)",
  DSDJobs = "dsdjobs.net (direct district board)",
  Nimble = "Nimble (direct district board)",
  ERPLinq = "ERPLinq (direct district board)",
  Canyons = "Canyons district site (direct board)",
  TeachersTeachers = "Teachers-Teachers (employer job board)",
  Paycom = "Paycom (direct board)",
  BambooHR = "BambooHR (direct board)",
  Paylocity = "Paylocity (direct board)",
  BIE = "Bureau of Indian Education (BIE job board)",
  Taleo = "Taleo (direct district board)",
  SmartSites = "SmartSites district site (direct board)",
  SchoolBlocks = "SchoolBlocks district site (direct board)", Edlio = "Edlio district site (direct board)",
  EdlioTabs = "Edlio district site (direct board)",
  GoogleSitesBespoke = "Google Sites district site (direct board)",
  GoogleSites = "Google Sites district site (direct board)",
  GoogleDoc = "Google Docs district site (direct board)",
  EducationalNetworks = "Educational Networks district site (direct board)",
  Apptegy = "Apptegy district site (direct board)", PrairieViewHeuristic = "Prairie View district site (direct board)",
  Joomla = "Joomla district site (direct board)", TextBoard = "District site (direct board)",
  TextBoardChrome = "District site (direct board)", CSSBoard = "District site (direct board)"
)

#' The Posting_Source label of a registry platform
#'
#' A platform with no label in [K12_PLATFORM_SOURCE_LABELS] gets `"<platform> (direct board)"` and a warning, not an
#' error, so one new platform can't stop a run.
#' @param platform Registry `Platform` values.
#' @return Character, one label per value (`NA` for `NA`).
#' @export
k12_posting_source_label <- function(platform) {
  label <- unname(K12_PLATFORM_SOURCE_LABELS[as.character(platform)])
  missing <- is.na(label) & !is.na(platform)
  if (any(missing)) {
    warning("No Posting_Source label for platform: ", paste(unique(platform[missing]), collapse = ", "),
            "; add it to K12_PLATFORM_SOURCE_LABELS", call. = FALSE)
    label[missing] <- paste0(platform[missing], " (direct board)")
  }
  label
}

#' The columns of a K-12 raw row
#'
#' What [k12_raw_rows()] returns, in order, before any `extra` columns.
#' @export
K12_RAW_ROW_COLUMNS <- c("title", "date_posted", "position", "location", "url", "posting_id", "District",
                         "Posting_Source", "Close_Date", "Job_Status", "Pay_Min", "Pay_Max", "Pay_Unit", "Pay_Text")

#' One raw row per posting, from any board fetcher's output
#'
#' The fetchers return their own column names (`title`/`Title`, `url`/`Link`, `job_id`/`Posting_ID`, ...). This maps
#' one registry row's fetch to the raw row every state archives ([K12_RAW_ROW_COLUMNS]), the same way for every
#' platform and every state:
#' * `title`, `date_posted`, `location`, `url`, `Close_Date` (`closing_date` or `Close_Date`) and `Job_Status` as the
#'   fetcher gives them; `position` is the board's own category when it gives one (AppliTrack, TedK12), else `NA`
#'   (the published tables recompute it from the title);
#' * a blank `location` takes the registry row's `City` (Mike, 2026-11-28, every platform; Montana's Red Rover rows
#'   did this before);
#' * AppliTrack: `url` is the posting's own page from its job ID ([applitrack_posting_url()]) and `posting_id`
#'   `"applitrack:<tenant>:<job_id>"`, the tenant being the registry's `Platform_Key`; without a job ID, the fetched
#'   url, else the registry's `Job_Link`;
#' * other platforms: `posting_id` is the fetcher's `Posting_ID` / `posting_id` when it gives one;
#' * posted pay through [ensure_posted_pay_columns()] (`NA` where the board states none).
#' @param df One registry row's fetch (a data frame; `NULL` or zero rows gives `NULL`).
#' @param registry_row One row of [read_k12_registry()]: `District`, `Platform`, `Platform_Key`, `Job_Link`, `City`.
#' @param source The `Posting_Source` label; by default the platform's ([k12_posting_source_label()]).
#' @param extra Names of further fetcher columns to keep after the shared ones (e.g. Tyler Portico's `Job_Code`), as
#'   text; `NA` where the fetch lacks one.
#' @return A data frame with [K12_RAW_ROW_COLUMNS] and `extra`, or `NULL`.
#' @examples
#' reg <- read_k12_registry(system.file("toystate", "k12_district_registry.csv", package = "edjobs"))
#' fetched <- data.frame(title = "Grade 3 Teacher", date_posted = "2026-11-02",
#'                       position = "Elementary", location = "", job_id = "117")
#' k12_raw_rows(fetched, reg[reg$Platform == "AppliTrack", ][1, ])
#' @export
k12_raw_rows <- function(df, registry_row, source = k12_posting_source_label(registry_row$Platform),
                         extra = character(0)) {
  if (is.null(df) || !nrow(df)) return(NULL)
  stopifnot(is.data.frame(registry_row), nrow(registry_row) == 1)
  pick <- function(...) {
    for (n in c(...)) if (n %in% names(df)) return(as.character(df[[n]]))
    rep(NA_character_, nrow(df))
  }
  reg <- function(col) registry_text(col)(registry_row)
  blank <- function(x) is.na(x) | !nzchar(trimws(x))

  url <- pick("url", "Link")
  posting_id <- pick("posting_id", "Posting_ID")
  if (identical(as.character(registry_row$Platform), "AppliTrack")) {
    tenant <- reg("Platform_Key")
    job_id <- pick("job_id")
    url <- dplyr::coalesce(applitrack_posting_url(tenant, job_id), url, reg("Job_Link"))
    posting_id <- ifelse(blank(job_id), NA_character_, paste0("applitrack:", tenant, ":", job_id))
  }
  location <- pick("location", "Location")
  city <- reg("City")
  if (!is.na(city)) location[blank(location)] <- city

  pay <- ensure_posted_pay_columns(df)
  out <- data.frame(title = pick("title", "Title"), date_posted = pick("date_posted", "Posted_Date"),
                    position = pick("position"), location = location, url = url,
                    posting_id = ifelse(blank(posting_id), NA_character_, posting_id),
                    District = as.character(registry_row$District), Posting_Source = source,
                    Close_Date = pick("closing_date", "Close_Date"), Job_Status = pick("Job_Status"),
                    Pay_Min = as.numeric(pay$Pay_Min), Pay_Max = as.numeric(pay$Pay_Max),
                    Pay_Unit = as.character(pay$Pay_Unit), Pay_Text = as.character(pay$Pay_Text),
                    stringsAsFactors = FALSE)
  for (col in extra) out[[col]] <- pick(col)
  out
}
