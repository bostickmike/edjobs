#' Fetch a Teachers-Teachers.com employer's jobs
#'
#' An employer page on teachers-teachers.com is a widget filled by
#' `https://api.teachers-teachers.com/api/JobsWidget/GetJobs?Location=&PortalURL=main&WidgetID=<id>`, the call made
#' here (www's robots.txt allows everything; the api host has none). Beaver County School District (Utah), widget
#' 519: 17 jobs on 2026-12-01. Title, posted date, town, position area; no pay or closing date.
#' @param widget_id The employer's widget id (registry `Platform_Key`).
#' @return Data frame, as from [parse_teachersteachers_jobs()].
#' @export
fetch_teachersteachers_postings <- function(widget_id) {
  resp <- httr2::request("https://api.teachers-teachers.com/api/JobsWidget/GetJobs") |>
    httr2::req_url_query(Location = "", PortalURL = "main", WidgetID = widget_id) |>
    perform_with_retry()
  parse_teachersteachers_jobs(httr2::resp_body_string(resp))
}

#' Parse a Teachers-Teachers jobs widget response
#'
#' @param json_text The response body (a JSON array of jobs).
#' @return Data frame: `Title`, `Location` ("Town, ST", the trailing `<BR>` dropped; several joined with "; "),
#'   `Posted_Date` (from `postedDate`, "9/19/2024 3:59:35 PM"), `Posting_ID` (`"teachersteachers:<id>"`), `Link`
#'   (the job's page, `https://www.teachers-teachers.com` + its `cannonicalUrl`) and `Position_Area`.
#' @export
parse_teachersteachers_jobs <- function(json_text) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0),
                      Posting_ID = character(0), Link = character(0), Position_Area = character(0),
                      stringsAsFactors = FALSE)
  jobs <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)
  if (!length(jobs)) return(empty)
  get <- function(k) vapply(jobs, function(j) { v <- j[[k]]; if (is.null(v)) NA_character_ else trimws(as.character(v)) },
                            character(1))
  # "Beaver, UT<BR>": one town per <BR>.
  loc <- vapply(get("location"), function(x) {
    if (is.na(x)) return(NA_character_)
    parts <- trimws(strsplit(x, "(?i)<br\\s*/?>", perl = TRUE)[[1]])
    parts <- parts[nzchar(parts)]
    if (length(parts)) paste(parts, collapse = "; ") else NA_character_
  }, character(1), USE.NAMES = FALSE)
  posted <- as.Date(sub(" .*$", "", get("postedDate")), format = "%m/%d/%Y")
  canon <- get("cannonicalUrl")
  data.frame(
    Title = gsub("\\s+", " ", get("title")),
    Location = loc,
    Posted_Date = ifelse(is.na(posted), NA_character_, format(posted)),
    Posting_ID = paste0("teachersteachers:", get("id")),
    Link = ifelse(is.na(canon), NA_character_, paste0("https://www.teachers-teachers.com", canon)),
    Position_Area = get("positionArea"),
    stringsAsFactors = FALSE
  )
}
