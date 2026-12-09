# The app code Wyoming's and Utah's app.R had alike and Montana's had in an older or state-adjusted form (app
# data-loading move, slice 3, 2026-12-03; measured in the workspace's claude-notes/2026-12-03_slice3-mt-vs-wy-
# measured.md). Each function is Wyoming's and Utah's code with the calls namespaced; where Montana differed, an
# argument carries the state's setting (`relabel`, `data_coverage`). Decision (Mike, 2026-12-03): the college Jobs
# table's estimate column is "Typical pay (est.)" in every state.

#' App frames with a state setting
#'
#' Code every state's `app.R` runs, with the one place a state differs as an argument.
#'
#' - `relative_posted_label(posted, run_date, first_seen)`: a board's relative date ("Posted 3 weeks ago",
#'   "Posted more than 30 days ago") dated back from the run: "About <date>", or for "more than N days ago" an upper
#'   bound, "Before <date>", or the week the posting was first seen when that is earlier. Other values are returned
#'   as they are.
#' - `first_seen_date(district, title, url, segment, lookup)`: each posting's `First_Seen` in the
#'   `posting_first_seen.csv` table (`first_seen_table` from [read_dashboard_tables()]), or `NA`.
#' - `format_he_estimate(...)`: the college Jobs table's "Typical pay (est.)" cell, through [format_pay_estimate()].
#'   Its tooltip names a salary book's median ("Median FY2026 salary of UW staff titled Business Manager, UW salary
#'   book") when `source` ends in "salary book", and otherwise the college's IPEDS staff average.
#' - `he_jobs_table(app_dir, first_seen_table, on_missing)`: the current college postings (`hedata.xlsx`, every
#'   row used to guess column types) as the Jobs table and the map frames read them: posted pay, the estimate,
#'   appointment, job type, posted / listed date with first-seen and relative dates filled in, and the link as HTML.
#' - `k12_history_tables(app_dir, on_missing, relabel)`: `k12_district_weekly_totals`, `job_duration_spells`,
#'   `k12nowsum`, `k12_history`, `k12_teacher_current_counts` (postings with a distinct `Posting_ID` on the latest
#'   run) and `k12sum` (the trend lines' `allsum.csv`, short labels, zero-filled; 0.181.0). `relabel` maps district names to the employer the dashboard shows (Montana's merged tribal schools); the
#'   rows it merges are summed. `NULL` leaves the names as they are.
#' - `he_campus_map_rows(...)`: the map rows for colleges' other campuses and sites. `data_coverage` is the dots'
#'   `Data_Coverage` ("Full" where every college is read from a job-board platform; Montana `NA`, since some of its
#'   colleges are read by page scrapers). Montana's college map has no `Vacancy_Rate_Shared`: `vacancy_rate_shared =
#'   FALSE`.
#'
#' @param posted The posted / listed text.
#' @param run_date The run's date.
#' @param first_seen Each posting's first-seen date (`first_seen_date()`), or `NA`.
#' @param district,title,url The postings' employer, title and link.
#' @param segment `"K-12"` or `"HE"`.
#' @param lookup The first-seen table.
#' @param est_pay,est_unit,category,institution,year,source The estimate, its unit, staff category, college, year
#'   and source.
#' @param has_posted_pay `TRUE` where the posting states its own pay.
#' @param app_dir The app's folder.
#' @param first_seen_table The first-seen table ([read_dashboard_tables()]).
#' @param on_missing Called with a message when a file lacks required columns (the app's `note_load_issue()`).
#' @param relabel `NULL`, or a function from district names to the names shown.
#' @param he_campus_points,mapdata2_he,he_current_counts,he_sample_titles,he_weekly_new,he_county_context The
#'   campus points ([place_he_campuses()]), the college map table, the counts ([he_map_counts()]) and the county
#'   context ([he_county_context_table()]).
#' @param data_coverage The campus dots' `Data_Coverage`.
#' @param vacancy_rate_shared `TRUE` where the state's college map has a `Vacancy_Rate_Shared` column (the campus
#'   dots get `FALSE`); `FALSE` leaves the column out.
#' @return `relative_posted_label()`, `first_seen_date()` and `format_he_estimate()` a character vector;
#'   `he_jobs_table()` and `he_campus_map_rows()` a data frame; `k12_history_tables()` a named list.
#' @name dashboard_state_frames
NULL

#' @rdname dashboard_state_frames
#' @export
relative_posted_label <- function(posted, run_date, first_seen = NA) {
  out <- as.character(posted)
  s <- sub("^posted ", "", tolower(trimws(gsub("\\s+", " ", out))))
  exact <- !is.na(s) & grepl("^(today|\\d+ (hour|day|week|month)s? ago)$", s)
  n <- suppressWarnings(as.numeric(sub("^(\\d+).*", "\\1", s)))
  n[s %in% "today"] <- 0
  unit <- ifelse(grepl("week", s), 7, ifelse(grepl("month", s), 30, ifelse(grepl("day", s), 1, 0)))
  out[exact] <- paste("About", format(run_date - n[exact] * unit[exact]))
  more <- !is.na(s) & grepl("^more than \\d+ days? ago$", s)
  if (any(more)) {
    bound <- run_date - as.numeric(sub("^more than (\\d+).*", "\\1", s[more]))
    seen <- suppressWarnings(as.Date(rep_len(first_seen, length(out))[more]))
    bound <- as.Date(ifelse(!is.na(seen) & seen < bound, seen, bound), origin = "1970-01-01")
    out[more] <- paste("Before", format(bound))
  }
  out
}

#' @rdname dashboard_state_frames
#' @export
first_seen_date <- function(district, title, url, segment, lookup) {
  if (is.null(lookup) || !all(c("Segment", "Key", "First_Seen") %in% names(lookup))) return(rep(NA_character_, length(title)))
  lookup <- lookup[lookup$Segment == segment, , drop = FALSE]
  lookup$First_Seen[match(first_seen_key(district, title, url), lookup$Key)]
}

#' @rdname dashboard_state_frames
#' @export
format_he_estimate <- function(est_pay, est_unit, category, institution, year, source, has_posted_pay) {
  book <- !is.na(source) & grepl(" salary book$", source)
  tooltip <- ifelse(book,
                    paste0("Median ", year, " salary of ", sub(" salary book$", "", source), " staff titled ", category,
                           ", ", source),
                    paste0("IPEDS average for full-time ", category, " staff, ", institution))
  format_pay_estimate(est_pay, est_unit, tooltip, has_posted_pay)
}

#' @rdname dashboard_state_frames
#' @export
he_jobs_table <- function(app_dir = ".", first_seen_table = NULL, on_missing = NULL) {
  ccdata <- readxl::read_xlsx(file.path(app_dir, "hedata.xlsx"), guess_max = 1e6)
  # Optional posted-pay columns, padded the same way as combinedclean.csv's.
  for (col in c("Pay_Min", "Pay_Max", "Pay_Unit", "Pay_Text",
                "Est_Pay", "Est_Pay_Unit", "Est_Occupation", "Est_Area", "Est_Year", "Est_Source",
                "Campus_Town", "Campus_County", "Campus_Latitude", "Campus_Longitude", "Place_Basis")) {
    if (!col %in% names(ccdata)) ccdata[[col]] <- NA
  }
  # Typed, so a file written before the placement columns existed still joins.
  for (col in c("Campus_Town", "Campus_County", "Place_Basis")) ccdata[[col]] <- as.character(ccdata[[col]])
  for (col in c("Campus_Latitude", "Campus_Longitude")) ccdata[[col]] <- as.numeric(ccdata[[col]])
  he_run_date <- suppressWarnings(max(as.Date(substr(as.character(ccdata$Archive_Date), 1, 10)), na.rm = TRUE))
  if (!is.finite(he_run_date)) he_run_date <- Sys.Date()
  ccdata <- ccdata %>%
    validate_and_pad_schema(c("Institution", "Title", "Location", "Posted_Date", "Link"), "hedata.xlsx",
                            on_missing = on_missing) %>%
    dplyr::mutate(`Posted Pay` = format_posted_pay(Pay_Min, Pay_Max, Pay_Unit),
                  `Typical pay (est.)` = format_he_estimate(Est_Pay, Est_Pay_Unit, Est_Occupation, Est_Area, Est_Year,
                                                            Est_Source, !is.na(Pay_Min))) %>%
    dplyr::select(Institution, Title, Location, `Posted Pay`, `Typical pay (est.)`, Posted_Date, Link,
                  Pay_Min, Pay_Max, Pay_Unit, Est_Pay, Est_Pay_Unit,
                  Campus_Town, Campus_County, Campus_Latitude, Campus_Longitude, Place_Basis) %>%
    dplyr::arrange(Institution, Title) %>%
    dplyr::mutate(
      Appointment = classify_he_appointment(Title),
      # Home page job-type tables (he_jobtype_weekly_totals.csv makes the same calls).
      .Job_Type = classify_he_job_type(Title),
      .Not_Marked = is.na(classify_work_schedule(Title, he_job_type = .Job_Type)),
      Posted_Date = format_posted_or_listed_date(Posted_Date),
      Posted_Date = fill_first_seen(Posted_Date, Institution, Title, Link, "HE", lookup = first_seen_table),
      Posted_Date = relative_posted_label(Posted_Date, he_run_date,
                                          first_seen_date(Institution, Title, Link, "HE", lookup = first_seen_table))
    ) %>%
    dplyr::rename(`Posted / listed` = Posted_Date)
  ccdata$Link <- paste0('<a href="', ccdata$Link, '" target="_blank">', ccdata$Link, '</a>')
  ccdata
}

#' @rdname dashboard_state_frames
#' @export
k12_history_tables <- function(app_dir = ".", on_missing = NULL, relabel = NULL) {
  p <- function(f) file.path(app_dir, f)
  rl <- if (is.null(relabel)) identity else relabel
  k12_district_weekly_totals <- utils::read.csv(p("k12_district_weekly_totals.csv"), fileEncoding = "UTF-8") %>%
    validate_and_pad_schema(c("District", "Archive_Date", "n", "n_not_marked"), "k12_district_weekly_totals.csv",
                            on_missing = on_missing) %>%
    dplyr::mutate(Archive_Date = as.Date(Archive_Date))
  if (!is.null(relabel)) {
    k12_district_weekly_totals <- k12_district_weekly_totals %>%
      dplyr::mutate(District = rl(District)) %>%
      dplyr::group_by(District, Archive_Date) %>%
      dplyr::summarise(n = sum(n), n_not_marked = sum(n_not_marked), .groups = "drop")
  }
  k12_district_weekly_totals <- latest_snapshot_per_week(k12_district_weekly_totals)

  job_duration_spells <- if (file.exists(p("job_duration_spells.csv"))) {
    relabel_spell_status(utils::read.csv(p("job_duration_spells.csv"), fileEncoding = "UTF-8", stringsAsFactors = FALSE))
  } else {
    data.frame()
  }
  if (!is.null(relabel) && "District" %in% names(job_duration_spells)) {
    job_duration_spells <- dplyr::mutate(job_duration_spells, District = rl(District))
  }

  k12nowsum <- utils::read.csv(p("allnow.csv"), fileEncoding = "UTF-8") %>%
    validate_and_pad_schema(c("Broad_Category", "Sum", "District"), "allnow.csv", on_missing = on_missing)
  if (!is.null(relabel)) {
    k12nowsum <- k12nowsum %>%
      dplyr::mutate(District = rl(District)) %>%
      dplyr::group_by(Broad_Category, District) %>%
      dplyr::summarise(Sum = sum(Sum), .groups = "drop")
  }
  k12nowsum <- k12nowsum %>%
    dplyr::mutate(Broad_Category = dplyr::recode(Broad_Category, !!!K12_SHORT_CATEGORY_LABELS),
                  District = stringr::str_squish(iconv(District, from = "", to = "UTF-8"))) %>%
    dplyr::filter(Broad_Category != "Other")

  k12_history <- utils::read.csv(p("k12jobanalysis.csv"), fileEncoding = "UTF-8") %>%
    validate_and_pad_schema(c("title", "Archive_Date", "location", "District", "Posting_ID"), "k12jobanalysis.csv",
                            on_missing = on_missing) %>%
    dplyr::mutate(Archive_Date = as.Date(Archive_Date))
  if (!is.null(relabel)) k12_history <- dplyr::mutate(k12_history, District = rl(District))
  k12_history <- latest_snapshot_per_week(k12_history)

  # Teacher postings on the latest run, one per Posting_ID.
  k12_teacher_current_counts <- k12_history %>%
    dplyr::filter(Archive_Date == max(Archive_Date)) %>%
    dplyr::distinct(District, Posting_ID) %>%
    dplyr::count(District, name = "TeacherCurrentCount")

  # The K-12 trend lines (allsum.csv): short category labels, "Other" left out, the week's last run, and every
  # category x week x district filled with 0 -- a week with no postings in a category has no row in the file, and
  # geom_line() would draw straight through the gap as if the count never dropped. Was in each app.R (2026-12-09).
  k12sum <- utils::read.csv(p("allsum.csv"), fileEncoding = "UTF-8") %>%
    validate_and_pad_schema(c("Broad_Category", "Archive_Date", "District", "sum"), "allsum.csv", on_missing = on_missing)
  if (!is.null(relabel)) {
    k12sum <- k12sum %>%
      dplyr::mutate(District = rl(stringr::str_squish(as.character(District)))) %>%
      dplyr::group_by(Broad_Category, Archive_Date, District) %>%
      dplyr::summarise(sum = sum(sum), .groups = "drop") %>%
      dplyr::mutate(Broad_Category = dplyr::recode(Broad_Category, !!!K12_SHORT_CATEGORY_LABELS))
  } else {
    k12sum <- dplyr::mutate(k12sum, District = stringr::str_squish(as.character(District)),
                            Broad_Category = dplyr::recode(Broad_Category, !!!K12_SHORT_CATEGORY_LABELS))
  }
  k12sum <- dplyr::filter(k12sum, Broad_Category != "Other")
  k12sum$Archive_Date <- as.Date(k12sum$Archive_Date)
  k12sum <- latest_snapshot_per_week(k12sum) %>%
    tidyr::complete(Broad_Category, Archive_Date, District, fill = list(sum = 0))

  list(k12_district_weekly_totals = k12_district_weekly_totals, job_duration_spells = job_duration_spells,
       k12nowsum = k12nowsum, k12_history = k12_history, k12_teacher_current_counts = k12_teacher_current_counts,
       k12sum = k12sum)
}

# The K-12 categories' short labels on the dashboard's charts and tables.
K12_SHORT_CATEGORY_LABELS <- c(
  "English Language Arts Secondary" = "Engl. LA", "Secondary Social Studies" = "Soc. St.",
  "Special Education - General" = "SpEd - General", "Special Education - Resource/Life Skills" = "SpEd - Resource/LS",
  "CTE - Trades, Ag & Technical" = "CTE - Trades/Ag", "CTE - Business & Family Sciences" = "CTE - Biz/Family")

#' @rdname dashboard_state_frames
#' @export
he_campus_map_rows <- function(he_campus_points, mapdata2_he, he_current_counts, he_sample_titles, he_weekly_new,
                               he_county_context, data_coverage = "Full", vacancy_rate_shared = TRUE) {
  out <- he_campus_points %>%
    dplyr::transmute(Name = .Map_Name, Campus_Of = Institution, Longitude = Campus_Longitude,
                     Latitude = Campus_Latitude, County = Campus_County,
                     Link = mapdata2_he$Link[match(Institution, mapdata2_he$Name)]) %>%
    dplyr::left_join(he_current_counts, by = c(Name = "Institution")) %>%
    dplyr::left_join(he_sample_titles, by = c(Name = "Institution")) %>%
    dplyr::left_join(he_weekly_new, by = c(Name = "Institution")) %>%
    dplyr::left_join(he_county_context, by = "County") %>%
    dplyr::mutate(CurrentCount = dplyr::coalesce(CurrentCount, 0L), WeeklyNew = dplyr::coalesce(WeeklyNew, 0L),
                  SampleTitles = dplyr::coalesce(SampleTitles, ""), Type = "Higher Ed Institution",
                  Data_Coverage = as.character(data_coverage), Vacancy_Rate_Shared = FALSE,
                  Campus_Note = paste0("A campus or site of ", Campus_Of,
                                       ". Its salary, vacancy and enrollment figures are on the ", Campus_Of, " dot."))
  if (!vacancy_rate_shared) out$Vacancy_Rate_Shared <- NULL
  out
}
