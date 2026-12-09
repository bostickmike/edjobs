#' Vacancy spells for the Vacancy Spells tabs (job_duration_spells.csv, he_job_duration_spells.csv)
#'
#' One row per run of a district's (institution's) title in the accumulated history, with its first and last update,
#' the calendar weeks seen, the days open (first to last update, plus half the gap to the next update when it was
#' gone, as [build_posting_spells()] ends a listing), whether it is still listed, and the shortage flags. A title gone
#' for more than 21 days that comes back starts a new spell. The district's NCES LEAID (institution's IPEDS unit id)
#' comes from the previous file's rows first, then `ids`; a K-12 district still without one takes the first `ids` row
#' whose name starts with it. Moved from the states' `scripts/generate_job_duration_spells.R` and
#' `scripts/generate_he_job_duration_spells.R` (2026-12-09), which now call [write_job_duration_spells()].
#'
#' @param k12 `k12jobanalysis.csv` (District, title, Category, Broad_Category, position, Archive_Date).
#' @param fac `facultydata.csv` (Institution, Title, Category, Job_Type, Archive_Date).
#' @param ids `District` + `NCES_LEAID` (K-12), or `Name` + `IPEDS_UNITID` (higher ed: the state's `salarymap.csv`).
#' @param prior The previous output, or `NULL`.
#' @return The spells, in the file's column order.
#' @export
k12_job_duration_spells <- function(k12, ids, prior = NULL) {
  dist_lookup <- unique(ids[!is.na(ids$NCES_LEAID), c("District", "NCES_LEAID")])
  if (!is.null(prior)) {
    prior_lookup <- unique(prior[!is.na(prior$NCES_LEAID), c("District", "NCES_LEAID")])
    dist_lookup <- dplyr::distinct(dplyr::bind_rows(prior_lookup, dist_lookup), .data$District, .keep_all = TRUE)
  }
  spells <- duration_spell_rows(k12, "District", "title", function(d) dplyr::summarise(d,
    Category = dplyr::first(.data$Category), Broad_Category = dplyr::first(.data$Broad_Category),
    Position = dplyr::first(.data$position), .groups = "keep"))
  names(spells)[names(spells) == "title"] <- "Title"
  spells <- dplyr::left_join(spells, dist_lookup, by = "District")
  # A district named without its suffix ("Three Forks" for "Three Forks Public Schools").
  for (i in which(is.na(spells$NCES_LEAID))) {
    m <- ids$NCES_LEAID[grep(paste0("^", spells$District[i]), ids$District)]
    if (length(m) > 0) spells$NCES_LEAID[i] <- m[1]
  }
  spells <- dplyr::mutate(spells,
    is_stem = ifelse(.data$Broad_Category %in% c("Math", "Science", "CTE - Business & Family Sciences") |
                       grepl("Math|Science|STEM", .data$Category, ignore.case = TRUE), 1L, 0L),
    is_sped = ifelse(grepl("Special Education", .data$Broad_Category) |
                       grepl("Special Education", .data$Category, ignore.case = TRUE), 1L, 0L),
    is_elementary = ifelse(grepl("Elementary", .data$Broad_Category) |
                             grepl("Elementary", .data$Category, ignore.case = TRUE), 1L, 0L),
    is_secondary = ifelse(grepl("Secondary", .data$Broad_Category) |
                            grepl("Secondary|High School|Middle School", .data$Category, ignore.case = TRUE), 1L, 0L),
    is_admin = ifelse(grepl("Admin|Principal|Superintendent", .data$Position, ignore.case = TRUE), 1L, 0L),
    is_support_staff = ifelse(grepl("Support|Paraprofessional|Aide|Custodial|Transportation|Food Services",
                                    .data$Position, ignore.case = TRUE), 1L, 0L))
  spells[c("District", "NCES_LEAID", "Title", "Category", "Broad_Category", "Position", "First_Seen_Date",
           "Last_Seen_Date", "Weeks_Observed", "Estimated_Days_Open", "Status", "is_stem", "is_sped", "is_elementary",
           "is_secondary", "is_admin", "is_support_staff")]
}

#' @rdname k12_job_duration_spells
#' @export
he_job_duration_spells <- function(fac, ids, prior = NULL) {
  inst_lookup <- unique(ids[!is.na(ids$IPEDS_UNITID), c("Name", "IPEDS_UNITID")])
  names(inst_lookup)[1] <- "Institution"
  if (!is.null(prior)) {
    prior_lookup <- unique(prior[!is.na(prior$IPEDS_UNITID), c("Institution", "IPEDS_UNITID")])
    inst_lookup <- dplyr::distinct(dplyr::bind_rows(prior_lookup, inst_lookup), .data$Institution, .keep_all = TRUE)
  }
  spells <- duration_spell_rows(fac, "Institution", "Title", function(d) dplyr::summarise(d,
    Category = dplyr::first(.data$Category), Job_Type = dplyr::first(.data$Job_Type), .groups = "keep"))
  spells <- dplyr::left_join(spells, inst_lookup, by = "Institution")
  spells <- dplyr::mutate(spells,
    is_stem = ifelse(grepl("Math|Science|Engineering|Computing|STEM", .data$Category, ignore.case = TRUE) |
                       .data$Category %in% c("CTE - Trades & Engineering", "CTE - Business & Computing"), 1L, 0L),
    is_health = ifelse(grepl("Health|Nursing", .data$Category, ignore.case = TRUE) |
                         .data$Category == "CTE - Health Sciences", 1L, 0L),
    is_cte = ifelse(grepl("^CTE", .data$Category), 1L, 0L),
    is_adjunct = ifelse(.data$Job_Type == "Adjunct/Part-Time Faculty", 1L, 0L),
    is_faculty = ifelse(.data$Job_Type == "Instructor/Teacher/Faculty", 1L, 0L))
  spells[c("Institution", "IPEDS_UNITID", "Title", "Category", "Job_Type", "First_Seen_Date", "Last_Seen_Date",
           "Weeks_Observed", "Estimated_Days_Open", "Status", "is_stem", "is_health", "is_cte", "is_adjunct", "is_faculty")]
}

DURATION_SPELL_GAP_DAYS <- 21

# The spells of each (entity, title): first/last update, weeks seen, days open, status; `describe` adds the columns
# taken from the spell's first row.
duration_spell_rows <- function(x, entity, title, describe) {
  max_scrape_date <- max(x$Archive_Date, na.rm = TRUE)
  update_dates <- sort(unique(as.Date(x$Archive_Date)))
  half_gap_after <- function(d) {
    nxt <- update_dates[update_dates > as.Date(d)]
    if (length(nxt) == 0) 0 else as.numeric(nxt[1] - as.Date(d)) / 2
  }
  x$obs_date <- as.Date(x$Archive_Date)
  x <- dplyr::arrange(x, .data[[entity]], .data[[title]], .data$obs_date)
  g <- dplyr::group_by(x, .data[[entity]], .data[[title]])
  g <- dplyr::mutate(g, spell_no = cumsum(c(TRUE, diff(as.numeric(.data$obs_date)) > DURATION_SPELL_GAP_DAYS)))
  g <- dplyr::group_by(g, .data[[entity]], .data[[title]], .data$spell_no)
  desc <- describe(g)
  timing <- dplyr::summarise(g,
    First_Seen_Date = min(.data$Archive_Date),
    Last_Seen_Date = max(.data$Archive_Date),
    # Calendar weeks, not snapshots: some weeks had more than one update.
    Weeks_Observed = dplyr::n_distinct(format(.data$obs_date, "%G-%V")),
    Estimated_Days_Open = as.integer(floor(as.numeric(as.Date(max(.data$Archive_Date)) - as.Date(min(.data$Archive_Date))) +
                                           half_gap_after(max(.data$Archive_Date)) + 0.5)),
    Status = ifelse(max(.data$Archive_Date) == max_scrape_date, "Still Active", "Closed / Filled"),
    .groups = "drop")
  out <- dplyr::bind_cols(dplyr::ungroup(desc), timing[setdiff(names(timing), c(entity, title, "spell_no"))])
  as.data.frame(out[setdiff(names(out), "spell_no")], stringsAsFactors = FALSE)
}

#' Write a state's job_duration_spells.csv and he_job_duration_spells.csv
#'
#' Reads the accumulated history in `app_dir`, rebuilds both files with [k12_job_duration_spells()] and
#' [he_job_duration_spells()] (keeping the previous files' ids) and writes them there.
#' @param app_dir The state's app folder.
#' @param leaid_file The file giving each K-12 district's `NCES_LEAID` (MT: `k12_district_registry.csv`; WY:
#'   `<app_dir>/salarymap2.csv`).
#' @param segments Which files: `"k12"`, `"he"` or both.
#' @return The paths written, invisibly.
#' @export
write_job_duration_spells <- function(app_dir, leaid_file = "k12_district_registry.csv", segments = c("k12", "he")) {
  written <- character(0)
  read <- function(f) utils::read.csv(f, stringsAsFactors = FALSE)
  prior <- function(f) if (file.exists(f)) read(f) else NULL
  if ("k12" %in% segments) {
    out <- file.path(app_dir, "job_duration_spells.csv")
    s <- k12_job_duration_spells(read(file.path(app_dir, "k12jobanalysis.csv")), read(leaid_file), prior(out))
    utils::write.csv(s, out, row.names = FALSE, na = "")
    message("Successfully generated ", nrow(s), " vacancy spells to: ", out)
    written <- c(written, out)
  }
  if ("he" %in% segments) {
    out <- file.path(app_dir, "he_job_duration_spells.csv")
    s <- he_job_duration_spells(read(file.path(app_dir, "facultydata.csv")), read(file.path(app_dir, "salarymap.csv")), prior(out))
    utils::write.csv(s, out, row.names = FALSE, na = "")
    message("Successfully generated ", nrow(s), " collegiate vacancy spells to: ", out)
    written <- c(written, out)
  }
  invisible(written)
}
