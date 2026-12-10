# Shared Tier-2 data-quality invariant sweep across state dashboards.
#
# Replaces per-state copies of test-weekly-data-quality.R with one parameterized
# suite that runs on any state's committed app-dir CSVs / XLSX and optional
# root-dir spell / registry files. Every check skips cleanly when an optional
# file or column is absent (e.g. a state's first weeks before spells or
# multi-week history exist).

DQ_DEFAULT_CSVS <- c(
  "combinedclean.csv", "k12jobanalysis.csv", "allsum.csv", "allnow.csv",
  "allsum_he.csv", "allnow_he.csv", "k12_district_weekly_totals.csv",
  "he_institution_weekly_totals.csv", "salarymap2.csv", "salarymap.csv",
  "facultydata.csv", "job_duration_spells.csv", "he_job_duration_spells.csv",
  "data_dictionary.csv"
)

DQ_DEFAULT_K12_SALARY_BANDS <- list(
  Teacher_Avg_Salary = c(20000, 150000),
  Teacher_Base_Salary = c(20000, 150000),
  Teacher_Base_Salary_Prior_Year = c(20000, 150000),
  Teacher_Salary_10th_Pctile = c(2500, 150000),
  Teacher_Salary_90th_Pctile = c(20000, 250000),
  Superintendent_Salary = c(50000, 400000),
  Superintendent_Contract_Days = c(180, 366),
  Teacher_Count = c(0, 5000),
  Total_General_Fund_Expenditure = c(0, 5e8),
  Median_Household_Income = c(20000, 250000),
  Median_Gross_Rent = c(200, 5000)
)

#' State-specific parameters for [check_data_quality()]
#'
#' Holds the bounds, enum sets and optional identity exceptions that vary by
#' state while sharing all invariant logic in [check_data_quality()].
#' @param bbox Numeric length-4 vector `c(lat_min, lat_max, lon_min, lon_max)`
#'   for geographic coordinate checks on `salarymap2.csv` and `salarymap.csv`,
#'   or `NULL` to skip.
#' @param max_k12_fte Upper bound for `Teachers_Total_FTE` in `salarymap2.csv`.
#' @param max_k12_enrollment Upper bound for `Enrollment` in `salarymap2.csv`.
#' @param max_county_population Upper bound for `Population` in `salarymap2.csv`.
#' @param max_he_faculty Upper bound for `Faculty_Count` in `salarymap.csv`.
#' @param max_he_enrollment Upper bound for `Enrollment` in `salarymap.csv`.
#' @param max_enrollment_change Upper bound for `abs(Enrollment_Change_Pct)` in `salarymap.csv`.
#' @param max_population_change Upper bound for `abs(Population_Change_Pct)` in both salary maps.
#' @param other_ceiling_k12 Maximum share of K-12 postings classified as `"Other"`.
#' @param other_ceiling_he Maximum share of HE postings classified as `"Other"`.
#' @param k12_salary_bands Named list of length-2 numeric `c(lo, hi)` vectors for
#'   optional numeric columns in `salarymap2.csv`.
#' @param k12_salary_source_cols Columns checked when `salarymap2.csv$Salary_Source`
#'   is present, or `NULL` to auto-detect (`Teacher_Base_Salary` /
#'   `Superintendent_Salary` when present, otherwise `Teacher_Avg_Salary`).
#' @param allowed_data_coverage Allowed non-NA values in `Data_Coverage`, or `NULL`
#'   to skip enum validation.
#' @param feed_only_coverage Optional named character vector `c(label = ..., platform = ...)`
#'   verifying `salarymap2.csv$Data_Coverage == label` matches
#'   `k12_district_registry.csv$Platform == platform`.
#' @param known_k12_entities Extra non-registry district names allowed in
#'   `salarymap2.csv` (for example feed-only schools/charters).
#' @param identity_method_pattern Regular expression matching valid
#'   `Posting_Identity_Method` values, or `NULL` for the shared default pattern
#'   (augmented with `current_state_config()$feed$short_name` when set).
#' @param k12_history_unique_id Check `Posting_ID` uniqueness within `"all"` weeks
#'   or only `"latest"` week of `k12jobanalysis.csv`.
#' @param check_app Logical; verify `app.R` category color palettes and collapse maps.
#' @return A list of class `edjobs_data_quality_spec`.
#' @export
data_quality_spec <- function(bbox = NULL,
                              max_k12_fte = 6000,
                              max_k12_enrollment = 100000,
                              max_county_population = 1500000,
                              max_he_faculty = 5000,
                              max_he_enrollment = 60000,
                              max_enrollment_change = 1.5,
                              max_population_change = 0.5,
                              other_ceiling_k12 = 0.08,
                              other_ceiling_he = 0.08,
                              k12_salary_bands = DQ_DEFAULT_K12_SALARY_BANDS,
                              k12_salary_source_cols = NULL,
                              allowed_data_coverage = NULL,
                              feed_only_coverage = NULL,
                              known_k12_entities = character(0),
                              identity_method_pattern = NULL,
                              k12_history_unique_id = c("all", "latest"),
                              check_app = TRUE) {
  k12_history_unique_id <- match.arg(k12_history_unique_id)
  if (!is.null(bbox)) stopifnot(is.numeric(bbox), length(bbox) == 4)
  if (!is.null(feed_only_coverage)) {
    stopifnot(all(c("label", "platform") %in% names(feed_only_coverage)))
  }
  structure(list(
    bbox = bbox,
    max_k12_fte = max_k12_fte,
    max_k12_enrollment = max_k12_enrollment,
    max_county_population = max_county_population,
    max_he_faculty = max_he_faculty,
    max_he_enrollment = max_he_enrollment,
    max_enrollment_change = max_enrollment_change,
    max_population_change = max_population_change,
    other_ceiling_k12 = other_ceiling_k12,
    other_ceiling_he = other_ceiling_he,
    k12_salary_bands = k12_salary_bands,
    k12_salary_source_cols = k12_salary_source_cols,
    allowed_data_coverage = allowed_data_coverage,
    feed_only_coverage = feed_only_coverage,
    known_k12_entities = as.character(known_k12_entities),
    identity_method_pattern = identity_method_pattern,
    k12_history_unique_id = k12_history_unique_id,
    check_app = isTRUE(check_app)
  ), class = "edjobs_data_quality_spec")
}

dq_row <- function(check, status, detail = "") {
  data.frame(check = check, status = status, detail = detail, stringsAsFactors = FALSE)
}

dq_read_csv <- function(path) {
  if (!file.exists(path)) return(NULL)
  df <- utils::read.csv(path, stringsAsFactors = FALSE)
  df[, setdiff(names(df), "X"), drop = FALSE]
}

dq_read_xlsx <- function(path) {
  if (!file.exists(path)) return(NULL)
  as.data.frame(readxl::read_xlsx(path, guess_max = 1e6))
}

dq_in_band <- function(x, lo, hi) all(is.na(x) | (x >= lo & x <= hi))

dq_nonempty <- function(x) !is.na(x) & nzchar(trimws(as.character(x)))

dq_classification_mismatches <- function(got, want, title) {
  same <- (is.na(got) & is.na(want)) | (!is.na(got) & !is.na(want) & got == want)
  bad <- !same
  if (!any(bad)) return("")
  x <- unique(data.frame(title = title[bad], committed = got[bad], classifier = want[bad],
                         stringsAsFactors = FALSE))
  paste(sum(bad), "rows differ, e.g.:",
        paste(utils::head(sprintf("'%s': %s -> %s", x$title, x$committed, x$classifier), 8),
              collapse = " | "))
}

dq_check_nan_inf <- function(app_dir, csvs = DQ_DEFAULT_CSVS) {
  present <- csvs[file.exists(file.path(app_dir, csvs))]
  if (length(present) == 0) {
    return(list(
      dq_row("no committed CSV has a NaN or Inf in a numeric cell", "skip", "no output CSVs found"),
      dq_row("no committed CSV has a literal 'NaN' / 'Inf' / 'NA%' string in a character cell", "skip", "no output CSVs found")
    ))
  }
  num_bad <- character(0)
  chr_bad <- character(0)
  for (f in present) {
    df <- dq_read_csv(file.path(app_dir, f))
    num <- df[vapply(df, is.numeric, logical(1))]
    v <- unlist(num, use.names = FALSE)
    n_bad <- sum(is.nan(v) | is.infinite(v))
    if (n_bad > 0) num_bad <- c(num_bad, sprintf("%s (%d)", f, n_bad))

    chr <- df[vapply(df, is.character, logical(1))]
    hits <- vapply(chr, function(col) any(trimws(col) %in% c("NaN", "Inf", "-Inf", "NA%")), logical(1))
    if (any(hits)) chr_bad <- c(chr_bad, sprintf("%s (%s)", f, paste(names(hits)[hits], collapse = ", ")))
  }
  list(
    if (length(num_bad) == 0) dq_row("no committed CSV has a NaN or Inf in a numeric cell", "pass")
    else dq_row("no committed CSV has a NaN or Inf in a numeric cell", "fail", paste(num_bad, collapse = "; ")),
    if (length(chr_bad) == 0) dq_row("no committed CSV has a literal 'NaN' / 'Inf' / 'NA%' string in a character cell", "pass")
    else dq_row("no committed CSV has a literal 'NaN' / 'Inf' / 'NA%' string in a character cell", "fail", paste(chr_bad, collapse = "; "))
  )
}

dq_check_counts <- function(app_dir) {
  files <- c("k12_district_weekly_totals.csv", "he_institution_weekly_totals.csv",
             "allsum.csv", "allsum_he.csv", "allnow.csv", "allnow_he.csv")
  if (!any(file.exists(file.path(app_dir, files)))) {
    return(list(dq_row("weekly posting counts are non-negative integers", "skip", "count files not found")))
  }
  bad <- character(0)
  for (f in c("k12_district_weekly_totals.csv", "he_institution_weekly_totals.csv")) {
    d <- dq_read_csv(file.path(app_dir, f))
    if (!is.null(d) && !all(d$n >= 0 & d$n == as.integer(d$n))) bad <- c(bad, f)
  }
  for (f in c("allsum.csv", "allsum_he.csv")) {
    d <- dq_read_csv(file.path(app_dir, f))
    if (!is.null(d) && !all(d$sum >= 0)) bad <- c(bad, f)
  }
  for (f in c("allnow.csv", "allnow_he.csv")) {
    d <- dq_read_csv(file.path(app_dir, f))
    if (!is.null(d) && !all(d$Sum >= 0)) bad <- c(bad, f)
  }
  list(
    if (length(bad) == 0) dq_row("weekly posting counts are non-negative integers", "pass")
    else dq_row("weekly posting counts are non-negative integers", "fail", paste("negative or non-integer counts in:", paste(bad, collapse = ", ")))
  )
}

dq_check_k12_salary_bands <- function(d2, spec) {
  if (is.null(d2)) return(dq_row("salarymap2.csv (K-12): salary / staffing / context columns are in a plausible band", "skip", "salarymap2.csv not found"))
  bad <- character(0)
  bands <- spec$k12_salary_bands
  bands$Teachers_Total_FTE <- c(0, spec$max_k12_fte)
  bands$Enrollment <- c(0, spec$max_k12_enrollment)
  bands$Population <- c(0, spec$max_county_population)
  for (col in intersect(names(bands), names(d2))) {
    if (!dq_in_band(d2[[col]], bands[[col]][1], bands[[col]][2])) bad <- c(bad, col)
  }
  if (all(c("Teacher_Salary_10th_Pctile", "Teacher_Avg_Salary", "Teacher_Salary_90th_Pctile") %in% names(d2))) {
    b <- d2[!is.na(d2$Teacher_Salary_10th_Pctile) & !is.na(d2$Teacher_Avg_Salary) & !is.na(d2$Teacher_Salary_90th_Pctile), , drop = FALSE]
    if (nrow(b) > 0 && !all(b$Teacher_Salary_10th_Pctile <= b$Teacher_Avg_Salary & b$Teacher_Avg_Salary <= b$Teacher_Salary_90th_Pctile)) {
      bad <- c(bad, "10th <= avg <= 90th")
    }
  }
  if (length(bad) == 0) dq_row("salarymap2.csv (K-12): salary / staffing / context columns are in a plausible band", "pass")
  else dq_row("salarymap2.csv (K-12): salary / staffing / context columns are in a plausible band", "fail", paste(bad, collapse = ", "))
}

dq_check_salary_source <- function(d2, dh, spec) {
  if (is.null(d2) && is.null(dh)) return(dq_row("salary source is named only where that source gave a salary", "skip", "salarymap files not found"))
  bad <- character(0)
  if (!is.null(d2) && "Salary_Source" %in% names(d2)) {
    cols <- spec$k12_salary_source_cols
    if (is.null(cols)) {
      cols <- if ("Teacher_Base_Salary" %in% names(d2)) c("Teacher_Base_Salary", "Superintendent_Salary") else "Teacher_Avg_Salary"
    }
    cols <- intersect(cols, names(d2))
    if (length(cols) > 0) {
      has_any_sal <- Reduce(`|`, lapply(cols, function(col) !is.na(d2[[col]])))
      miss <- d2$District[dq_nonempty(d2$Salary_Source) & !has_any_sal]
      if (length(miss) > 0) bad <- c(bad, paste("K-12:", paste(miss, collapse = "; ")))
    }
  }
  if (!is.null(dh) && all(c("Salary_Source", "Faculty_Avg_Salary") %in% names(dh))) {
    miss <- dh$Name[dq_nonempty(dh$Salary_Source) & is.na(dh$Faculty_Avg_Salary)]
    if (length(miss) > 0) bad <- c(bad, paste("HE:", paste(miss, collapse = "; ")))
  }
  if (length(bad) == 0) dq_row("salary source is named only where that source gave a salary", "pass")
  else dq_row("salary source is named only where that source gave a salary", "fail", paste(bad, collapse = " | "))
}

dq_check_proportions <- function(d2, dh, spec) {
  if (is.null(d2) && is.null(dh)) return(dq_row("percentage / rate columns are stored as proportions in [0, 1]", "skip", "salarymap files not found"))
  bad <- character(0)
  if (!is.null(d2)) {
    for (col in intersect(c("Mining_Employment_Share", "Child_Poverty_Rate", "Free_Reduced_Lunch_Share"), names(d2))) {
      if (!dq_in_band(d2[[col]], 0, 1)) bad <- c(bad, paste("salarymap2", col))
    }
    if (all(c("Child_Poverty_Low", "Child_Poverty_Rate", "Child_Poverty_High") %in% names(d2))) {
      ok <- is.na(d2$Child_Poverty_Rate) | (d2$Child_Poverty_Low >= 0 & d2$Child_Poverty_Low <= d2$Child_Poverty_Rate &
                                            d2$Child_Poverty_Rate <= d2$Child_Poverty_High & d2$Child_Poverty_High <= 1)
      if (!all(ok %in% TRUE)) bad <- c(bad, "salarymap2 Child_Poverty bounds")
    }
    for (col in intersect(c("Median_Household_Income_MOE", "Median_Gross_Rent_MOE", "Mining_Employment_Share_MOE"), names(d2))) {
      if (!all(is.na(d2[[col]]) | d2[[col]] >= 0)) bad <- c(bad, paste("salarymap2", col, "< 0"))
    }
    if ("Mining_Employment_Share_MOE" %in% names(d2) && !all(is.na(d2$Mining_Employment_Share_MOE) | d2$Mining_Employment_Share_MOE <= 1)) {
      bad <- c(bad, "salarymap2 mining MOE > 1")
    }
    if ("Population_Change_Pct" %in% names(d2) && !all(is.na(d2$Population_Change_Pct) | abs(d2$Population_Change_Pct) <= spec$max_population_change)) {
      bad <- c(bad, "salarymap2 Population_Change_Pct")
    }
  }
  if (!is.null(dh)) {
    for (col in intersect(c("Mining_Employment_Share", "Pell_Recipient_Share"), names(dh))) {
      if (!dq_in_band(dh[[col]], 0, 1)) bad <- c(bad, paste("salarymap", col))
    }
    if ("Enrollment_Change_Pct" %in% names(dh) && !all(is.na(dh$Enrollment_Change_Pct) | abs(dh$Enrollment_Change_Pct) <= spec$max_enrollment_change)) {
      bad <- c(bad, "salarymap Enrollment_Change_Pct")
    }
    if ("Population_Change_Pct" %in% names(dh) && !all(is.na(dh$Population_Change_Pct) | abs(dh$Population_Change_Pct) <= spec$max_population_change)) {
      bad <- c(bad, "salarymap Population_Change_Pct")
    }
  }
  if (length(bad) == 0) dq_row("percentage / rate columns are stored as proportions in [0, 1]", "pass")
  else dq_row("percentage / rate columns are stored as proportions in [0, 1]", "fail", paste(bad, collapse = "; "))
}

dq_check_salary_maps <- function(app_dir, spec) {
  d2 <- dq_read_csv(file.path(app_dir, "salarymap2.csv"))
  dh <- dq_read_csv(file.path(app_dir, "salarymap.csv"))

  he_band_res <- if (is.null(dh)) {
    dq_row("salarymap.csv (HE): faculty salary / count columns are in a plausible band", "skip", "salarymap.csv not found")
  } else {
    bad <- character(0)
    he_bands <- list(
      Faculty_Avg_Salary = c(15000, 250000),
      Faculty_Avg_Salary_Professor = c(20000, 300000),
      Faculty_Count = c(0, spec$max_he_faculty),
      Enrollment = c(0, spec$max_he_enrollment)
    )
    for (col in intersect(names(he_bands), names(dh))) {
      if (!dq_in_band(dh[[col]], he_bands[[col]][1], he_bands[[col]][2])) bad <- c(bad, col)
    }
    if (length(bad) == 0) dq_row("salarymap.csv (HE): faculty salary / count columns are in a plausible band", "pass")
    else dq_row("salarymap.csv (HE): faculty salary / count columns are in a plausible band", "fail", paste(bad, collapse = ", "))
  }

  bbox_res <- if (is.null(spec$bbox)) {
    dq_row("Latitude / Longitude put every mapped entity inside the state's bounding box", "skip", "no bbox configured")
  } else {
    bad <- character(0)
    for (pair in list(list(name = "salarymap2.csv", d = d2), list(name = "salarymap.csv", d = dh))) {
      if (is.null(pair$d)) next
      lat <- pair$d$Latitude; lon <- pair$d$Longitude
      ok <- is.na(lat) | is.na(lon) |
        (lat >= spec$bbox[1] & lat <= spec$bbox[2] & lon >= spec$bbox[3] & lon <= spec$bbox[4])
      if (!all(ok)) bad <- c(bad, sprintf("%s: %d outside bbox", pair$name, sum(!ok)))
    }
    if (length(bad) == 0) dq_row("Latitude / Longitude put every mapped entity inside the state's bounding box", "pass")
    else dq_row("Latitude / Longitude put every mapped entity inside the state's bounding box", "fail", paste(bad, collapse = "; "))
  }

  list(dq_check_k12_salary_bands(d2, spec), dq_check_salary_source(d2, dh, spec), he_band_res,
       dq_check_proportions(d2, dh, spec), bbox_res)
}

dq_check_integrity <- function(root_dir, app_dir, spec) {
  cc <- dq_read_csv(file.path(app_dir, "combinedclean.csv"))
  ka <- dq_read_csv(file.path(app_dir, "k12jobanalysis.csv"))
  fd <- dq_read_csv(file.path(app_dir, "facultydata.csv"))
  sm <- dq_read_csv(file.path(app_dir, "salarymap2.csv"))
  wt <- dq_read_csv(file.path(app_dir, "k12_district_weekly_totals.csv"))
  reg_path <- file.path(root_dir, "k12_district_registry.csv")

  cc_res <- if (is.null(cc)) {
    dq_row("combinedclean.csv has no duplicate rows and Posting_ID is unique", "skip", "combinedclean.csv not found")
  } else {
    row_dups <- sum(duplicated(cc))
    dup_ids <- unique(cc$Posting_ID[duplicated(cc$Posting_ID)])
    if (row_dups == 0 && length(dup_ids) == 0) {
      dq_row("combinedclean.csv has no duplicate rows and Posting_ID is unique", "pass")
    } else {
      dq_row("combinedclean.csv has no duplicate rows and Posting_ID is unique", "fail",
             sprintf("row_dups=%d, dup_ids=%s", row_dups, paste(utils::head(dup_ids, 5), collapse = " | ")))
    }
  }

  ka_id_res <- if (is.null(ka)) {
    dq_row("Posting_ID is unique within k12jobanalysis.csv weeks", "skip", "k12jobanalysis.csv not found")
  } else {
    check_df <- if (spec$k12_history_unique_id == "latest") ka[ka$Archive_Date == max(ka$Archive_Date), , drop = FALSE] else ka
    by_week <- split(check_df$Posting_ID, check_df$Archive_Date)
    bad_weeks <- names(by_week)[vapply(by_week, anyDuplicated, integer(1)) != 0]
    if (length(bad_weeks) == 0) dq_row("Posting_ID is unique within k12jobanalysis.csv weeks", "pass")
    else dq_row("Posting_ID is unique within k12jobanalysis.csv weeks", "fail", paste("duplicate Posting_ID on:", paste(bad_weeks, collapse = ", ")))
  }

  cntrl_res <- if (is.null(cc) && is.null(ka)) {
    dq_row("Posting_ID holds no control characters", "skip", "posting files not found")
  } else {
    bad <- character(0)
    if (!is.null(cc) && any(grepl("[[:cntrl:]]", cc$Posting_ID))) bad <- c(bad, "combinedclean.csv")
    if (!is.null(ka) && any(grepl("[[:cntrl:]]", ka$Posting_ID))) bad <- c(bad, "k12jobanalysis.csv")
    if (length(bad) == 0) dq_row("Posting_ID holds no control characters", "pass")
    else dq_row("Posting_ID holds no control characters", "fail", paste(bad, collapse = ", "))
  }

  latest_dup_res <- if (is.null(ka) && is.null(fd)) {
    dq_row("the newest week's k12jobanalysis.csv / facultydata.csv have no byte-identical duplicate rows", "skip", "history files not found")
  } else {
    bad <- character(0)
    for (pair in list(list(name = "k12jobanalysis.csv", d = ka), list(name = "facultydata.csv", d = fd))) {
      if (is.null(pair$d) || nrow(pair$d) == 0) next
      latest <- pair$d[pair$d$Archive_Date == max(pair$d$Archive_Date), , drop = FALSE]
      n_dup <- sum(duplicated(latest))
      if (n_dup > 0) bad <- c(bad, sprintf("%s (%d)", pair$name, n_dup))
    }
    if (length(bad) == 0) dq_row("the newest week's k12jobanalysis.csv / facultydata.csv have no byte-identical duplicate rows", "pass")
    else dq_row("the newest week's k12jobanalysis.csv / facultydata.csv have no byte-identical duplicate rows", "fail", paste(bad, collapse = ", "))
  }

  feed_only_path <- file.path(root_dir, "k12_feed_only_entities.csv")
  orphan_res <- if (is.null(sm) || !file.exists(reg_path)) {
    dq_row("every district in salarymap2.csv is a known K-12 entity", "skip", "salarymap2.csv or k12_district_registry.csv not found")
  } else {
    reg <- utils::read.csv(reg_path, stringsAsFactors = FALSE)
    feed_only <- if (file.exists(feed_only_path)) utils::read.csv(feed_only_path, stringsAsFactors = FALSE)$District else character(0)
    known <- unique(c(reg$District, feed_only, spec$known_k12_entities))
    orphans <- setdiff(unique(sm$District), known)
    if (length(orphans) == 0) dq_row("every district in salarymap2.csv is a known K-12 entity", "pass")
    else dq_row("every district in salarymap2.csv is a known K-12 entity", "fail", paste(orphans, collapse = "; "))
  }

  tie_res <- if (is.null(cc) || is.null(wt)) {
    dq_row("this week's district totals tie out to combinedclean.csv", "skip", "combinedclean.csv or totals not found")
  } else {
    latest <- max(as.Date(wt$Archive_Date))
    this_week <- wt[as.Date(wt$Archive_Date) == latest, c("District", "n"), drop = FALSE]
    cc_sub <- cc[cc$District %in% this_week$District, , drop = FALSE]
    from_cc <- if (nrow(cc_sub) == 0) {
      data.frame(District = character(0), n_cc = integer(0), stringsAsFactors = FALSE)
    } else {
      stats::aggregate(Posting_ID ~ District, data = cc_sub, FUN = function(x) length(unique(x)))
    }
    names(from_cc)[2] <- "n_cc"
    merged <- merge(this_week, from_cc, by = "District", all = TRUE)
    bad <- merged[is.na(merged$n) | is.na(merged$n_cc) | merged$n != merged$n_cc, , drop = FALSE]
    if (nrow(bad) == 0) dq_row("this week's district totals tie out to combinedclean.csv", "pass")
    else dq_row("this week's district totals tie out to combinedclean.csv", "fail",
                paste(utils::capture.output(print(bad, row.names = FALSE)), collapse = "\n"))
  }

  list(cc_res, ka_id_res, cntrl_res, latest_dup_res, orphan_res, tie_res)
}

dq_check_spell_files <- function(root_dir, app_dir, cc) {
  out <- list()
  spell_probs <- character(0)
  checked_spells <- 0L
  for (f in c("posting_spells_k12.csv", "posting_spells_he.csv")) {
    p <- file.path(root_dir, f)
    if (!file.exists(p)) next
    checked_spells <- checked_spells + 1L
    s <- dq_read_csv(p)
    want <- if (f == "posting_spells_k12.csv") classify_k12_position(s$Title, s[["Role_Hint"]]) else classify_he_job_type(s$Title)
    m <- dq_classification_mismatches(s$Position, want, s$Title)
    if (nzchar(m)) spell_probs <- c(spell_probs, paste(f, m))
  }
  out[[length(out) + 1]] <- if (checked_spells == 0L) {
    dq_row("posting spells carry the bucket the current classifier gives their title", "skip", "no posting_spells_*.csv files")
  } else if (length(spell_probs) == 0) {
    dq_row("posting spells carry the bucket the current classifier gives their title", "pass")
  } else {
    dq_row("posting spells carry the bucket the current classifier gives their title", "fail", paste(spell_probs, collapse = " || "))
  }

  k12_sp_path <- file.path(root_dir, "posting_spells_k12.csv")
  out[[length(out) + 1]] <- if (!file.exists(k12_sp_path) || is.null(cc)) {
    dq_row("a posting open on the latest run matches posting_spells_k12.csv", "skip", "posting_spells_k12.csv or combinedclean.csv not found")
  } else {
    s <- dq_read_csv(k12_sp_path)
    latest <- max(cc$Archive_Date)
    cc_l <- cc[cc$Archive_Date == latest, c("Posting_ID", "title", "position"), drop = FALSE]
    s_l <- s[s$Last_Seen == latest, c("Posting_ID", "Title", "Position"), drop = FALSE]
    m <- merge(cc_l, s_l, by = "Posting_ID")
    if (nrow(m) == 0) {
      dq_row("a posting open on the latest run matches posting_spells_k12.csv", "fail", "no overlapping latest-run Posting_ID rows")
    } else {
      off <- m[stringr::str_squish(m$title) != stringr::str_squish(m$Title) | m$position != m$Position, , drop = FALSE]
      if (nrow(off) == 0) dq_row("a posting open on the latest run matches posting_spells_k12.csv", "pass")
      else dq_row("a posting open on the latest run matches posting_spells_k12.csv", "fail",
                  paste(utils::head(paste0(off$title, " [", off$position, "] vs ", off$Title, " [", off$Position, "]"), 5), collapse = " | "))
    }
  }

  js <- dq_read_csv(file.path(app_dir, "job_duration_spells.csv"))
  hs <- dq_read_csv(file.path(app_dir, "he_job_duration_spells.csv"))
  out[[length(out) + 1]] <- if (is.null(js) && is.null(hs)) {
    dq_row("duration-spell dummies agree with the position / job type they encode", "skip", "duration spell files not found")
  } else {
    bad <- character(0)
    if (!is.null(js)) {
      support <- c("Support Services", "Paraprofessional", "Custodial/Maintenance", "Transportation", "Food Services")
      if (!identical(as.integer(js$is_support_staff), as.integer(js$Position %in% support))) bad <- c(bad, "job_duration_spells is_support_staff")
      if (!identical(as.integer(js$is_admin), as.integer(js$Position == "Administration"))) bad <- c(bad, "job_duration_spells is_admin")
    }
    if (!is.null(hs)) {
      if (!identical(as.integer(hs$is_faculty), as.integer(hs$Job_Type == "Instructor/Teacher/Faculty"))) bad <- c(bad, "he_job_duration_spells is_faculty")
      if (!identical(as.integer(hs$is_adjunct), as.integer(hs$Job_Type == "Adjunct/Part-Time Faculty"))) bad <- c(bad, "he_job_duration_spells is_adjunct")
    }
    if (length(bad) == 0) dq_row("duration-spell dummies agree with the position / job type they encode", "pass")
    else dq_row("duration-spell dummies agree with the position / job type they encode", "fail", paste(bad, collapse = ", "))
  }
  out
}

dq_check_enums_and_classifiers <- function(root_dir, app_dir, spec) {
  sm <- dq_read_csv(file.path(app_dir, "salarymap2.csv"))
  smh <- dq_read_csv(file.path(app_dir, "salarymap.csv"))
  cc <- dq_read_csv(file.path(app_dir, "combinedclean.csv"))
  ka <- dq_read_csv(file.path(app_dir, "k12jobanalysis.csv"))
  fd <- dq_read_csv(file.path(app_dir, "facultydata.csv"))
  ah_sum <- dq_read_csv(file.path(app_dir, "allsum_he.csv"))
  ah_now <- dq_read_csv(file.path(app_dir, "allnow_he.csv"))
  he <- dq_read_xlsx(file.path(app_dir, "hedata.xlsx"))
  reg_path <- file.path(root_dir, "k12_district_registry.csv")

  dc_res <- if (is.null(sm) || is.null(spec$allowed_data_coverage)) {
    dq_row("Data_Coverage is one of the documented values", "skip", "salarymap2.csv or allowed_data_coverage missing")
  } else {
    dc <- sm$Data_Coverage
    bad_vals <- setdiff(unique(dc[!is.na(dc)]), spec$allowed_data_coverage)
    probs <- if (length(bad_vals) > 0) paste("unexpected salarymap2:", paste(bad_vals, collapse = ", ")) else character(0)
    if (!is.null(smh) && "Data_Coverage" %in% names(smh)) {
      bad_he <- setdiff(unique(smh$Data_Coverage[!is.na(smh$Data_Coverage)]), spec$allowed_data_coverage)
      if (length(bad_he) > 0) probs <- c(probs, paste("unexpected salarymap:", paste(bad_he, collapse = ", ")))
    }
    if (!is.null(spec$feed_only_coverage) && file.exists(reg_path)) {
      reg <- dq_read_csv(reg_path)
      got <- sort(unique(sm$District[dc %in% spec$feed_only_coverage[["label"]]]))
      want <- sort(unique(reg$District[reg$Platform == spec$feed_only_coverage[["platform"]]]))
      if (!identical(got, want)) probs <- c(probs, "feed-only Data_Coverage does not match registry")
    }
    if (length(probs) == 0) dq_row("Data_Coverage is one of the documented values", "pass")
    else dq_row("Data_Coverage is one of the documented values", "fail", paste(probs, collapse = " | "))
  }

  id_res <- if (is.null(cc) && is.null(ka)) {
    dq_row("Posting_Identity_Method values all describe a known method", "skip", "posting files not found")
  } else {
    m <- unique(c(if (!is.null(cc)) cc$Posting_Identity_Method, if (!is.null(ka)) ka$Posting_Identity_Method))
    m <- m[dq_nonempty(m)]
    rx <- spec$identity_method_pattern
    if (is.null(rx)) {
      cfg <- current_state_config()
      rx <- "url|source (fallback|posting id)|title \\+|stable per-posting id"
      if (!is.null(cfg$feed$short_name) && nzchar(cfg$feed$short_name)) {
        rx <- paste0(rx, "|", cfg$feed$short_name, " fallback")
      }
    }
    bad <- m[!grepl(rx, m, ignore.case = TRUE)]
    if (length(bad) == 0) dq_row("Posting_Identity_Method values all describe a known method", "pass")
    else dq_row("Posting_Identity_Method values all describe a known method", "fail", paste(bad, collapse = " | "))
  }

  faculty_ok <- c("Instructor/Teacher/Faculty", "Adjunct/Part-Time Faculty")
  he_jt_res <- if (all(vapply(list(fd, ah_sum, ah_now), is.null, logical(1)))) {
    dq_row("HE faculty files are scoped to the two faculty Job_Type buckets", "skip", "HE files not found")
  } else {
    bad <- character(0)
    for (pair in list(list(n = "facultydata.csv", d = fd), list(n = "allsum_he.csv", d = ah_sum), list(n = "allnow_he.csv", d = ah_now))) {
      if (is.null(pair$d)) next
      jt <- unique(pair$d$Job_Type)
      jt <- jt[!is.na(jt)]
      extra <- setdiff(jt, faculty_ok)
      if (length(extra) > 0) bad <- c(bad, sprintf("%s: %s", pair$n, paste(extra, collapse = ", ")))
    }
    if (length(bad) == 0) dq_row("HE faculty files are scoped to the two faculty Job_Type buckets", "pass")
    else dq_row("HE faculty files are scoped to the two faculty Job_Type buckets", "fail", paste(bad, collapse = "; "))
  }

  ka_pos_res <- if (is.null(ka)) {
    dq_row("k12jobanalysis.csv holds only Teacher rows", "skip", "k12jobanalysis.csv not found")
  } else {
    pos <- unique(ka$position)
    if (identical(pos, "Teacher")) dq_row("k12jobanalysis.csv holds only Teacher rows", "pass")
    else dq_row("k12jobanalysis.csv holds only Teacher rows", "fail", paste("unexpected position:", paste(pos, collapse = ", ")))
  }

  k12_cls_res <- if (is.null(cc) || is.null(ka)) {
    dq_row("committed K-12 position / Category / Broad_Category equal the current classifier", "skip", "combinedclean.csv or k12jobanalysis.csv not found")
  } else {
    probs <- c(
      dq_classification_mismatches(cc$position, classify_k12_position(cc$title, cc[["Role_Hint"]]), cc$title),
      dq_classification_mismatches(ka$position, classify_k12_position(ka$title, ka[["Role_Hint"]]), ka$title),
      dq_classification_mismatches(ka$Category, classify_k12_subject(ka$title), ka$title),
      dq_classification_mismatches(ka$Broad_Category, classify_k12_broad_category(ka$Category), ka$title)
    )
    probs <- probs[nzchar(probs)]
    if (length(probs) == 0) dq_row("committed K-12 position / Category / Broad_Category equal the current classifier", "pass")
    else dq_row("committed K-12 position / Category / Broad_Category equal the current classifier", "fail", paste(probs, collapse = " || "))
  }

  he_cls_res <- if (is.null(fd)) {
    dq_row("committed HE Job_Type / Category equal the current classifier", "skip", "facultydata.csv not found")
  } else {
    probs <- c(
      dq_classification_mismatches(fd$Job_Type, classify_he_job_type(fd$Title), fd$Title),
      dq_classification_mismatches(fd$Category, classify_he_faculty_category(fd$Title, fd$Location, fd$Institution), fd$Title)
    )
    probs <- probs[nzchar(probs)]
    if (length(probs) == 0) dq_row("committed HE Job_Type / Category equal the current classifier", "pass")
    else dq_row("committed HE Job_Type / Category equal the current classifier", "fail", paste(probs, collapse = " || "))
  }

  other_res <- if (is.null(cc)) {
    dq_row("this week's share of postings in Other stays under ceiling", "skip", "combinedclean.csv not found")
  } else {
    probs <- character(0)
    k12_pos <- classify_k12_position(cc$title, cc[["Role_Hint"]])
    share_k12 <- mean(k12_pos == "Other")
    if (share_k12 > spec$other_ceiling_k12) {
      probs <- c(probs, sprintf("K-12 %.1f%% > %.0f%% (%s)", 100 * share_k12, 100 * spec$other_ceiling_k12,
                                paste(utils::head(unique(cc$title[k12_pos == "Other"]), 5), collapse = " | ")))
    }
    if (!is.null(he)) {
      he_jt <- classify_he_job_type(he$Title)
      share_he <- mean(he_jt == "Other")
      if (share_he > spec$other_ceiling_he) {
        probs <- c(probs, sprintf("HE %.1f%% > %.0f%% (%s)", 100 * share_he, 100 * spec$other_ceiling_he,
                                  paste(utils::head(unique(he$Title[he_jt == "Other"]), 5), collapse = " | ")))
      }
    }
    if (length(probs) == 0) dq_row("this week's share of postings in Other stays under ceiling", "pass")
    else dq_row("this week's share of postings in Other stays under ceiling", "fail", paste(probs, collapse = "; "))
  }

  ph_res <- {
    titles <- list(
      combinedclean = if (!is.null(cc)) cc$title,
      k12jobanalysis = if (!is.null(ka)) ka$title,
      facultydata = if (!is.null(fd)) fd$Title,
      hedata = if (!is.null(he)) he$Title
    )
    titles <- Filter(Negate(is.null), titles)
    if (length(titles) == 0) {
      dq_row("no placeholder board entry ships in any posting-level output", "skip", "no posting files found")
    } else {
      probs <- character(0)
      for (n in names(titles)) {
        hit <- unique(titles[[n]][is_placeholder_posting(titles[[n]])])
        if (length(hit) > 0) probs <- c(probs, paste(n, ":", paste(utils::head(hit, 5), collapse = " | ")))
      }
      if (length(probs) == 0) dq_row("no placeholder board entry ships in any posting-level output", "pass")
      else dq_row("no placeholder board entry ships in any posting-level output", "fail", paste(probs, collapse = "; "))
    }
  }

  c(list(dc_res, id_res, he_jt_res, ka_pos_res, k12_cls_res, he_cls_res, other_res, ph_res),
    dq_check_spell_files(root_dir, app_dir, cc))
}

dq_check_app_categories <- function(app_dir, spec) {
  nm <- "every Broad_Category / Category in summary data has a color and collapse-map entry in app.R"
  if (!spec$check_app || !requireNamespace("shiny", quietly = TRUE) || !file.exists(file.path(app_dir, "app.R"))) {
    return(list(dq_row(nm, "skip", "app.R or shiny not available"),
                dq_row("app.R defines none of the edjobs dashboard constants (a copy would mask the package's)",
                       "skip", "app.R or shiny not available")))
  }
  old <- getwd(); setwd(app_dir); on.exit(setwd(old), add = TRUE)
  # The files this run wrote, never the set published on the data branch (published_app_dir(), 0.174.0).
  old_data <- Sys.getenv("EDJOBS_APP_DATA", NA)
  Sys.setenv(EDJOBS_APP_DATA = "bundled")
  on.exit(if (is.na(old_data)) Sys.unsetenv("EDJOBS_APP_DATA") else Sys.setenv(EDJOBS_APP_DATA = old_data), add = TRUE)
  env <- new.env(parent = globalenv())
  suppressMessages(suppressWarnings(sys.source("app.R", envir = env)))
  # The palettes are edjobs exports (0.155.0): look them up as the app does, through the attached package.
  app_get <- function(name) get0(name, envir = env, inherits = TRUE)
  probs <- character(0)
  checks <- list(
    list(vals = unique(env$k12sum$Broad_Category), pal = names(app_get("K12_CATEGORY_COLORS_DETAIL")), lbl = "K-12 detail"),
    list(vals = unique(env$k12sum_agg$Broad_Category), pal = names(app_get("K12_CATEGORY_COLORS_AGG")), lbl = "K-12 agg"),
    list(vals = as.character(unique(env$hesum_he$Category)), pal = names(app_get("HE_CATEGORY_COLORS_DETAIL")), lbl = "HE detail"),
    list(vals = as.character(unique(env$hesum_he_agg$Category)), pal = names(app_get("HE_CATEGORY_COLORS_AGG")), lbl = "HE agg")
  )
  for (chk in checks) {
    miss <- setdiff(setdiff(chk$vals, NA), chk$pal)
    if (length(miss) > 0) probs <- c(probs, sprintf("%s: %s", chk$lbl, paste(miss, collapse = ", ")))
  }
  nm_own <- "app.R defines none of the edjobs dashboard constants (a copy would mask the package's)"
  own <- intersect(dashboard_constant_names(), ls(env, all.names = TRUE))
  list(if (length(probs) == 0) dq_row(nm, "pass") else dq_row(nm, "fail", paste(probs, collapse = "; ")),
       if (length(own) == 0) dq_row(nm_own, "pass") else dq_row(nm_own, "fail", paste(own, collapse = ", ")))
}

dq_check_temporal <- function(app_dir) {
  files <- c("combinedclean.csv", "k12jobanalysis.csv", "allsum.csv", "allsum_he.csv",
             "k12_district_weekly_totals.csv", "he_institution_weekly_totals.csv", "facultydata.csv")
  present <- files[file.exists(file.path(app_dir, files))]
  ad_res <- if (length(present) == 0) {
    dq_row("every Archive_Date parses and none is in the future", "skip", "no dated CSVs found")
  } else {
    probs <- character(0)
    for (f in present) {
      d <- dq_read_csv(file.path(app_dir, f))
      ad <- suppressWarnings(as.Date(d$Archive_Date))
      if (any(is.na(ad))) probs <- c(probs, paste(f, "unparseable"))
      if (any(ad > Sys.Date() + 1, na.rm = TRUE)) probs <- c(probs, paste(f, "future date"))
    }
    if (length(probs) == 0) dq_row("every Archive_Date parses and none is in the future", "pass")
    else dq_row("every Archive_Date parses and none is in the future", "fail", paste(probs, collapse = "; "))
  }

  wt <- dq_read_csv(file.path(app_dir, "k12_district_weekly_totals.csv"))
  grow_res <- if (is.null(wt)) {
    dq_row("newest week is not below half the prior week", "skip", "k12_district_weekly_totals.csv not found")
  } else {
    by_wk <- stats::aggregate(n ~ Archive_Date, data = wt, FUN = sum)
    by_wk <- by_wk[order(by_wk$Archive_Date), , drop = FALSE]
    if (nrow(by_wk) < 2) {
      dq_row("newest week is not below half the prior week", "skip", "need >= 2 weeks of history")
    } else {
      newest <- utils::tail(by_wk$n, 1); prior <- utils::tail(by_wk$n, 2)[1]
      if (newest > prior * 0.5) dq_row("newest week is not below half the prior week", "pass")
      else dq_row("newest week is not below half the prior week", "fail", sprintf("newest=%d <= 50%% of prior=%d", newest, prior))
    }
  }
  list(ad_res, grow_res)
}

dq_check_pay_and_refs <- function(app_dir) {
  cc <- dq_read_csv(file.path(app_dir, "combinedclean.csv"))
  he <- dq_read_xlsx(file.path(app_dir, "hedata.xlsx"))
  datasets <- Filter(Negate(is.null), list(K12 = cc, HE = he))

  plaus_res <- if (length(datasets) == 0) {
    dq_row("no posted pay outside PAY_PLAUSIBLE_RANGE ships", "skip", "no posting files found")
  } else {
    probs <- character(0)
    for (n in names(datasets)) {
      d <- datasets[[n]]
      if (!"Pay_Min" %in% names(d)) next
      bad <- is_implausible_pay(d$Pay_Min, d$Pay_Max, d$Pay_Unit)
      if (any(bad)) probs <- c(probs, paste(n, ":", paste(utils::head(d$Pay_Text[bad], 3), collapse = " | ")))
    }
    if (length(probs) == 0) dq_row("no posted pay outside PAY_PLAUSIBLE_RANGE ships", "pass")
    else dq_row("no posted pay outside PAY_PLAUSIBLE_RANGE ships", "fail", paste(probs, collapse = "; "))
  }

  snip_res <- if (length(datasets) == 0) {
    dq_row("every posted amount keeps Pay_Text and unit never stands alone", "skip", "no posting files found")
  } else {
    probs <- character(0)
    for (n in names(datasets)) {
      d <- datasets[[n]]
      if (!"Pay_Min" %in% names(d)) next
      has_pay <- !is.na(d$Pay_Min)
      if (!all(dq_nonempty(d$Pay_Text[has_pay]))) probs <- c(probs, paste(n, "missing Pay_Text"))
      if (!all(is.na(d$Pay_Unit[!has_pay]))) probs <- c(probs, paste(n, "stray Pay_Unit"))
      if (!all(is.na(d$Pay_Max) == is.na(d$Pay_Min))) probs <- c(probs, paste(n, "Pay_Max/Min mismatch"))
    }
    if (length(probs) == 0) dq_row("every posted amount keeps Pay_Text and unit never stands alone", "pass")
    else dq_row("every posted amount keeps Pay_Text and unit never stands alone", "fail", paste(probs, collapse = "; "))
  }

  est_res <- if (length(datasets) == 0) {
    dq_row("pay estimates are hourly or annual, in range, and named", "skip", "no posting files found")
  } else {
    probs <- character(0)
    for (n in names(datasets)) {
      d <- datasets[[n]]
      if (!"Est_Pay" %in% names(d)) next
      has <- !is.na(d$Est_Pay)
      if (!any(has)) next
      if (!all(d$Est_Pay_Unit[has] %in% c("hour", "year"))) probs <- c(probs, paste(n, "bad Est_Pay_Unit"))
      if (!all(!is.na(d$Est_Occupation[has]))) probs <- c(probs, paste(n, "missing Est_Occupation"))
      hourly <- has & d$Est_Pay_Unit %in% "hour"
      annual <- has & d$Est_Pay_Unit %in% "year"
      if (any(hourly) && !all(d$Est_Pay[hourly] >= 7 & d$Est_Pay[hourly] <= 150)) probs <- c(probs, paste(n, "hourly out of range"))
      if (any(annual) && !all(d$Est_Pay[annual] >= 15000 & d$Est_Pay[annual] <= 1500000)) probs <- c(probs, paste(n, "annual out of range"))
    }
    if (length(probs) == 0) dq_row("pay estimates are hourly or annual, in range, and named", "pass")
    else dq_row("pay estimates are hourly or annual, in range, and named", "fail", paste(probs, collapse = "; "))
  }

  rules <- reference_table_rules()
  present_refs <- names(rules)[file.exists(file.path(app_dir, paste0(names(rules), ".csv")))]
  ref_res <- if (length(present_refs) == 0) {
    dq_row("every reference table passes its own rules", "skip", "no reference CSVs found")
  } else {
    probs <- character(0)
    for (name in present_refs) {
      p <- file.path(app_dir, paste0(name, ".csv"))
      err <- reference_table_problem(utils::read.csv(p, stringsAsFactors = FALSE), rules[[name]])
      if (!is.null(err)) probs <- c(probs, paste(name, ":", err))
    }
    if (length(probs) == 0) dq_row("every reference table passes its own rules", "pass")
    else dq_row("every reference table passes its own rules", "fail", paste(probs, collapse = "; "))
  }

  list(plaus_res, snip_res, est_res, ref_res)
}

#' Run the shared Tier-2 data-quality invariant sweep
#'
#' Validates a state dashboard's committed pipeline CSVs / XLSX and optional
#' spell/registry files against all structural, numerical, classifier, temporal,
#' pay and reference-table invariants. Optional files that are not yet present
#' on disk report `"skip"` rather than failing, so both new and multi-year
#' dashboards share one suite.
#' @param spec A [data_quality_spec()] configuring state bounds and enums.
#' @param root_dir Repository root containing `k12_district_registry.csv` and
#'   optional `posting_spells_*.csv`; defaults to `getwd()`.
#' @param app_dir App data directory (relative to `root_dir`, or absolute);
#'   defaults to `current_state_config()$app_dir`.
#' @param stop_on_failure Logical; when `TRUE`, stops with a readable summary if
#'   any invariant fails (useful for CI scripts).
#' @return A data frame with columns `check`, `status` (`"pass"`, `"fail"`,
#'   `"skip"`), and `detail`.
#' @export
check_data_quality <- function(spec = data_quality_spec(), root_dir = NULL, app_dir = NULL,
                               stop_on_failure = FALSE) {
  stopifnot(inherits(spec, "edjobs_data_quality_spec"))
  if (is.null(root_dir)) root_dir <- getwd()
  resolved_app <- run_app_dir(app_dir)
  if (!grepl("^(/|[A-Za-z]:[/\\\\])", resolved_app)) {
    resolved_app <- file.path(root_dir, resolved_app)
  }

  rows <- c(
    dq_check_nan_inf(resolved_app),
    dq_check_counts(resolved_app),
    dq_check_salary_maps(resolved_app, spec),
    dq_check_integrity(root_dir, resolved_app, spec),
    dq_check_enums_and_classifiers(root_dir, resolved_app, spec),
    dq_check_app_categories(resolved_app, spec),
    dq_check_temporal(resolved_app),
    dq_check_pay_and_refs(resolved_app)
  )
  out <- do.call(rbind, rows)
  rownames(out) <- NULL

  failed <- out[out$status == "fail", , drop = FALSE]
  if (isTRUE(stop_on_failure) && nrow(failed) > 0) {
    msg <- paste(sprintf("- %s: %s", failed$check, failed$detail), collapse = "\n")
    stop("Data quality check failed (", nrow(failed), "):\n", msg, call. = FALSE)
  }
  out
}
