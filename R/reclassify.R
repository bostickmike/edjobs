#' The committed history files a rebuild from the raw archives produces
#'
#' Names the K-12 and higher-ed rebuild results by the file each is committed as, in the state's app folder. Every
#' state's `scripts/rebuild_history_from_archive.R` returns this list, so [reclassify_committed_data()] and
#' [rebuild_history_main()] work the same in any state.
#' @param k12 The K-12 rebuild: a list with `combinedclean` and [build_k12_history()]'s tables.
#' @param he The higher-ed rebuild: [build_he_history()]'s tables.
#' @return A named list of data frames (`combinedclean.csv`, `k12jobanalysis.csv`, ...).
#' @export
committed_history_files <- function(k12, he) {
  list("combinedclean.csv" = k12$combinedclean, "k12jobanalysis.csv" = k12$k12jobs,
       "allsum.csv" = k12$allsum, "allnow.csv" = k12$allnow,
       "k12_district_weekly_totals.csv" = k12$k12_district_weekly_totals,
       "k12_jobtype_weekly_totals.csv" = k12$k12_jobtype_weekly_totals,
       "facultydata.csv" = he$facultydata, "allsum_he.csv" = he$allsum_he, "allnow_he.csv" = he$allnow_he,
       "he_institution_weekly_totals.csv" = he$he_institution_weekly_totals,
       "he_jobtype_weekly_totals.csv" = he$he_jobtype_weekly_totals)
}

# What a state's rebuild script calls from edjobs's rebuild entry, defined in the guard's child process (an older pin
# may lack them).
REBUILD_ENTRY_FUNCTIONS <- c("committed_history_files", "rebuild_history_main", "rebuilt_as_text", "script_arg",
                             "script_flag")

# Rows that identify the same record in a committed file and its rebuild (for keeping the committed row order).
HISTORY_ROW_IDENTITY <- list(
  "combinedclean.csv" = c("Posting_ID", "Archive_Date"), "k12jobanalysis.csv" = c("Posting_ID", "Archive_Date"),
  "allsum.csv" = c("Broad_Category", "Archive_Date", "District"), "allnow.csv" = c("Broad_Category", "District"),
  "k12_district_weekly_totals.csv" = c("District", "Archive_Date"),
  "k12_jobtype_weekly_totals.csv" = c("Job_Type", "Archive_Date"),
  "facultydata.csv" = c("Title", "Link", "Archive_Date", "Institution"),
  "allsum_he.csv" = c("Category", "Archive_Date", "Institution", "Job_Type"),
  "allnow_he.csv" = c("Category", "Job_Type", "Institution"),
  "he_institution_weekly_totals.csv" = c("Institution", "Archive_Date"),
  "he_jobtype_weekly_totals.csv" = c("Job_Type", "Archive_Date"))

# A rebuilt table as the committed CSV text (dates formatted, CRLF -> LF).
rebuilt_as_text <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df[] <- lapply(df, function(x) gsub("\r\n", "\n", if (inherits(x, "Date")) format(x) else as.character(x), fixed = TRUE))
  df
}

#' Command-line entry of a state's `scripts/rebuild_history_from_archive.R`
#'
#' Rebuilds the committed history files from the raw archives with the state's `rebuild` function, then: `--rds
#' <path>` saves the list (for [reclassify_committed_data()], which runs this in a child process with another edjobs
#' installed); `--write` overwrites the committed files (disaster recovery; each file's own quoting kept). Prints the
#' row count of each file. Raw archives are never modified.
#' @param rebuild A function of no arguments returning [committed_history_files()].
#' @param app_dir The state's app folder.
#' @param args The script's arguments.
#' @return The rebuilt list, invisibly.
#' @export
rebuild_history_main <- function(rebuild, app_dir, args = commandArgs(trailingOnly = TRUE)) {
  rebuilt <- rebuild()
  rds <- script_arg("--rds", args = args)
  if (!is.null(rds)) saveRDS(rebuilt, rds)
  if (script_flag("--write", args = args)) {
    for (f in names(rebuilt)) {
      path <- file.path(app_dir, f)
      df <- rebuilt_as_text(rebuilt[[f]])
      if (file.exists(path)) write_csv_keep_quoting(df, path) else utils::write.csv(df, path, row.names = FALSE)
    }
    cat("Written:", paste(names(rebuilt), collapse = ", "), "\n")
  }
  cat(sprintf("Rebuilt (edjobs %s): %s\n", utils::packageVersion("edjobs"),
              paste(sprintf("%s %d", names(rebuilt), vapply(rebuilt, NROW, 0L)), collapse = "; ")))
  invisible(rebuilt)
}

#' Bring a state's committed data in line with a new edjobs pin
#'
#' In an edjobs pin PR whose new version changes the classifier (or anything else the history files are built with),
#' rebuilds the committed history files from the raw archives so the pin ships with its data (`test-weekly-data-
#' quality.R` fails until every committed bucket equals what the pinned classifier gives its title). Two passes, each
#' in a child process running the state's `rebuild_script` with `--rds`:
#' 1. Guard: the previous pin (`base`, by default origin/main's `EDJOBS_VERSION`), installed with pak into a temporary
#'    library, must reproduce the committed files exactly. If it doesn't, the rebuild has drifted from the weekly run
#'    and writing it would change more than the classification; it stops (`skip_guard` overrides).
#' 2. The installed edjobs (which must be the new pin, `EDJOBS_VERSION`) rebuilds them; it reports what moved (and,
#'    with an edjobs checkout at `edjobs_dir`, every archived title whose bucket moves, [classifier_archive_diff()])
#'    and, with `apply`, writes the files that change in the committed row order and formats, so the diff shows only
#'    what moved, then runs the `after_apply` scripts (a state's spell refreshers; they run with `apply` even when no
#'    history file changes, since the posting spells read every raw archive and can still move).
#' Moved from the states' `scripts/reclassify_committed_data.R` (Utah's version, 2026-12-09), which now call it.
#' @param apply Write the files (default: dry run).
#' @param base The previous pin (a version, no `v`). Default: origin/main's `EDJOBS_VERSION`.
#' @param skip_guard Skip pass 1, only when its difference is understood and wanted.
#' @param app_dir The state's app folder.
#' @param rebuild_script The state's rebuild script; it must take `--rds <path>` ([rebuild_history_main()]). Apart from
#'   the rebuild entry's own functions, it may call only edjobs functions the previous pin has, since the guard runs it
#'   under that pin.
#' @param after_apply Scripts run (with `Rscript`, from the repo root) after writing.
#' @param edjobs_dir An edjobs git checkout for the archived-title review; skipped when absent.
#' @return The parity of the rebuild against the committed files, invisibly.
#' @export
reclassify_committed_data <- function(apply = FALSE, base = NULL, skip_guard = FALSE, app_dir,
                                      rebuild_script = "scripts/rebuild_history_from_archive.R", after_apply = character(0),
                                      edjobs_dir = "../edjobs") {
  pinned <- trimws(readLines("EDJOBS_VERSION", warn = FALSE)[1])
  if (as.character(utils::packageVersion("edjobs")) != pinned) {
    stop("Install the pinned edjobs first (EDJOBS_VERSION ", pinned, ", installed ", utils::packageVersion("edjobs"),
         "): pak::pak(\"bostickmike/edjobs@v", pinned, "\")")
  }
  if (is.null(base)) base <- trimws(system2("git", c("show", "origin/main:EDJOBS_VERSION"), stdout = TRUE)[1])
  files <- names(HISTORY_ROW_IDENTITY)
  committed <- lapply(stats::setNames(nm = files), function(f)
    utils::read.csv(file.path(app_dir, f), colClasses = "character", check.names = FALSE))
  parity <- function(rebuilt) do.call(rbind, lapply(files, function(f) rebuild_parity_row(f, committed[[f]], rebuilt[[f]])))
  differs <- function(p) nzchar(p$Missing_Cols) | nzchar(p$Extra_Cols) | p$Only_Committed > 0 | p$Only_Rebuilt > 0
  rebuild_in_child <- function(lib = NULL) {
    rds <- tempfile(fileext = ".rds")
    env <- if (is.null(lib)) character(0) else paste0("R_LIBS=", shQuote(paste(c(lib, .libPaths()), collapse = ":")))
    # The guard's child runs an older edjobs, which may not have the rebuild entry (rebuild_history_main() and what it
    # calls, 0.179.0): this version's copies go into the child's global environment, ahead of the attached package.
    defs <- tempfile(fileext = ".R")
    writeLines(unlist(lapply(REBUILD_ENTRY_FUNCTIONS, function(fn)
      c(paste(fn, "<-"), deparse(get(fn, envir = asNamespace("edjobs")), control = "useSource")))), defs)
    expr <- sprintf("source(%s); source(%s)", deparse(defs), deparse(rebuild_script))
    if (system2("Rscript", c("-e", shQuote(expr), "--rds", rds), env = env, stdout = FALSE, stderr = FALSE) != 0) {
      stop(rebuild_script, " failed; run it by hand to see why.")
    }
    readRDS(rds)
  }

  # ---- 1. guard: the previous pin must reproduce the committed data ----
  if (!skip_guard) {
    if (identical(base, pinned)) stop("base is the pinned version (", pinned, "); pass the previous pin (--base)")
    lib <- tempfile("edjobs-base-lib"); dir.create(lib)
    cat("Guard: installing edjobs ", base, " into a temporary library and rebuilding with it...\n", sep = "")
    if (!requireNamespace("pak", quietly = TRUE)) stop("The guard installs the previous pin with pak: install.packages(\"pak\")")
    suppressMessages(pak::pkg_install(paste0("bostickmike/edjobs@v", base), lib = lib, ask = FALSE, upgrade = FALSE,
                                      dependencies = NA))
    g <- parity(rebuild_in_child(lib))
    if (any(differs(g))) {
      print(g[differs(g), c("File", "Committed_Rows", "Rebuilt_Rows", "Missing_Cols", "Extra_Cols", "Only_Committed",
                            "Only_Rebuilt")], row.names = FALSE)
      cat(paste(g$File[differs(g)], substr(g$Example[differs(g)], 1, 400), sep = ": ", collapse = "\n"), "\n")
      stop("The rebuild with edjobs ", base, " doesn't reproduce the committed data, so writing a rebuild would change ",
           "more than the classification. Find out why first; --skip-guard overrides.")
    }
    cat("Guard passed: all", length(files), "files reproduced with edjobs", base, "\n\n")
  } else {
    cat("--skip-guard: not checking that the previous pin reproduces the committed data.\n\n")
  }

  # Every archived title whose bucket the pin moves (not only the titles in the committed history).
  if (dir.exists(file.path(edjobs_dir, ".git")) && !identical(base, pinned)) {
    cat("Titles in the raw archives whose bucket changes (edjobs v", base, " -> v", pinned, "):\n", sep = "")
    tryCatch(classifier_archive_diff(edjobs_dir, base = paste0("v", base), new_ref = paste0("v", pinned)),
             error = function(e) cat("  (skipped: ", conditionMessage(e), ")\n", sep = ""))
    cat("\n")
  }

  # ---- 2. rebuild with the pinned edjobs, and say what moved ----
  cat("Rebuilding with edjobs ", pinned, "...\n", sep = "")
  rebuilt <- rebuild_in_child()
  p <- parity(rebuilt)
  report_history_moves(committed, rebuilt)
  cat("\nFiles that change:\n")
  print(p[differs(p), c("File", "Committed_Rows", "Rebuilt_Rows", "Only_Committed", "Only_Rebuilt")], row.names = FALSE)
  if (!any(differs(p))) {
    cat("Nothing to write: the committed data already matches edjobs ", pinned, ".\n", sep = "")
  } else if (!apply) {
    cat("\nDry run: nothing written. Rerun with --apply to write these files.\n")
  } else {
    for (f in p$File[differs(p)]) {
      write_csv_keep_quoting(in_committed_order(rebuilt[[f]], committed[[f]], HISTORY_ROW_IDENTITY[[f]]),
                             file.path(app_dir, f))
    }
    cat("\nWritten:", paste(p$File[differs(p)], collapse = ", "), "\n")
  }
  if (apply && length(after_apply)) {
    for (s in after_apply) {
      cat("Running ", s, "...\n", sep = "")
      if (system2("Rscript", s) != 0) warning(s, " failed; rerun it by hand.")
    }
  }
  if (apply) cat("Run testthat::test_dir('tests/testthat') and commit the pin with its data.\n")
  invisible(p)
}

# What moved between the committed history and a rebuild: position, category and job-type changes, rows entering or
# leaving the teacher and faculty histories.
report_history_moves <- function(committed, rebuilt) {
  moves <- function(label, old, new, key_cols, cols) {
    m <- merge(old[, c(key_cols, cols)], as.data.frame(lapply(as.data.frame(new)[, c(key_cols, cols)], as.character)),
               by = key_cols, suffixes = c(".old", ".new"))
    for (col in cols) {
      a <- m[[paste0(col, ".old")]]; b <- m[[paste0(col, ".new")]]
      ch <- (is.na(a) != is.na(b)) | (!is.na(a) & !is.na(b) & a != b)
      if (!any(ch)) next
      x <- as.data.frame(dplyr::count(data.frame(from = a[ch], to = b[ch]), .data$from, .data$to, sort = TRUE))
      cat(sprintf("  %s %s: %d rows changed\n", label, col, sum(ch)))
      for (i in seq_len(min(nrow(x), 15))) cat(sprintf("    %4d  %s -> %s\n", x$n[i], x$from[i], x$to[i]))
    }
  }
  cat("\nWhat moved:\n")
  moves("combinedclean.csv", committed[["combinedclean.csv"]], rebuilt[["combinedclean.csv"]], c("Posting_ID", "Archive_Date"), "position")
  moves("k12jobanalysis.csv", committed[["k12jobanalysis.csv"]], rebuilt[["k12jobanalysis.csv"]], c("Posting_ID", "Archive_Date"),
        c("Category", "Broad_Category"))
  moves("facultydata.csv", committed[["facultydata.csv"]], rebuilt[["facultydata.csv"]], c("Link", "Title", "Archive_Date", "Institution"),
        c("Job_Type", "Category"))
  key <- function(d, cols) do.call(paste, c(lapply(as.data.frame(d)[cols], as.character), sep = "\u001f"))
  for (f in c("k12jobanalysis.csv", "facultydata.csv")) {
    cols <- if (f == "k12jobanalysis.csv") c("Posting_ID", "Archive_Date") else c("Link", "Title", "Archive_Date", "Institution")
    a <- key(committed[[f]], cols); b <- key(rebuilt[[f]], cols)
    cat(sprintf("  %s: %d rows leave, %d rows enter (%d -> %d)\n", f, sum(!a %in% b), sum(!b %in% a), length(a), length(b)))
  }
}

#' A rebuilt table in its committed file's row order and formats
#'
#' A row keeps its committed position when its identity matches, a new row goes after the last committed row of its
#' week, and a committed row keeps its own text wherever the rebuild differs only in what the parity check ignores
#' (NA vs "", CRLF vs LF), so a rewritten file's diff shows only what moved.
#' @param new The rebuilt table.
#' @param old The committed table (read as text).
#' @param id_cols The columns that identify a row.
#' @export
in_committed_order <- function(new, old, id_cols) {
  new <- rebuilt_as_text(new)
  k <- function(d) {
    base <- do.call(paste, c(lapply(d[id_cols], as.character), sep = "\u001f"))
    paste(base, stats::ave(seq_along(base), base, FUN = seq_along))   # repeated identities stay distinct
  }
  pos <- match(k(new), k(old))
  same <- function(a, b) {
    norm <- function(x) { x <- gsub("\r\n", "\n", x, fixed = TRUE); x[is.na(x) | x == ""] <- "<NA>"; x }
    norm(a) == norm(b)
  }
  hit <- which(!is.na(pos))
  for (col in intersect(names(new), names(old))) {
    keep <- hit[same(new[[col]][hit], old[[col]][pos[hit]])]
    new[[col]][keep] <- old[[col]][pos[keep]]
  }
  if ("Archive_Date" %in% id_cols) {
    last_of_week <- tapply(seq_len(nrow(old)), old$Archive_Date, max)
    pos[is.na(pos)] <- unname(last_of_week[new$Archive_Date[is.na(pos)]]) + 0.5
  }
  pos[is.na(pos)] <- Inf
  new[order(pos, seq_along(pos)), c(names(old)[names(old) %in% names(new)], setdiff(names(new), names(old))), drop = FALSE]
}
