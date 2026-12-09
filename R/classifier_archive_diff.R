#' Every archived title whose bucket a classifier change moves
#'
#' The review for any change to the classifier (`R/k12_he_classification.R`): runs the classifier at an edjobs ref
#' (`base`, by default the state's pin `v<EDJOBS_VERSION>`) and the one in an edjobs working tree (`edjobs_dir`) over
#' every distinct title in the state's raw archives (`Archivek12_Data/*.csv|xlsx`, `Archived_HE_Data/*.xlsx`), and
#' lists every title whose bucket moves. Unit tests and the golden set cover only the titles someone thought of; this
#' covers every title the pipeline has seen (on 2026-11-08 it was the only check that caught a "Bus Paraprofessional"
#' rule also taking "Bus Driver/Classroom Paraprofessional"). Read every line: each move should be one you meant.
#' Moved from the states' identical `scripts/classifier_archive_diff.R` (2026-12-09), which now calls this.
#'
#' @param edjobs_dir An edjobs git checkout holding the changed classifier.
#' @param base The edjobs git ref to compare against. Default: `v` + the state's `EDJOBS_VERSION`.
#' @param also Other state repos whose archives are read too.
#' @param out A CSV path to write the moves to, or `NULL`.
#' @param repo The state repo (the working directory).
#' @param new_ref The edjobs git ref of the changed classifier. Default: the checkout's working tree.
#' @return The moves (`kind`, `title`, `old`, `new`; `NULL` when none), invisibly, after printing them.
#' @export
classifier_archive_diff <- function(edjobs_dir = "../edjobs", base = NULL, also = NULL, out = NULL, repo = ".",
                                    new_ref = NULL) {
  if (is.null(base)) base <- paste0("v", trimws(readLines(file.path(repo, "EDJOBS_VERSION"), warn = FALSE)[1]))
  old_env <- new.env(); sys.source(edjobs_classifier_at(edjobs_dir, base), envir = old_env)
  new_env <- new.env()
  sys.source(if (is.null(new_ref)) file.path(edjobs_dir, CLASSIFIER_PATH) else edjobs_classifier_at(edjobs_dir, new_ref),
             envir = new_env)
  roots <- c(repo, also)
  k12 <- archive_titles(file.path(roots, "Archivek12_Data"), "\\.(csv|xlsx)$", "title")
  he <- archive_titles(file.path(roots, "Archived_HE_Data"), "\\.xlsx$", "title")
  moves <- classifier_moves(old_env, new_env, k12$titles, he$titles)

  cat(sprintf("Classifier edjobs %s -> edjobs %s, over %d K-12 titles (%d archives) and %d HE titles (%d archives)%s.\n",
              base, if (is.null(new_ref)) "working tree" else new_ref, length(k12$titles), k12$files, length(he$titles), he$files,
              if (is.null(also)) "" else paste0(", including ", paste(also, collapse = ", "))))
  if (is.null(moves) || nrow(moves) == 0) {
    cat("No title changes bucket.\n")
  } else {
    for (k in unique(moves$kind)) {
      m <- moves[moves$kind == k, ]
      cat(sprintf("\n%s: %d title(s) move\n", k, nrow(m)))
      print(dplyr::count(m, .data$old, .data$new, name = "titles"), row.names = FALSE)
      m <- m[order(m$old, m$new, m$title), ]
      cat(sprintf("  %s  [%s -> %s]\n", substr(gsub("\\s+", " ", m$title), 1, 100), m$old, m$new), sep = "")
    }
  }
  if (!is.null(out)) {
    utils::write.csv(if (is.null(moves)) data.frame(kind = character(), title = character(), old = character(),
                                                    new = character()) else moves,
                     out, row.names = FALSE)
    cat("\nWritten:", out, "\n")
  }
  invisible(moves)
}

CLASSIFIER_PATH <- "R/k12_he_classification.R"

# The classifier file at an edjobs ref, written to a temp file (stops if unreadable).
edjobs_classifier_at <- function(edjobs_dir, ref) {
  f <- tempfile(fileext = ".R")
  if (system2("git", c("-C", edjobs_dir, "show", paste0(ref, ":", CLASSIFIER_PATH)), stdout = f) != 0) {
    stop("Couldn't read ", CLASSIFIER_PATH, " at ", ref, " in ", edjobs_dir, " (pass --edjobs <edjobs checkout>).")
  }
  f
}

# Distinct non-blank values of `column` (any case) in the CSV / xlsx files matching `pattern` in `dirs`.
archive_titles <- function(dirs, pattern, column) {
  files <- list.files(dirs, pattern = pattern, full.names = TRUE)
  titles <- unlist(lapply(files, function(f) {
    x <- if (grepl("\\.csv$", f)) utils::read.csv(f, colClasses = "character", check.names = FALSE)
         else as.data.frame(readxl::read_excel(f))
    col <- grep(paste0("^", column, "$"), names(x), ignore.case = TRUE)[1]
    if (is.na(col)) character(0) else as.character(x[[col]])
  }))
  t <- unique(titles[!is.na(titles) & nzchar(trimws(titles))])
  list(titles = t, files = length(files))
}

#' @rdname classifier_archive_diff
#' @param old_env,new_env Environments holding the two classifiers.
#' @param k12_titles,he_titles The titles to classify.
#' @export
classifier_moves <- function(old_env, new_env, k12_titles, he_titles) {
  one <- function(kind, titles, fn, only = NULL) {
    if (length(titles) == 0) return(NULL)
    old <- get(fn, envir = old_env)(titles)
    new <- get(fn, envir = new_env)(titles)
    keep <- old != new
    if (!is.null(only)) keep <- keep & only(old_env, new_env, titles)
    if (!any(keep)) return(NULL)
    data.frame(kind = kind, title = titles[keep], old = old[keep], new = new[keep], stringsAsFactors = FALSE)
  }
  # Subject only matters where the title is (or becomes) a Teacher posting.
  teacher <- function(o, n, t) get("classify_k12_position", envir = o)(t) == "Teacher" |
    get("classify_k12_position", envir = n)(t) == "Teacher"
  dplyr::bind_rows(
    one("K-12 position", k12_titles, "classify_k12_position"),
    one("K-12 subject (Teacher rows)", k12_titles, "classify_k12_subject", only = teacher),
    one("HE job type", he_titles, "classify_he_job_type"),
    one("HE faculty category", he_titles, "classify_he_faculty_category")
  )
}

#' Arguments of a state's command-line script
#'
#' `--flag value` pairs, as the states' `scripts/*.R` wrappers take them: [script_arg()] gives a flag's value (its
#' first, when repeated), [script_args()] every value of a repeatable flag, and [script_flag()] whether a bare flag
#' (`--apply`) is present.
#' @param flag The flag, with its dashes.
#' @param default Returned when the flag is absent or has no value.
#' @param args The arguments. Default: the script's own.
#' @export
script_arg <- function(flag, default = NULL, args = commandArgs(trailingOnly = TRUE)) {
  i <- match(flag, args)
  if (is.na(i) || i == length(args)) default else args[i + 1]
}

#' @rdname script_arg
#' @export
script_args <- function(flag, args = commandArgs(trailingOnly = TRUE)) {
  v <- args[which(args == flag) + 1]
  v <- v[!is.na(v)]
  if (length(v)) v else NULL
}

#' @rdname script_arg
#' @export
script_flag <- function(flag, args = commandArgs(trailingOnly = TRUE)) flag %in% args
