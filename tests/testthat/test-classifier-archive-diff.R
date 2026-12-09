# classifier_archive_diff(): two classifiers over a state's archived titles. The classifiers here are four-line
# stand-ins in a throwaway git repo (the review compares whatever R/k12_he_classification.R holds at two refs).
classifier_src <- function(bus_para) c(
  sprintf('classify_k12_position <- function(t) ifelse(grepl("teacher", t, ignore.case = TRUE), "Teacher", ifelse(grepl("para", t, ignore.case = TRUE), "%s", "Other"))', bus_para),
  'classify_k12_subject <- function(t) ifelse(grepl("math", t, ignore.case = TRUE), "Math", "General")',
  'classify_he_job_type <- function(t) ifelse(grepl("professor", t, ignore.case = TRUE), "Faculty", "Staff")',
  'classify_he_faculty_category <- function(t) rep("Other", length(t))')

test_that("classifier_archive_diff() lists each archived title whose bucket moves", {
  skip_if(Sys.which("git") == "", "needs git")
  ed <- withr::local_tempdir(); dir.create(file.path(ed, "R"))
  writeLines(classifier_src("Paraprofessional"), file.path(ed, "R", "k12_he_classification.R"))
  git <- function(...) system2("git", c("-C", ed, "-c", "user.name=t", "-c", "user.email=t@t", ...), stdout = FALSE, stderr = FALSE)
  git("init", "-q"); git("add", "."); git("commit", "-qm", "base"); git("tag", "v1.0.0")
  writeLines(classifier_src("Aide"), file.path(ed, "R", "k12_he_classification.R"))

  st <- withr::local_tempdir()
  writeLines("1.0.0", file.path(st, "EDJOBS_VERSION"))
  dir.create(file.path(st, "Archivek12_Data")); dir.create(file.path(st, "Archived_HE_Data"))
  utils::write.csv(data.frame(Title = c("Bus Paraprofessional", "Math Teacher", "Custodian", "", "Math Teacher")),
                   file.path(st, "Archivek12_Data", "combined_2026-12-01.csv"), row.names = FALSE)
  out <- file.path(st, "moves.csv")
  printed <- capture.output(m <- classifier_archive_diff(edjobs_dir = ed, repo = st, out = out))
  expect_equal(m$title, "Bus Paraprofessional")
  expect_equal(c(m$old, m$new), c("Paraprofessional", "Aide"))
  expect_true(any(grepl("over 3 K-12 titles \\(1 archives\\) and 0 HE titles", printed)))
  expect_equal(nrow(utils::read.csv(out)), 1)
  # Same classifier at both ends: nothing moves.
  printed <- capture.output(m <- classifier_archive_diff(edjobs_dir = ed, base = "HEAD", repo = st))
  git("commit", "-qam", "aide")
  printed <- capture.output(m <- classifier_archive_diff(edjobs_dir = ed, base = "HEAD", repo = st))
  expect_true("No title changes bucket." %in% printed)
  expect_error(suppressWarnings(classifier_archive_diff(edjobs_dir = ed, base = "v9.9.9", repo = st)), "Couldn't read")
})

test_that("classifier_moves() reports subject moves only on Teacher rows", {
  old <- new.env(); new <- new.env()
  eval(parse(text = classifier_src("Paraprofessional")), old)
  eval(parse(text = classifier_src("Paraprofessional")), new)
  new$classify_k12_subject <- function(t) ifelse(grepl("math", t, ignore.case = TRUE), "Mathematics", "General")
  m <- classifier_moves(old, new, c("Math Teacher", "Math Para"), character(0))
  expect_equal(m$title, "Math Teacher")
  expect_equal(m$kind, "K-12 subject (Teacher rows)")
})

test_that("script_arg(), script_args() and script_flag() read --flag value pairs", {
  a <- c("--edjobs", "../e", "--also", "../WY", "--also", "../UT", "--apply", "--out")
  expect_equal(script_arg("--edjobs", args = a), "../e")
  expect_equal(script_arg("--base", "v1", args = a), "v1")
  expect_null(script_arg("--out", args = a))
  expect_equal(script_args("--also", args = a), c("../WY", "../UT"))
  expect_null(script_args("--base", args = a))
  expect_true(script_flag("--apply", args = a))
  expect_false(script_flag("--skip-guard", args = a))
})
