# Toyland's weekly K-12 and college runs: thin wrappers passing out_dir paths and offline OEWS wages to the
# package's stage functions (scrape_k12() + build_k12(), scrape_he() + run_he()). Everything defined here is checked by
# test-toy-state.R.
#
# Needs: library(edjobs), and state_config.R sourced with `toy_dir` set.

toy_k12_run <- function(out_dir, run_date, session_factory = NULL) {
  cfg <- current_state_config()
  cfg$app_dir <- file.path(out_dir, "app")
  cfg$k12$archive_dir <- file.path(out_dir, "Archivek12_Data")
  registry <- read_k12_registry(toy_registry_csv)
  frames <- scrape_k12(cfg, registry, session_factory = session_factory, envir = asNamespace("edjobs"),
                       log_path = file.path(out_dir, "scrape_log.csv"))
  oews <- utils::read.csv(file.path(toy_dir, "oews_role_wages.csv"),
                          colClasses = c(Area_Code = "character", SOC = "character", Year = "character"))
  out <- build_k12(frames, config = cfg, registry = registry, run_date = run_date, oews_wages = oews)
  invisible(out$combinedclean)
}

toy_he_run <- function(out_dir, run_date) {
  cfg <- current_state_config()
  cfg$app_dir <- file.path(out_dir, "app")
  cfg$he$archive_dir <- file.path(out_dir, "Archived_HE_Data")
  registry <- read_he_registry(toy_he_registry_csv)
  frames <- scrape_he(cfg, registry, envir = asNamespace("edjobs"),
                      log_path = file.path(out_dir, "scrape_log.csv"),
                      source = "he_institution_registry.csv")
  out <- run_he(frames, config = cfg, registry = registry, run_date = run_date)
  invisible(out$hedata)
}
