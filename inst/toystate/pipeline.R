# Toyland's weekly K-12 run: the part of a state's pipeline the package doesn't hold yet. A real state's Rmd does the
# same steps with more sources (WY's K-12 chunks are about 450 lines). Everything defined here is something a third
# state would have to write or copy; README.md lists it, and test-toy-state.R fails when that list changes, so moving
# a step into the package shows up as a shorter list.
#
# Needs: library(edjobs), and state_config.R sourced with `toy_dir` set.

# GAP 1 (was toy_raw_rows()) is edjobs k12_raw_rows() since 0.114.0: one raw row from any board's fetch.

# GAP 2 (was toy_posting_identity()) is edjobs k12_posting_identity() since 0.115.0: a posting's own link, else
# district + board + title + posted date, numbered within the run.

# GAP 3: the weekly K-12 run is scrape_k12() + build_k12(), with Toyland's offline OEWS table and out_dir paths.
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
