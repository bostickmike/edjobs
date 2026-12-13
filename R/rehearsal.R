# A local rehearsal of a state's weekly data refresh: the data steps of this package's reusable workflow
# (.github/workflows/weekly-run.yml), run on the Mac against a scratch copy of the state repo, for any state, with the
# state's own inputs read from its caller workflow. Replaces the workspace's claude-notes/dryrun.sh (2026-11-10), which
# listed MT/WY's steps by hand and stopped on Utah, which has no duration-spells scripts (Mike 2026-12-04: "make it
# generic in edjobs"). tests/testthat/test-rehearsal.R checks that every named step of weekly-run.yml is either here
# or in rehearsal_github_only_steps(), so the two lists can't drift apart.

#' The weekly workflow's steps a local rehearsal skips
#'
#' The names of the steps in `.github/workflows/weekly-run.yml` that only make sense on GitHub: the guard, runner
#' setup and installs, uploads, the presence-branch age check (GitHub API), the monitoring self-check (the rehearsal
#' reports every failed step itself), issue filing, and the data commit.
#' @return A character vector of step names, exactly as the workflow names them.
#' @export
rehearsal_github_only_steps <- function() {
  c(
    "Skip a scheduled run that GitHub started on a later day than its cron was due",
    "Skip a scheduled run when today's data refresh is already on main",
    "Run in the boards' time zone (setup-r sets UTC)",
    "Install system dependencies",
    "Install R packages",
    "Install edjobs at the pinned version",
    "Install Chrome (the chromote scrapers and the drift check's live corroboration)",
    "Restore today's saved results, so a re-run requests only what failed",
    "Upload this run's saved results",
    "Upload this run's partial outputs if it failed",
    "Upload this run's scrape_log.csv",
    "Check the daily presence check is still recording",
    "Verify the monitoring steps themselves didn't crash",
    "File or update a GitHub Issue if anything needs a human look",
    "Upload this run's request counts",
    "Commit and push if anything changed",
    "File per-source auto-fix issues for the auto-fix agent",
    "Publish the app's data to the data branch",
    "Move the deploy branch up to main"
  )
}

#' The steps of a local rehearsal of the weekly data refresh
#'
#' One row per data step of `.github/workflows/weekly-run.yml`, in the workflow's order, with the shell command the
#' rehearsal runs for it. The commands are the workflow's own `run:` scripts with `${{ inputs.* }}` replaced by the
#' environment variables [rehearse()] sets (`APP_DIR`, `RMD`, `STATE_CHECKS`), and the same skips: a state without a
#' script skips its step as the workflow does. Two differences: the render has no 40-minute limit (a Mac is slower
#' than a runner), and a test suite runs again after the checks (`rehearsal_only`), on the new data.
#' @return A data frame: `name` (the workflow step's name), `command` (bash), `blocking` (`FALSE` where the workflow
#'   has `continue-on-error: true`), `rehearsal_only`.
#' @export
rehearsal_steps <- function() {
  s <- function(name, command, blocking = TRUE, rehearsal_only = FALSE) {
    data.frame(name = name, command = command, blocking = blocking, rehearsal_only = rehearsal_only)
  }
  manifest_check <- paste(
    "Rscript -e '",
    "m <- jsonlite::fromJSON(file.path(Sys.getenv(\"APP_DIR\"), \"manifest.json\"), simplifyVector = FALSE)",
    "required <- c(\"shiny\", \"bslib\", \"shinyWidgets\", \"DT\", \"data.table\", \"leaflet\", \"plotly\", \"scales\", \"shinycssloaders\", \"curl\", \"jsonlite\", \"edjobs\")",
    "missing <- setdiff(required, names(m$packages))",
    "if (length(missing) > 0) stop(\"manifest.json is missing \", paste(missing, collapse = \", \"))",
    "ej <- m$packages$edjobs$description",
    "pinned <- paste0(\"v\", trimws(readLines(\"EDJOBS_VERSION\")))",
    "if (!identical(ej$RemoteType, \"github\") || !identical(ej$RemoteRef, pinned))",
    "  stop(sprintf(\"manifest.json records edjobs as RemoteType %s, RemoteRef %s; expected github, %s.\", format(ej$RemoteType), format(ej$RemoteRef), pinned))",
    "cat(\"Manifest includes all\", length(required), \"app.R packages.\\n\")",
    "'", sep = "\n")
  if_script <- function(path, run, else_msg = sprintf("No %s in this repo; skipped.", path)) {
    sprintf("if [ -f %s ]; then %s; else echo \"%s\"; fi", path, run, else_msg)
  }
  rbind(
    s("Run test suite (abort before touching real data if red)", "rehearsal_suite"),
    s("Snapshot pre-run data for the sanity check", paste(
      "for f in combinedclean.csv hedata.xlsx; do",
      "  if [ -f \"$APP_DIR/$f\" ]; then cp \"$APP_DIR/$f\" \"/tmp/baseline_$f\"; else echo \"No $APP_DIR/$f yet (first run): no baseline.\"; fi",
      "done", sep = "\n")),
    s("Pre-flight API canary check", "Rscript .github/scripts/canary_api_check.R", blocking = FALSE),
    s("Run the scrape pipeline", "Rscript .github/scripts/render_with_stack.R \"$RMD\""),
    s("Refresh K-12 and Higher Ed vacancy duration spells", paste(
      "for s in scripts/generate_job_duration_spells.R scripts/generate_he_job_duration_spells.R; do",
      "  if [ -f \"$s\" ]; then Rscript \"$s\" || exit 1; else echo \"No $s in this repo; skipped.\"; fi",
      "done", sep = "\n")),
    s("Rebuild posting-level K-12 and HE spells", paste(
      "git fetch --depth=1 origin presence:refs/remotes/origin/presence 2>/dev/null \\",
      "  || echo \"No presence branch in this repo; spells are dated between runs only.\"",
      if_script("scripts/build_posting_spells.R", "Rscript scripts/build_posting_spells.R"), sep = "\n"),
      blocking = FALSE),
    s("Sanity-check the new data before committing anything", "Rscript .github/scripts/sanity_check.R"),
    s("Verify every shipped dataset still has the columns app.R expects",
      if_script(".github/scripts/verify_schema.R", "Rscript .github/scripts/verify_schema.R",
                "WARNING: no .github/scripts/verify_schema.R in this repo: the schema gate did not run.")),
    s("Data-quality invariant sweep on the new data",
      if_script("tests/testthat/test-weekly-data-quality.R",
                "Rscript -e 'testthat::test_file(\"tests/testthat/test-weekly-data-quality.R\", stop_on_failure = TRUE)'",
                "WARNING: no tests/testthat/test-weekly-data-quality.R in this repo: the data-quality gate did not run.")),
    s("Check each source for drift against its own history", "Rscript .github/scripts/check_drift.R", blocking = FALSE),
    s("Corroborate any flagged sources with a live chromote check", paste(
      "if [ -f /tmp/drift_flagged.csv ] && [ \"$(tail -n +2 /tmp/drift_flagged.csv | wc -l)\" -gt 0 ]; then",
      "  Rscript .github/scripts/corroborate_drift.R",
      "else echo \"Nothing flagged, skipping.\"; fi", sep = "\n"), blocking = FALSE),
    s("Check salary source coverage against last run's committed files", "Rscript .github/scripts/check_salary_drift.R",
      blocking = FALSE),
    s("Check Census source coverage and value plausibility", "Rscript .github/scripts/check_census_drift.R",
      blocking = FALSE),
    s("Check posted-pay coverage against each source's own history", "Rscript .github/scripts/check_pay_coverage.R",
      blocking = FALSE),
    s("Check title shape and each source's share of Other", "Rscript .github/scripts/check_title_quality.R",
      blocking = FALSE),
    s("Check for sources with no rows in their last weekly runs",
      if_script(".github/scripts/check_silent_sources.R", "Rscript .github/scripts/check_silent_sources.R"),
      blocking = FALSE),
    s("The state's own checks", paste(
      "failed=\"\"",
      "while IFS= read -r script; do",
      "  script=$(echo \"$script\" | xargs)",
      "  [ -z \"$script\" ] && continue",
      "  echo \"--- $script\"",
      "  Rscript \"$script\" || failed=\"$failed $(basename \"$script\")\"",
      "done <<< \"$STATE_CHECKS\"",
      "[ -z \"$failed\" ] || { echo \"State checks that crashed:$failed\"; exit 1; }", sep = "\n"), blocking = FALSE),
    s("Check a rebuild from the archives reproduces the committed data",
      if_script(".github/scripts/check_rebuild_parity.R", "Rscript .github/scripts/check_rebuild_parity.R"),
      blocking = FALSE),
    s("Check this run against run_expectations.csv", "Rscript .github/scripts/check_run_expectations.R",
      blocking = FALSE),
    s("Regenerate the Connect Cloud manifest", "Rscript -e 'rsconnect::writeManifest(appDir = Sys.getenv(\"APP_DIR\"))'"),
    s("Verify the manifest actually includes app.R's packages", manifest_check),
    s("Test suite on the new data", "rehearsal_suite", rehearsal_only = TRUE)
  )
}

#' A state's inputs to the weekly workflow, from its caller workflow
#'
#' Reads the `with:` block of the job in the state repo's `.github/workflows/weekly-scrape.yml` that `uses:` this
#' package's `weekly-run.yml`.
#' @param repo_dir The state repo's folder.
#' @return A list with `app_dir`, `rmd`, `timezone` (`NA` when the caller leaves it to the workflow's default), `state_checks` (a
#'   character vector, possibly empty) and `uses` (the workflow reference, `...@vX.Y.Z`).
#' @export
read_weekly_inputs <- function(repo_dir) {
  if (!requireNamespace("yaml", quietly = TRUE)) stop("read_weekly_inputs() needs the yaml package")
  path <- file.path(repo_dir, ".github", "workflows", "weekly-scrape.yml")
  if (!file.exists(path)) stop("no ", path)
  jobs <- yaml::read_yaml(path)$jobs
  job <- Filter(function(j) is.character(j$uses) && grepl("/weekly-run\\.yml@", j$uses), jobs)
  if (length(job) != 1) stop(path, " has no single job that uses weekly-run.yml")
  job <- job[[1]]
  w <- job$with
  if (is.null(w$app_dir) || is.null(w$rmd)) stop(path, ": `with:` needs app_dir and rmd")
  checks <- if (is.null(w$state_checks)) character(0) else trimws(strsplit(w$state_checks, "\n")[[1]])
  list(app_dir = w$app_dir, rmd = w$rmd, timezone = if (is.null(w$timezone)) NA_character_ else w$timezone,
       state_checks = checks[nzchar(checks)], uses = job$uses)
}

# Copies a state repo for a rehearsal. scrape_log.csv is gitignored, so GitHub's checkout starts every run without
# one; a copied working-tree log would carry earlier runs' rows into this rehearsal's log (2026-12-05).
rehearsal_copy <- function(from, to) {
  args <- c("-a", "--exclude=scrape_log.csv", shQuote(paste0(from, "/")), shQuote(paste0(to, "/")))
  if (system2("rsync", args) != 0) stop("rsync to ", to, " failed")
  invisible(to)
}

#' Rehearse a state's weekly data refresh on this computer
#'
#' Copies `repo_dir` (uncommitted changes and `.git` included, so the presence branch can be fetched and the salary
#' check compares with HEAD as on GitHub) to `scratch_root`, then runs [rehearsal_steps()] there with the state's
#' inputs from [read_weekly_inputs()]. The first test suite runs in a second copy alongside the render (it tests the
#' committed data, which the render overwrites), with the toolkit's parallel runner when `runner` exists. Every step
#' runs even after a failure, so one rehearsal shows them all. Writes the rehearsal's log, `steps.csv` and the drift
#' report to `scratch_root`.
#'
#' Run one rehearsal at a time: the checks read and write fixed paths in /tmp, as on GitHub. On the Mac, run it under
#' `caffeinate -ims` with the Mac plugged in, e.g.
#' `caffeinate -ims Rscript -e 'edjobs::rehearse("Utah-Education-Jobs-Dashboard")'`.
#' @param repo_dir The state repo's folder.
#' @param scratch_root Where the scratch copies go (removed and remade for this repo).
#' @param runner The toolkit's parallel test runner; [testthat::test_dir()] when the file doesn't exist.
#' @param jobs Processes for the runner.
#' @param allow_mismatch Run even when the installed edjobs isn't the repo's pinned tag installed with pak.
#' @param replay What the render reads instead of the sites (Mike 2026-12-12: rehearsals make no requests):
#'   `"latest"` (the default) downloads the newest `scrape-cache-*` artifact of the state's weekly runs with `gh`; a
#'   folder is used as it is; `"none"` replays nothing, so every source fails without a request (an offline smoke test
#'   of the steps after the render). Every step then runs offline ([edjobs_offline()], curl's proxy variables and
#'   Chrome pointed at a closed local port), and the API canary and the live corroboration are skipped. A source the
#'   saved results lack fails "Not requested: offline" and is counted in the log.
#' @param live `TRUE` to scrape every board for real instead (a second scrape that day; ignores `replay`).
#' @return The step results (invisibly); an error naming the failed steps if any failed.
#' @export
rehearse <- function(repo_dir, scratch_root = file.path(Sys.getenv("TMPDIR", "/tmp"), "edjobs-rehearsal"),
                     runner = path.expand("~/repos/claude-toolkit/references/jobs-dashboards/tools/run_tests.R"),
                     jobs = 6, allow_mismatch = FALSE, replay = "latest", live = FALSE) {
  repo <- normalizePath(repo_dir, mustWork = TRUE)
  # 2026-11-23: an empty path once rsynced /.
  if (!dir.exists(file.path(repo, ".git")) || !dir.exists(file.path(repo, ".github"))) {
    stop(repo, " is not a state repo checkout (no .git or .github)")
  }
  inputs <- read_weekly_inputs(repo)
  # The steps that run are this installed version's, so it must be the repo's pin, installed with pak (2026-11-28:
  # an R CMD INSTALL broke the manifest step after a 40-minute render).
  pin <- trimws(readLines(file.path(repo, "EDJOBS_VERSION"), warn = FALSE)[1])
  have <- utils::packageDescription("edjobs")$RemotePkgRef
  want <- paste0("bostickmike/edjobs@v", pin)
  if (!identical(have, want) && !allow_mismatch) {
    stop(sprintf(paste0("installed edjobs is '%s', not %s; run\n  Rscript -e 'remove.packages(\"edjobs\"); ",
                        "pak::pkg_install(\"%s\")'\n(or allow_mismatch = TRUE)"), format(have), want, want))
  }
  if (!grepl(paste0("@v", pin, "$"), inputs$uses)) {
    warning(sprintf("weekly-scrape.yml uses %s but EDJOBS_VERSION is %s", inputs$uses, pin))
  }

  name <- basename(repo)
  dir.create(scratch_root, recursive = TRUE, showWarnings = FALSE)
  work <- file.path(scratch_root, name)
  pre <- file.path(scratch_root, "presuite", name)  # same basename: shares the runner's timing cache
  unlink(c(work, pre), recursive = TRUE)
  dir.create(dirname(pre), showWarnings = FALSE)
  copy <- function(to) rehearsal_copy(repo, to)
  copy(work)
  log <- file.path(scratch_root, paste0(name, "-rehearsal.log"))
  unlink(log)
  # Last rehearsal's (or another state's) outputs in /tmp would be read as this run's.
  unlink(file.path("/tmp", c("baseline_combinedclean.csv", "baseline_hedata.xlsx", "drift_report.md",
                             "drift_flagged.csv", "drift_results.csv", "pay_coverage_flagged.csv", "silent_sources.csv",
                             "run_expectations.csv", "rebuild_parity.csv", "live_check.md")))

  suite_cmd <- if (file.exists(runner)) {
    sprintf("Rscript %s --jobs %d", shQuote(runner), as.integer(jobs))
  } else {
    "Rscript -e 'here::here(); testthat::test_dir(\"tests/testthat\", stop_on_failure = TRUE)'"
  }
  old_env <- Sys.getenv(c("APP_DIR", "RMD", "STATE_CHECKS", "TZ", "NOT_CRAN", "EDJOBS_SALARY_BASELINE",
                          names(rehearsal_offline_env())), unset = NA)
  on.exit({
    for (v in names(old_env)) if (is.na(old_env[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, as.list(old_env[v]))
  }, add = TRUE)
  Sys.setenv(APP_DIR = inputs$app_dir, RMD = inputs$rmd, STATE_CHECKS = paste(inputs$state_checks, collapse = "\n"),
             NOT_CRAN = "true")
  if (is.na(inputs$timezone)) {
    warning("weekly-scrape.yml sets no timezone: GitHub uses weekly-run.yml's default, this rehearsal the computer's")
  } else {
    Sys.setenv(TZ = inputs$timezone)
  }
  Sys.unsetenv("EDJOBS_SALARY_BASELINE")  # the copy has .git: compare with HEAD, as on GitHub

  # Zero requests unless live: the render replays saved results, and every step (the suites too) runs offline.
  replay_env <- character(0)
  if (!live) {
    replay_env <- rehearsal_replay_env(repo, replay, file.path(scratch_root, paste0(name, "-saved-results")))
    # The suites get the closed proxy but not EDJOBS_OFFLINE: their tests build requests with edjobs_request()
    # against mocked responses, which offline mode would refuse (Utah's first offline rehearsal, 2026-12-12).
    off <- rehearsal_offline_env()
    do.call(Sys.setenv, as.list(off[names(off) != "EDJOBS_OFFLINE"]))
  }

  say <- function(...) { line <- paste0(...); cat(line, "\n", sep = ""); cat(line, "\n", sep = "", file = log, append = TRUE) }
  run_in <- function(dir, cmd) {
    script <- tempfile(fileext = ".sh")
    on.exit(unlink(script), add = TRUE)
    writeLines(c("set -eo pipefail", sprintf("cd %s || exit 1", shQuote(dir)),
                 sprintf("{ %s\n} 2>&1 | tee -a %s", cmd, shQuote(log))), script)
    system2("bash", script)
  }

  # The first suite, in its own copy, alongside the render.
  copy(pre)
  pre_log <- file.path(scratch_root, paste0(name, "-presuite.log"))
  pre_rc <- file.path(scratch_root, paste0(name, "-presuite.rc"))
  unlink(pre_rc)
  system2("bash", c("-c", shQuote(sprintf("cd %s && t0=$SECONDS; %s > %s 2>&1; echo \"$? $((SECONDS - t0))\" > %s",
                                          shQuote(pre), suite_cmd, shQuote(pre_log), shQuote(pre_rc)))), wait = FALSE)

  say("Rehearsing ", name, " (app ", inputs$app_dir, ", ", inputs$rmd, ", edjobs ", pin, ") in ", work)
  say(if (live) "LIVE: every board is requested (a second scrape today)."
      else if (length(replay_env)) paste0("Zero requests: replaying ", replay_env[["EDJOBS_SCRAPE_CACHE"]], " (",
                                         replay_env[["EDJOBS_SCRAPE_REPLAY_DATE"]], "), offline.")
      else "Zero requests: offline, nothing replayed (every source fails without a request).")
  steps <- rehearsal_steps()
  steps$result <- NA_character_
  steps$seconds <- NA_real_
  for (i in seq_len(nrow(steps))) {
    st <- steps[i, ]
    say("\n=== ", st$name)
    t0 <- Sys.time()
    if (st$command == "rehearsal_suite" && !st$rehearsal_only) {
      say("(started alongside the render in ", pre, "; log ", pre_log, ")")
      steps$result[i] <- "pending"
      next
    }
    if (!live && st$name %in% REHEARSAL_LIVE_ONLY_STEPS) {
      say("Offline rehearsal: this step reaches live sites; skipped.")
      steps$result[i] <- "skipped"
      next
    }
    if (st$name == "The state's own checks" && !length(inputs$state_checks)) {
      say("No state_checks in weekly-scrape.yml; skipped.")
      steps$result[i] <- "skipped"
      next
    }
    rc <- run_in(work, rehearsal_step_command(st$name, st$command, suite_cmd, live, replay_env))
    steps$seconds[i] <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")))
    steps$result[i] <- if (rc == 0) "ok" else "FAILED"
    say("--- ", if (rc == 0) "ok" else "FAILED", ": ", st$name, " (", steps$seconds[i], " s)")
    if (st$name == "Run the scrape pipeline" && !live) {
      n_off <- rehearsal_offline_sources(file.path(work, "scrape_log.csv"))
      say("Sources not in the saved results (failed offline, not requested): ", length(n_off),
          if (length(n_off)) paste0(": ", paste(utils::head(n_off, 15), collapse = "; "),
                                    if (length(n_off) > 15) "; ..." else "") else "")
    }
    if (st$name == "Run the scrape pipeline") {
      while (!file.exists(pre_rc)) Sys.sleep(5)
      rc_s <- scan(pre_rc, quiet = TRUE)
      j <- which(steps$command == "rehearsal_suite" & !steps$rehearsal_only)
      steps$result[j] <- if (rc_s[1] == 0) "ok" else "FAILED"
      steps$seconds[j] <- rc_s[2]
      say("\n=== ", steps$name[j], " (finished alongside the render, ", rc_s[2], " s): ", steps$result[j])
      summary_lines <- grep("^TOTAL|<--|^\\[", readLines(pre_log, warn = FALSE), value = TRUE)
      if (length(summary_lines)) say(paste(summary_lines, collapse = "\n"))
    }
  }

  if (file.exists("/tmp/drift_report.md")) file.copy("/tmp/drift_report.md", file.path(scratch_root, paste0(name, "-drift_report.md")), overwrite = TRUE)
  utils::write.csv(steps[c("name", "blocking", "result", "seconds")], file.path(scratch_root, paste0(name, "-steps.csv")),
                   row.names = FALSE)
  failed <- steps$name[steps$result %in% "FAILED"]
  say("\nScratch copy: ", work, "\nLog: ", log)
  if (file.exists("/tmp/drift_report.md")) say("Drift report: ", file.path(scratch_root, paste0(name, "-drift_report.md")))
  if (length(failed)) {
    say("REHEARSAL: failed steps: ", paste(failed, collapse = "; "))
    stop("rehearsal of ", name, ": ", length(failed), " step(s) failed: ", paste(failed, collapse = "; "), call. = FALSE)
  }
  say("REHEARSAL: all steps passed")
  invisible(steps)
}

#' Steps of an offline rehearsal that are skipped
#'
#' The weekly workflow's steps whose job is to reach live sites: the API canary and the live corroboration of flagged
#' sources. [rehearse()] skips them unless `live = TRUE`.
#' @keywords internal
REHEARSAL_LIVE_ONLY_STEPS <- c("Pre-flight API canary check",
                               "Corroborate any flagged sources with a live chromote check")

#' The environment of an offline rehearsal
#'
#' [edjobs_offline()] on, and curl's proxy variables pointed at a closed local port (any request a reader makes outside
#' [edjobs_request()] fails too); loopback stays reachable for the app tests.
#' @return Named character vector.
#' @keywords internal
rehearsal_offline_env <- function() {
  dead <- "http://127.0.0.1:9"
  c(EDJOBS_OFFLINE = "true", http_proxy = dead, https_proxy = dead, all_proxy = dead, HTTP_PROXY = dead,
    HTTPS_PROXY = dead, ALL_PROXY = dead, no_proxy = "localhost,127.0.0.1", NO_PROXY = "localhost,127.0.0.1")
}

#' The saved results a rehearsal replays, as render environment variables
#' @param repo The state repo.
#' @param replay As [rehearse()].
#' @param dest Where a copy of the saved results goes.
#' @return Named character: `EDJOBS_SCRAPE_CACHE`, `EDJOBS_SCRAPE_REUSE`, `EDJOBS_SCRAPE_REPLAY_DATE`; empty for
#'   `replay = "none"`.
#' @keywords internal
rehearsal_replay_env <- function(repo, replay, dest) {
  if (identical(replay, "none")) return(character(0))
  unlink(dest, recursive = TRUE)
  dir.create(dest, recursive = TRUE)
  if (identical(replay, "latest")) {
    got <- download_saved_results(rehearsal_github_repo(repo), dest)
    if (is.null(got)) {
      stop("No saved results from a weekly run of ", rehearsal_github_repo(repo), " (scrape-cache-* artifacts; the ",
           "first weekly run on edjobs 0.195.0 or later makes them, kept 3 days). Use replay = \"none\" for an ",
           "offline smoke test, or live = TRUE to scrape every board again.", call. = FALSE)
    }
    message("Replaying ", got$name, " (run ", got$run, ")")
  } else {
    if (!dir.exists(replay)) stop("replay: no folder ", replay, call. = FALSE)
    file.copy(list.files(replay, full.names = TRUE), dest, recursive = TRUE)
  }
  date <- saved_results_date(dest)
  if (is.na(date)) stop("replay: no saved results in ", dest, call. = FALSE)
  c(EDJOBS_SCRAPE_CACHE = normalizePath(dest), EDJOBS_SCRAPE_REUSE = "true", EDJOBS_SCRAPE_REPLAY_DATE = date)
}

#' The GitHub repository of a state checkout
#' @param repo The checkout.
#' @return "owner/name" from its `origin` remote.
#' @keywords internal
rehearsal_github_repo <- function(repo) {
  url <- system2("git", c("-C", shQuote(repo), "remote", "get-url", "origin"), stdout = TRUE)
  sub("[.]git$", "", sub("^.*github[.]com[:/]", "", url[1]))
}

#' Download a repository's newest saved results
#' @param gh_repo "owner/name".
#' @param dest Folder to download into.
#' @return `list(name, run)` of the artifact, or NULL when there is none.
#' @keywords internal
download_saved_results <- function(gh_repo, dest) {
  q <- paste0('[.artifacts[] | select((.expired | not) and (.name | startswith("scrape-cache-")))] | ',
              'sort_by(.created_at) | last | select(. != null) | "\\(.name) \\(.workflow_run.id)"')
  out <- suppressWarnings(system2("gh", c("api", shQuote(paste0("repos/", gh_repo, "/actions/artifacts?per_page=100")),
                                          "-q", shQuote(q)), stdout = TRUE, stderr = FALSE))
  out <- out[nzchar(out)]
  if (!length(out)) return(NULL)
  parts <- strsplit(out[1], " ", fixed = TRUE)[[1]]
  rc <- system2("gh", c("run", "download", parts[2], "--repo", gh_repo, "-n", shQuote(parts[1]), "-D", shQuote(dest)))
  if (rc != 0) stop("could not download ", parts[1], " from ", gh_repo, call. = FALSE)
  list(name = parts[1], run = parts[2])
}

#' The run date of saved results
#' @param dir A saved-results folder.
#' @return The most common entry date ("YYYY-MM-DD"), or NA when there are none.
#' @keywords internal
saved_results_date <- function(dir) {
  files <- list.files(dir, pattern = "[.]rds$", recursive = TRUE, full.names = TRUE)
  if (!length(files)) return(NA_character_)
  d <- vapply(files, function(f) tryCatch(readRDS(f)$date, error = function(e) NA_character_), "")
  d <- d[!is.na(d)]
  if (!length(d)) return(NA_character_)
  names(sort(table(d), decreasing = TRUE))[1]
}

#' Sources a rehearsal's render failed offline
#' @param log_path The rehearsal's scrape_log.csv.
#' @return Source names whose error is the offline refusal.
#' @keywords internal
rehearsal_offline_sources <- function(log_path) {
  if (!file.exists(log_path)) return(character(0))
  l <- tryCatch(utils::read.csv(log_path, stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(l) || !"error_message" %in% names(l)) return(character(0))
  unique(l$source[!is.na(l$error_message) & grepl("Not requested: offline", l$error_message, fixed = TRUE)])
}

#' The shell command a rehearsal runs for one step
#'
#' Offline (not `live`), every step but the test suites is prefixed `EDJOBS_OFFLINE=true` (the suites' tests build
#' requests against mocked responses, which offline mode would refuse; they get the closed proxy only), and the render
#' alone gets the saved results to replay, so the suites and checks neither read nor write them (as on GitHub).
#' @param name,command The step's name and command ([rehearsal_steps()]).
#' @param suite_cmd The command that runs a test suite.
#' @param live,replay_env As in [rehearse()] / [rehearsal_replay_env()].
#' @return The command (a string).
#' @keywords internal
rehearsal_step_command <- function(name, command, suite_cmd, live = FALSE, replay_env = character(0)) {
  suite <- identical(command, "rehearsal_suite")
  cmd <- if (suite) suite_cmd else command
  # Exported on lines of their own: a `VAR=value` prefix is a syntax error before a step that starts with `for` or
  # `if` (0.196.1's offline rehearsal failed those steps in 0 s).
  vars <- character(0)
  if (!live && !suite) vars <- c(EDJOBS_OFFLINE = "true")
  if (!live && identical(name, "Run the scrape pipeline") && length(replay_env)) vars <- c(replay_env, vars)
  if (!length(vars)) return(cmd)
  paste0(paste0("export ", names(vars), "=", shQuote(vars), collapse = "\n"), "\n", cmd)
}
