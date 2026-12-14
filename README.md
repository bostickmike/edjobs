# edjobs

Shared code for the state Education Jobs Dashboards: reading job boards, classifying postings, posted pay, posting
spells and durations, the checks each weekly run makes on its own output, the weekly run itself (a reusable
workflow), and the dashboards' shared app code and tabs.

| State | Dashboard | Repository |
|---|---|---|
| Montana | [live](https://bostickmike-montana-education-jobs-dashboard.share.connect.posit.cloud) | [Montana-Education-Jobs-Dashboard](https://github.com/bostickmike/Montana-Education-Jobs-Dashboard) |
| Wyoming | [live](https://bostickmike-wyoming-education-jobs-dashboard.share.connect.posit.cloud) | [Wyoming-Education-Jobs-Dashboard](https://github.com/bostickmike/Wyoming-Education-Jobs-Dashboard) |
| Utah | [live](https://bostickmike-utah-education-jobs-dashboard.share.connect.posit.cloud) | [Utah-Education-Jobs-Dashboard](https://github.com/bostickmike/Utah-Education-Jobs-Dashboard) (public since 2026-12-10) |

**Where this is going.** The next states are more of the Mountain West, and the long-run goal is national coverage:
the job postings of every public school district, charter school and college, read from the employer's own board, in one
schema that stacks across states. The package is built for that: what differs by state is meant to be data (registries,
rules files and a `state_config()`), not code. Utah, the third state, was the first built that way: its repository holds
registries, rules files, a `state_config()`, its pipeline Rmd and app.R, and no R files of its own besides `state_config.R`
and `schema_check.R`. It went
from its first commit (2026-11-29) to its first update (2026-12-01) and a public dashboard (2026-12-10).

Each state repository pins a tagged version (`EDJOBS_VERSION` at its root) and installs it in its workflows, so a
shared function is defined, tested and reviewed once. This is infrastructure for those dashboards, not a
general-purpose scraping tool.

## For site owners: how edjobs reads job boards

If you found this page from your server logs, this is what that traffic is.

- **What it reads:** public job listings: a district's, school's or college's own employment page, or the public list
  its job-board vendor serves. No logins, no applicant data, no forms submitted. The postings feed free public
  dashboards of education job openings (the table above).
- **How it identifies itself:** every request sends the User-Agent
  `Mozilla/5.0 (compatible; edjobs/<version>; +https://github.com/bostickmike/edjobs)`. Pages that only work in a
  browser are read with headless Chrome, which identifies itself as HeadlessChrome.
- **How often:** each state's update reads its boards once a week, on different days for different states (twice a
  week from 2026-11-17 to December 2026). `presence.yml`, a check that reads only the list page of boards on a few
  applicant-tracking systems to date when a posting came down, ran daily until then and now runs only when started
  by hand. Requests come from GitHub Actions servers, one at a time.
- **Limits:** every request first checks the site's robots.txt (read once per update); a URL it disallows is not
  requested, and a `Crawl-delay` is honored. One stated exception: PeopleAdmin's public Atom feed is read, one
  request an update, though its robots.txt disallows it; its posting pages are not. A refusal
  (HTTP 401 or 403) is never retried, and a board that refuses is taken out of the updates. The first refusal or rate
  limit (HTTP 403 or 429) from a site or a job-board vendor stops every request to that site or vendor for the rest of
  that update, for all of the vendor's customers. edjobs never works around
  a site's protection: no disguised browser, proxies or CAPTCHA solving. Every request is counted by site and vendor
  in each update, and per-site and per-vendor pacing limits are being added.
- **Contact, or to have your site left out:** open an issue at
  [github.com/bostickmike/edjobs/issues](https://github.com/bostickmike/edjobs/issues). A board whose owner asks not
  to be read is removed.

## Where to start reading

| You want to... | Read |
|---|---|
| Understand how the package and the state repos fit together | `vignette("edjobs")` ([source](vignettes/edjobs.Rmd)) |
| Understand posting spells and listing durations | `vignette("posting-spells")` ([source](vignettes/posting-spells.Rmd)) |
| Look up a function | `?function_name`, or `help(package = "edjobs")`. Exported: what a state calls (see `NAMESPACE`); helpers no state calls are internal (`edjobs:::name`, documented with `@keywords internal`) |
| See what changed in each version | [NEWS.md](NEWS.md) |
| See how code moved here, phase by phase | `vignette("edjobs")`, "How code moves here" |

## What's in `R/`

| File | What it does |
|---|---|
| `state_config.R` | `state_config()` / `set_state_config()`: a state's identity (name, FIPS, app folder), its own reference tables, statewide feed and scraper sources, as data |
| `scrape_helpers.R` | `safe_scrape()`, `perform_with_retry()`, scrape logging, reference-table guards (`write_reference_file()`, `reference_table_status()`) |
| `platform_scrapers.R` | Shared platform fetch/parse: AppliTrack, SchoolSpring details and ending reasons, PeopleAdmin page pay and dates, NEOGOV card pay |
| `platform_fetchers.R` | The platform fetchers: SchoolSpring list, TedK12, PeopleAdmin feed, NEOGOV classic careers page with each posting's page for its dates (`parse_jobposting_jsonld()`), and shared-board attribution from the registry |
| `adp_workforcenow.R`, `applicantpro.R`, `bamboohr.R`, `icims.R`, `jazzhr.R`, `nimble.R`, `paycom.R`, `paylocity.R`, `smartrecruiters.R`, `teachersteachers.R`, `trakstar.R`, `tyler_munis.R`, `ukgready.R`, `workday.R` | One reader per hiring platform (ADP Workforce Now, ApplicantPro, BambooHR, iCIMS, JazzHR, Nimble, Paycom, Paylocity, SmartRecruiters, Teachers-Teachers, Trakstar Hire, Tyler Munis, UKG Ready, Workday) |
| `bie.R`, `canyons.R`, `dsdjobs.R`, `erplinq.R` | Readers for one employer's or one system's board: the Bureau of Indian Education's national vacancies page, Canyons School District's two boards, Davis School District's dsdjobs.net, ERPLinq applicant portals |
| `css_board.R`, `text_board.R` | Job pages with no platform behind them, read by a few CSS selectors or as lines of text; each state's selectors and line rules are a rules file (`css_board_rules.csv`, `text_board_rules.csv`) |
| `extra_boards.R` | A district's second board (`k12_extra_boards.csv`), read with the district's postings and labeled with the board's name |
| `blocked_boards.R` | Boards that answered an update's request with a block (HTTP 403, a challenge page), reported rather than worked around |
| `probe_district.R`, `repro_scraper.R` | Before adopting a page: what it serves and which reader fits; after a drift flag: one command that reruns one source's scraper |
| `registry.R` | The shared registry schemas (`K12_REGISTRY_COLUMNS`, ...) and their checks |
| `k12_run.R`, `k12_raw_rows.R`, `he_run.R`, `he_history.R` | The K-12 and college runs as a few calls (`scrape_k12()`, `build_k12()`, `scrape_he()`, `run_he()`): every board read, one raw row per posting, the archive, and the college stage after the scrapes |
| `posting_identity.R` | One ID per posting per run, the same rule in every state |
| `k12_location.R` | A K-12 posting's town, from the district's CCD towns when the board gives none |
| `llm_extract_scraper.R` | The quarantined LLM extraction tier (shadow pilot) and the drift check's title reader |
| `k12_he_classification.R` | Title repair, position / subject / HE job-type classification, posted pay extraction |
| `classifier_archive_diff.R`, `reclassify.R` | Every archived title a classifier change moves (the review for any classifier change), and reclassifying a state's committed files after one |
| `posting_spells.R` | One row per posting: starts, endings, flags, Kaplan-Meier durations, the first-seen lookup, frozen boards; state rules in `spell_rules()` |
| `listing_durations.R`, `duration_spells.R` | The Listing Duration tabs' files, built on the posting spells, and the older vacancy spells by title |
| `stale_board_postings.R`, `board_unchanged.R`, `filled_record.R` | Board ads too old to count (`stale_board_rule()`), "board unchanged since" for undated postings on a board that hasn't changed in 8+ weeks, and postings a public record shows as filled |
| `feed_near_duplicates.R` | A statewide feed's row and a district's own posting worded a little differently, counted once |
| `posting_status.R` | Checks a posting's own page after it leaves its board (closed, open, stated closing date) |
| `coverage_calendar.R` | Which sources returned rows in each run (what "the source was healthy" means) |
| `scraper_dispatch.R` | Which function scrapes each source, as data (`scraper_registry()`, `scraper_spec()`, `resolve_scraper_call()`), and the auto-fix issue body built from it |
| `k12_history.R` | The accumulated K-12 files: one output schema (`K12_POSTING_COLUMNS`), `build_k12_combinedclean()`, `append_weekly_rows()` |
| `drift_check.R` | Per-source drift, data-quality and auto-fix helpers shared by every state's monitoring steps |
| `drift_repeats.R` | The top of each drift report: what is new since the last run and what has been flagged run after run, less what a state has acknowledged (`drift_acknowledged.csv`) |
| `schema_check.R`, `history_checks.R` | File schema checks, totals-match-parts, rebuild parity |
| `run_expectations.R` | Checks a run's files against a state's `run_expectations.csv` |
| `data_quality.R` | The data-quality sweep over a run's files, the same invariants in every state |
| `rehearsal.R` | `rehearse()`: a local run of a state's weekly refresh, its data steps in the workflow's order, before a pin is bumped |
| `live_check.R` | Checks a state's live dashboard after a deploy (waits out Connect Cloud's loading page) |
| `workflow_refs.R` | Every `uses: bostickmike/edjobs/...@<ref>` in a state's `.github/` must follow its pin |
| `bls_oews_scraper.R`, `qcew_school_pay.R`, `ipeds_staff_salaries.R` | Federal pay benchmarks (BLS OEWS, BLS QCEW, IPEDS) |
| `app_helpers.R` | The dashboards' shared app helpers: pay, date and margin-of-error text, sparklines, trend and mover summaries, job search matching |
| `apptegy.R`, `cyberschool.R`, `edlio.R`, `finalsite.R`, `googledoc.R`, `googlesites.R`, `joomla.R`, `wordpress.R` | CMS-family routines: one reader per site family (district employment pages), with per-district list rules in the registry (`List_Start` / `List_Stop` / `List_Skip`) |
| `smartsites.R` | SmartSites (ParentSquare) district pages: the site family's three posting widgets (document list, image gallery, posts), read the same way on every site, so no per-district rules |
| `presence_check.R` | The daily presence check: each board with stable posting IDs and each statewide feed read once a day, recorded on each state's `presence` branch (not yet used by the posting spells; the plan is day-precision endings) |
| `he_campus.R` | Which town a college posting is in (branch campuses, outreach sites), from its location text, title, a department table or its own page |
| `ccd.R`, `saipe.R`, `census_acs.R`, `ipeds_he.R` | Federal context: NCES CCD staffing and enrollment, Census SAIPE child poverty, Census ACS county context, IPEDS faculty salaries, enrollment and Pell share |
| `k12_salary_archive.R` | Yearly snapshots of a state's current-year K-12 salary source, so a multi-year trend exists |
| `source_links.R`, `source_retrieved.R` | A link to each record's own page at its source; when each outside source was last retrieved |
| `csv_quoting.R` | Write a data frame with the quoting an existing CSV uses, so a rewrite changes only its changed rows |
| `pipeline_stages.R` | Pipeline chunks the states' Rmds wrote the same way, as one call each: `refresh_county_context()`, `refresh_file_columns()` (fetch, then swap a file's columns), `refresh_source_record_links()` |
| `pipeline_reference_stages.R` | The reference refreshes (salary, staffing and Census tables) as pipeline stages: a failed refresh is logged and the committed file stays |
| `run_checks.R`, `run_checks_canary.R`, `run_checks_drift.R`, `run_checks_salary.R`, `run_checks_census.R`, `run_checks_autofix.R` | The weekly run's own steps as functions (`*_step()`): the pre-flight canary, schema and row-count checks, drift, posted-pay coverage, title quality, salary and Census coverage, run expectations, filing auto-fix issues and the auto-fix PR's live check. Each state's `.github/scripts/*.R` is a short call to one of these |
| `app_server_shared.R` | `dashboard_server_shared()`: the dashboard server code every state shares; each state's `server` calls it and keeps its own blocks |
| `published_data.R` | `published_app_dir()`: the app reads its data from the state's `data` branch when it starts, falling back to the files deployed with it; `published_data_note()` says which it used |
| `app_page.R` | `dashboard_page()`: the page frame, header and navbar every state's app shares |
| `app_constants.R`, `app_data_shared.R`, `app_k12_postings.R`, `app_map_frames.R`, `app_state_frames.R` | The app's data loading every state's app.R did the same way: category constants, the shared tables, the Jobs tab's K-12 rows (`k12_postings_table()`), the map rows, and the frames that take a state setting |
| `app_server_configured.R` | The shared server blocks that take a state setting (map view, the Colleges tab's directory, HE slider); `bounded_timeline_value()`, `timeline_history_note()` |
| `app_server_districts.R` | The Districts tab's state-specific blocks and the map markers, driven by a `district_spec()` that names the state's pay and budget columns |
| `app_ui_helpers.R` | UI helpers the tabs share (`dash_card()`, `help_popover()`, ...) |
| `app_ui_home.R`, `app_ui_map.R`, `app_ui_jobs.R`, `app_ui_k12_trends.R`, `app_ui_k12_districts.R`, `app_ui_he_trends.R`, `app_ui_he_colleges.R`, `app_ui_spells.R`, `app_ui_data.R` | One function per dashboard tab (`home_tab_panel()`, `map_tab_panel()`, ...): the package builds the tab, the state passes its own text and any one-state piece |
| `app_feedback.R` | The public feedback form: checks a report and opens a GitHub issue in the state's repo |
| `globals.R`, `edjobs-package.R` | Column names for R CMD check; the package help page |

Outside `R/`: `.github/workflows/weekly-run.yml` is the data refresh each state's `weekly-scrape.yml` calls at its
pinned tag once a week (the state keeps its cron, secrets and state check). After committing the new files it
publishes the app's data files to the state's `data` branch (`published_app_dir()` reads them when the app starts)
and moves the state's `deploy` branch, the one Posit Connect Cloud deploys from, up to `main`. `presence.yml` is the
daily presence check, which each state calls the same way; `live-check.yml` checks a state's live dashboard;
`upkeep.yml` keeps a state's schedule from being switched off by GitHub's 60-day inactivity rule and warns before a
token expires; `claude-autofix.yml` is the auto-fix fallback. `inst/toystate/` is a made-up four-district state run
end to end in the package's tests (what a new state writes); `inst/extdata/` holds the OEWS area definitions.

## Installing

```r
pak::pak(paste0("bostickmike/edjobs@v", readLines("EDJOBS_VERSION")))   # from a state repo: the version it pins
devtools::load_all("../edjobs")             # from a local checkout while changing it
```

## Changing the package

1. Branch, change, and keep `devtools::test()` and `devtools::check()` clean (CI runs `R CMD check --as-cran`
   on every PR; a warning fails it).
2. Document with roxygen comments above each function and run `devtools::document()`; never edit `man/` by hand.
3. Add a line to `NEWS.md`, bump `Version` in `DESCRIPTION`, merge, then tag `vX.Y.Z` on the merge commit and push
   the tag. Only tag a commit whose CI passed.
4. In each state repo (Montana, Wyoming and Utah): set `EDJOBS_VERSION`, delete any local copy of a moved function in the same change (a local
   definition masks the package's), run the state's suite and a rehearsal of the pipeline steps that call the moved
   code, then merge. The weekly runs don't gate a bump.

Rules for package code: no state names, FIPS codes, file names or URLs inside functions; what differs by state comes
in as data (a rules object, a registry, an argument). Functions take directories as arguments rather than assuming a
repo root. Tests use real captured fixtures (`tests/testthat/fixtures/`), not synthetic payloads.

## Credits

edjobs grew out of the Wyoming Education Jobs Dashboard, first built by Mark Perkins
([MPerk78/Wyoming-Education-Jobs-Dashboard](https://github.com/MPerk78/Wyoming-Education-Jobs-Dashboard); described in
the 2025 *Data* paper "Tracking K-12 and Higher Education Job Postings Through Web-Scraped Longitudinal Data"). Some
of the package's code descends from that dashboard.

## License

MIT. Data published by the dashboards is under their own `DATA_LICENSE.md` (CC BY 4.0).
