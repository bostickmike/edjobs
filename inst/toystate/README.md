# Toyland: a toy state

A made-up state with four K-12 districts, one on each of four package platforms, run end to end through the package
the way a third state would run it. `tests/testthat/test-toy-state.R` runs it in package CI on every change: two
weekly runs and a same-day re-run, with HTTP answered from real captured fixtures (the district names are made up,
the postings are real) and the Apptegy page from a stand-in browser session. It is both the measure of "what would a
new state have to write" (2026-11-17 package review, step 3) and the shortest worked example of adding a state.

| File | What a state supplies |
|---|---|
| `k12_district_registry.csv`, `he_institution_registry.csv` | One row per district or college, in the shared registry schemas (`District`, `NCES_LEAID`, `City`, `County`, `Latitude`, `Longitude`, `Platform`, `Platform_Key`, `Job_Link`, `List_Start`, `List_Stop`, `List_Skip`; and `Institution`, `County`, `Latitude`, `Longitude`, `Platform`, `Feed_URL`, `Job_Link`, `Town`) |
| `places.csv` | Toyland's Census places (`Town`, `County`, `Latitude`, `Longitude`) for `place_he_postings()` |
| `state_config.R` | `state_config()`: name, FIPS, time zone, its own OEWS areas, `k12_config()`, `he_config()`, and how each platform is scraped (`scraper_registry()`: the package's specs, plus its own Apptegy spec); `feed = NULL` (no statewide feed) |
| `oews_areas.csv`, `oews_role_wages.csv` | The state's BLS OEWS areas and wages (a real state fetches the wages with `refresh_oews_wages()`) |
| `run_expectations.csv` | What a run's files should show (`evaluate_run_expectations()`) |
| `pipeline.R` | The weekly K-12 and college runs (`toy_k12_run()`, `toy_he_run()`): thin wrappers around `scrape_k12()`/`build_k12()` and `scrape_he()`/`run_he()` |

## What a new state still writes (the gaps)

Everything `pipeline.R` and `state_config.R` define as functions. `test-toy-state.R` lists them and fails when the
list changes, so a step that moves into the package shows up as a shorter list:

1. `toy_k12_run()`, `toy_he_run()`: pass Toyland's offline OEWS table and `out_dir` paths to `scrape_k12()` + `build_k12()` and `scrape_he()` + `run_he()`.

Not code any more: how each platform is scraped. AppliTrack, SchoolSpring, TedK12, PeopleAdmin and NEOGOV come from the
package's `default_scraper_specs()` (review step 4, 0.46.0), so a district or college on a known platform is one
registry row. Toyland replaces only Apptegy's spec (`scraper_specs()`), to read its fixtures without today's deadline
cutoff.

Included in the toy: K-12 boards, colleges (PeopleAdmin + NEOGOV), and the "no statewide feed" (`feed = NULL`) weekly
checks (`test-toy-state.R`). Not yet in the toy: posting spells, federal context, the app.
