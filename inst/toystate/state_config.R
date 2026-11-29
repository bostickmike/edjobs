# Toyland's state configuration: everything the package needs to know about the state, as data
# (vignette("edjobs"); a real state keeps this file at its repo root). `toy_dir` is this folder.

# The registries, read by the package (read_k12_registry(), read_he_registry()) wherever they are needed.
toy_registry_csv <- file.path(toy_dir, "k12_district_registry.csv")
toy_he_registry_csv <- file.path(toy_dir, "he_institution_registry.csv")
toy_places_csv <- file.path(toy_dir, "places.csv")

set_state_config(state_config(
  state = "Toyland", fips = "99", app_dir = "app", timezone = "America/Chicago",
  oews_areas = file.path(toy_dir, "oews_areas.csv"),
  k12 = k12_config(
    expected_cols = list(AppliTrack = "title", SchoolSpring = "title", TedK12 = "title", Apptegy = "title"),
    fill_locations = FALSE, refresh_endings = FALSE
  ),
  he = he_config(places = toy_places_csv),
  scraper_sources = list(
    scraper_registry(
      toy_registry_csv, name_col = "District", where = "k12_district_registry.csv",
      # AppliTrack, SchoolSpring and TedK12 come from the package (default_scraper_specs()): a district on one of
      # them is a registry row and nothing else. Toyland replaces only Apptegy's.
      specs = scraper_specs(
        # The page's text (mode "text"), the registry's list rules, and no deadline filter: the toy's pages are fixtures
        # captured on one day, so a "today" cutoff would change the result as the calendar moves.
        Apptegy = scraper_spec("fetch_apptegy_postings", list(
          "Job_Link", "District", function(row) "text", "List_Start", "List_Stop", "List_Skip", function(row) NA),
          session = TRUE)
      )),
    scraper_registry(toy_he_registry_csv, name_col = "Institution", where = "he_institution_registry.csv",
                     specs = scraper_specs())
  )
))
