# The page frame every state's app.R wrote out in full (app data-loading move, slice 4, 2026-12-03): the navbar
# page, its CSS and script header, the data-sources footer's federal paragraphs and the map's county choices. The
# CSS and script are Montana's and Wyoming's header as it was (Utah's was the same rules, reflowed).

#' Dashboard page, header, sources footer and county choices
#'
#' - `dashboard_page(state_name, ..., footer)`: the navbar page every state's dashboard is: id `"sidebar_tabs"` (the
#'   map's "View N matching jobs" link and the boot smoke test select pages by it), "<State> Education Jobs" as the
#'   title, [dashboard_theme()], the dark navbar and [dashboard_head()]. `...` are the tabs.
#' - `dashboard_head()`: the page's CSS and its script that re-measures a DataTable shown after being hidden (its
#'   columns measure zero width while hidden) and closes the phone navbar menu once a page is picked.
#' - `sources_footer(job_sources, source_dates, ...)`: the data-sources footer: the job postings line, the federal
#'   sources with their retrieval dates ([footer_retrieved()]), the state's own sources (`...`, paragraphs), the
#'   Census and BLS disclaimers and [built_with_edjobs()]. The Census Geocoder is named when `source_dates` has a
#'   "Census Geocoder" row.
#' - `county_choices(combined_map_data, state_name)`: the map's county filter: "All Counties", then each county
#'   on the map, labelled without ", <State>".
#'
#' @param state_name The state's name.
#' @param ... `dashboard_page()`: the tabs; `sources_footer()`: the state's own source paragraphs.
#' @param footer The page footer, usually `sources_footer()`.
#' @param job_sources Where the job postings come from, after "Job postings: ".
#' @param source_dates The sources' retrieval dates (`source_dates` from [read_dashboard_tables()]).
#' @param combined_map_data The map rows ([map_scales()]).
#' @return `dashboard_page()` a page; `dashboard_head()` and `sources_footer()` HTML tags; `county_choices()` a
#'   named character vector.
#' @name dashboard_page
NULL

#' @rdname dashboard_page
#' @export
dashboard_page <- function(state_name, ..., footer = NULL) {
  need_shiny_ui("dashboard_page")
  bslib::page_navbar(
    id = "sidebar_tabs",
    title = htmltools::tags$span(shiny::icon("graduation-cap"), paste0(" ", state_name, " Education Jobs")),
    window_title = paste(state_name, "Education Jobs"),
    theme = dashboard_theme(),
    fillable = FALSE,
    footer = footer,
    navbar_options = bslib::navbar_options(theme = "dark", bg = "#1e293b"),
    header = dashboard_head(),
    ...
  )
}

#' @rdname dashboard_page
#' @export
dashboard_head <- function() {
  htmltools::tags$head(
    htmltools::tags$style(htmltools::HTML("
    .bslib-page-navbar > .navbar .navbar-brand { font-weight: 600; font-size: 1.1rem; }
    .navbar .dropdown-header { font-size: 11px; letter-spacing: 0.08em; text-transform: uppercase; }
    h1.page-title { font-size: 1.6rem; font-weight: 600; margin: 4px 0 14px; }
    h3.page-title { font-size: 1.3rem; font-weight: 600; margin: 4px 0 8px; }
    .card { margin-bottom: 1rem; }
    .data-sources-footer { border-top: 1px solid var(--bs-border-color); margin: 24px 0 0; padding: 12px 16px 16px; font-size: 0.78rem; color: var(--bs-secondary-color); }
    .data-sources-footer p { margin: 0 0 4px; }
    .bslib-value-box .value-box-title { font-size: 0.85rem; }
    .bslib-value-box .value-box-showcase svg { max-width: 100%; height: auto; }
    .download-tile { border: 1px solid var(--bs-border-color); border-radius: 8px; padding: 14px;
                     height: 100%; display: flex; flex-direction: column; background: var(--bs-tertiary-bg); }
    .download-tile h4 { font-size: 15px; font-weight: 600; margin-top: 0; }
    .download-tile p { font-size: 12px; color: var(--bs-secondary-color); flex-grow: 1; }
    .leaflet-tooltip {
      max-width: min(800px, 92vw) !important;
      min-width: min(320px, 85vw) !important;
      white-space: normal !important;
      background-color: rgba(255,255,255,0.95);
      padding: 6px 10px;
      border-radius: 6px;
      border: 1px solid gray;
      font-size: 14px;
      display: inline-block;
      box-sizing: border-box;
    }
    @media (max-width: 767px) {
      .leaflet-container { height: 480px !important; }
    }
    /* Table toolbar styling */
    .table-toolbar {
      display: flex;
      align-items: center;
      justify-content: space-between;
      flex-wrap: wrap;
      gap: 10px;
      margin-bottom: 12px;
      background: #f8fafc;
      padding: 10px 14px;
      border-radius: 6px;
      border: 1px solid #e2e8f0;
    }
    .table-toolbar .form-group { margin-bottom: 0; }
    /* Clean table styling so tables do not overfill space */
    .trends-table-container {
      width: 100%;
      overflow-x: auto;
      margin-top: 10px;
    }
    .trends-table-container table {
      width: 100% !important;
      max-width: 980px !important;
      margin: 0 auto;
      border-collapse: separate;
      border-spacing: 0;
      border-radius: 6px;
      overflow: hidden;
      border: 1px solid #e2e8f0;
      background: #ffffff;
      font-size: 13.5px;
    }
    .trends-table-container th {
      background-color: #f8fafc !important;
      color: #334155;
      font-weight: 600;
      font-size: 12px;
      text-transform: uppercase;
      letter-spacing: 0.04em;
      padding: 10px 14px !important;
      border-bottom: 2px solid #e2e8f0 !important;
    }
    .trends-table-container td {
      padding: 8px 14px !important;
      border-bottom: 1px solid #f1f5f9;
      color: #1e293b;
      vertical-align: middle !important;
    }
    .trends-table-container tr:last-child td { border-bottom: none; }
    .trends-table-container tr:hover td { background-color: #f8fafc; }
    /* Light DT export buttons instead of BS5 btn-secondary blocks */
    .dt-buttons .btn {
      background: transparent !important; color: var(--bs-body-color) !important;
      border: 1px solid var(--bs-border-color) !important;
      padding: 0.2rem 0.75rem !important; font-size: 0.8rem !important;
    }
    .dt-buttons .btn:hover { background: var(--bs-tertiary-bg) !important; }
    #map_filter_count .badge { white-space: normal; text-align: left; line-height: 1.4; }
    .info-pop { font-size: 0.85rem; font-weight: 500; text-decoration: none; white-space: nowrap; }
    .info-popover { --bs-popover-max-width: 420px; font-size: 0.85rem; }
    .help-popover .popover-body { max-height: 60vh; overflow-y: auto; }
    .help-pop { color: var(--bs-secondary-color); font-size: 0.95rem; text-decoration: none; }
    .help-pop:hover, .help-pop:focus { color: var(--bs-primary); }
    .help-columns dt { font-weight: 600; margin-top: 4px; }
    .help-columns dd { margin: 0 0 2px; }
    .map-chips { margin-top: -8px; font-size: 12px; color: #64748b; line-height: 1.9; }
    .map-chips a { margin-right: 8px; font-weight: 500; }
    .bslib-sidebar-layout > .sidebar .form-group { margin-bottom: 0.75rem; }
    .page-sidebar { border: none; --_sidebar-bg: transparent; }
    /* On a phone the collapsed sidebar is just a chevron; name it. */
    @media (max-width: 575.98px) {
      .bslib-sidebar-layout.sidebar-collapsed > .collapse-toggle { width: auto; padding: 4px 10px; border: 1px solid var(--bs-border-color); border-radius: 6px; }
      .bslib-sidebar-layout.sidebar-collapsed > .collapse-toggle::after { content: 'Filters'; margin-left: 6px; font-size: 0.9rem; }
      /* Home job-type tables: drop Share on a phone so the 12-week sparkline fits without scrolling. */
      #top_k12_job_types th:nth-child(3), #top_k12_job_types td:nth-child(3),
      #top_he_job_types th:nth-child(3), #top_he_job_types td:nth-child(3) { display: none; }
    }
  ")),
    # A DT table rendered while its page or tab was hidden measures its columns
    # at zero width; re-measure whenever a page or tab is shown.
    htmltools::tags$script(htmltools::HTML("
    $(document).on('shown.bs.tab', function() {
      if ($.fn.dataTable) $.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
      // On a phone, close the collapsed navbar menu once a page is picked.
      var menu = document.querySelector('.navbar-collapse.show');
      if (menu && window.bootstrap) bootstrap.Collapse.getOrCreateInstance(menu).hide();
    });
  "))
  )
}

#' @rdname dashboard_page
#' @export
sources_footer <- function(job_sources, source_dates, ...) {
  r <- function(source) footer_retrieved(source, source_dates)
  geocoder <- !is.null(source_dates) && "Census Geocoder" %in% source_dates$Source
  htmltools::tags$footer(
    class = "data-sources-footer",
    htmltools::tags$p(htmltools::tags$strong("Data sources."), paste0("Job postings: ", job_sources)),
    htmltools::tags$p(
      paste0("U.S. Census Bureau: American Community Survey 5-Year Estimates", r("Census ACS"),
             "; Small Area Income and Poverty Estimates", r("Census SAIPE"),
             if (geocoder) paste0("; Census Geocoder", r("Census Geocoder")), "."),
      paste0("U.S. Bureau of Labor Statistics, Occupational Employment and Wage Statistics", r("BLS OEWS"),
             " and Quarterly Census of Employment and Wages", r("BLS QCEW"), "."),
      htmltools::HTML(paste0("NCES Common Core of Data", r(c("NCES CCD", "Urban CCD")), ", IPEDS", r("Urban IPEDS"),
                             " and Federal Student Aid Title IV data", r("Urban FSA"), ", via Education Data Portal, Urban Institute, ",
                             "under <a href=\"https://opendatacommons.org/licenses/by/1-0/\" target=\"_blank\" rel=\"noopener\">ODC Attribution License</a>."))
    ),
    ...,
    htmltools::tags$p(
      "This product uses the Census Bureau Data API but is not endorsed or certified by the Census Bureau.",
      "BLS.gov cannot vouch for the data or analyses derived from these data after the data have been retrieved from BLS.gov."
    ),
    built_with_edjobs()
  )
}

#' @rdname dashboard_page
#' @export
county_choices <- function(combined_map_data, state_name) {
  counties <- sort(unique(stats::na.omit(combined_map_data$County)))
  c("All Counties" = "all", stats::setNames(counties, sub(paste0(", ", state_name, "$"), "", counties)))
}
