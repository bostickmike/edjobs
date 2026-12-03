# Listing Duration tabs built on the posting spells (Mike 12-03, option A: built now behind a switch that stays
# off until the agreed checks pass at ~12-15). The old tabs read the weekly job_duration_spells.csv, whose "median"
# mixed still-listed postings in as if they had ended; these read the audited posting spells
# (build_posting_spells()) and take Kaplan-Meier medians with delayed entry over the In_Durations postings, as
# posting_durations_*.csv does.

#' Columns of the app's listing-duration file
#' @format A character vector.
#' @export
LISTING_DURATION_COLUMNS <- c("District", "Title", "Position", "Field", "Start_Date", "Start_Basis", "End_Date",
                              "Days_Listed", "Days_Before_First_Seen", "Event", "Listing", "Standing", "In_Durations")

#' How a spell's ending reads in the app
#'
#' @param ending `build_posting_spells()`'s `Ending`.
#' @return Character vector of plain labels.
#' @export
listing_ending_label <- function(ending) {
  e <- as.character(ending)
  out <- dplyr::case_when(
    e == "still listed" ~ "Still listed",
    e == "no longer listed" ~ "No longer listed",
    e == "filled" ~ "Filled (board says)",
    e == "canceled" ~ "Canceled (board says)",
    e == "review" ~ "Under review (board says)",
    e == "closed (confirmed)" ~ "Closed (its page says)",
    e == "censored: relisted next run" ~ "Relisted (not counted as an ending)",
    e == "censored: moved boards" ~ "Moved to another board (not counted)",
    e == "censored: back after a gap" ~ "Back after a gap (not counted)",
    startsWith(e, "censored: source") ~ "Board not read that update (not counted)",
    TRUE ~ e)
  out[is.na(e)] <- NA_character_
  out
}

#' The app's listing-duration rows
#'
#' One row per posting from `build_posting_spells()` output, with only what the Listing Duration tab shows and
#' needs for its medians. `Field` is the broad teaching subject for K-12 (`classify_k12_broad_category()` of
#' `classify_k12_subject()`; "Other" for non-teaching titles) and the discipline for higher ed
#' (`classify_he_faculty_category()`). `Standing` marks standing ads and pools (`Evergreen` or `Pool`), which the
#' medians always leave out (`In_Durations`).
#' @param spells `build_posting_spells()` output (as written to `posting_spells_*.csv`).
#' @param segment "k12" or "he".
#' @return Data frame with [LISTING_DURATION_COLUMNS].
#' @export
listing_duration_rows <- function(spells, segment = c("k12", "he")) {
  segment <- match.arg(segment)
  s <- as.data.frame(spells, stringsAsFactors = FALSE)
  lg <- function(x) as.logical(x) %in% TRUE
  field <- if (segment == "k12") classify_k12_broad_category(classify_k12_subject(s$Title))
           else classify_he_faculty_category(s$Title)
  event <- lg(s$Event)
  out <- data.frame(
    District = as.character(s$District), Title = as.character(s$Title), Position = as.character(s$Position),
    Field = field,
    Start_Date = substr(as.character(s$Start_Date), 1, 10),
    Start_Basis = as.character(s$Start_Basis),
    End_Date = ifelse(event, substr(as.character(s$End_Date), 1, 10), NA_character_),
    Days_Listed = round(as.numeric(s$Days_Listed), 1),
    Days_Before_First_Seen = as.numeric(s$Days_Before_First_Seen),
    Event = event,
    Listing = listing_ending_label(s$Ending),
    Standing = lg(s$Evergreen) | lg(s$Pool),
    In_Durations = lg(s$In_Durations),
    stringsAsFactors = FALSE)
  out[order(out$District, out$Start_Date, out$Title), LISTING_DURATION_COLUMNS, drop = FALSE]
}

#' Kaplan-Meier median days listed for the rows a filter leaves
#'
#' [summarize_posting_durations()] over [listing_duration_rows()] output.
#' @param rows [listing_duration_rows()] output, filtered.
#' @param group Column to group by, or NULL for all.
#' @param min_events Fewest endings for a median.
#' @return As [summarize_posting_durations()]; zero rows when nothing is left.
#' @export
listing_duration_medians <- function(rows, group = NULL, min_events = 20) {
  empty <- data.frame(Group = character(0), Postings = integer(0), Endings = integer(0), Median_Days = numeric(0),
                      Lower_95 = numeric(0), Upper_95 = numeric(0), Note = character(0), stringsAsFactors = FALSE)
  if (is.null(rows) || nrow(rows) == 0 || !any(rows$In_Durations %in% TRUE)) return(empty)
  out <- summarize_posting_durations(rows, group = group, min_events = min_events)
  if (is.null(out) || nrow(out) == 0) empty else out
}

#' Share of postings still listed by days since they went up (Kaplan-Meier)
#'
#' @param rows [listing_duration_rows()] output, filtered.
#' @param max_days Last day on the curve.
#' @return Data frame `Days`, `Still_Listed` (0-1), `At_Risk`; zero rows with fewer than 20 endings.
#' @export
listing_duration_curve <- function(rows, max_days = 180) {
  s <- rows[rows$In_Durations %in% TRUE & !is.na(rows$Days_Listed) & rows$Days_Listed >= 0, , drop = FALSE]
  if (sum(s$Event) < 20) return(data.frame(Days = numeric(0), Still_Listed = numeric(0), At_Risk = numeric(0)))
  entry <- pmax(0, s$Days_Before_First_Seen)
  entry[is.na(entry)] <- 0
  exit <- pmax(s$Days_Listed, entry + 0.5)
  fit <- survival::survfit(survival::Surv(entry, exit, s$Event) ~ 1)
  keep <- fit$time <= max_days
  data.frame(Days = c(0, fit$time[keep]), Still_Listed = c(1, fit$surv[keep]), At_Risk = c(NA, fit$n.risk[keep]))
}

# ---- UI (shown only with durations_live = TRUE) ----

#' Listing Duration tabs' footnote once the durations are live
#' @return An HTML paragraph (htmltools tag).
#' @export
listing_durations_footnote <- function() {
  htmltools::p(class = "text-muted small mt-3 mb-0",
    "Days listed run from the date the board gave as posted (or, without one, the first update that showed the ",
    "posting) to when it stopped appearing. This is how long a posting was listed, not time to fill: a listing ends when ",
    "it stops appearing, whether it was filled, canceled or taken down. Medians are Kaplan-Meier estimates, so postings ",
    "still listed count for the time seen so far, and a posting first seen after it went up counts only from then on. ",
    "The medians leave out standing ads and pools, boards that haven't changed in 12 weeks, postings already up when ",
    "their board was first read, and same-title postings that can't be told apart; a relisting, a move to another ",
    "board or an update that didn't read the board is not counted as an ending. A median needs at least 20 endings.")
}

listing_durations_body <- function(prefix, unit_label, position_label, field_label) {
  id <- function(x) paste0(prefix, "_dur_", x)
  sel <- function(x, label, all) shiny::selectInput(id(x), label, choices = stats::setNames("all", all), selected = "all")
  bslib::layout_sidebar(
    fillable = FALSE,
    class = "page-sidebar",
    sidebar = bslib::sidebar(
      title = "Filters",
      width = 260,
      shiny::selectInput(id("status"), "Listing status:",
                         choices = c("All Postings" = "all", "Still listed" = "listed", "No longer listed" = "ended"),
                         selected = "all"),
      sel("position", position_label, "All"),
      sel("field", field_label, "All"),
      sel("unit", paste0(unit_label, ":"), paste0("All ", unit_label, "s")),
      shiny::checkboxInput(id("standing"), "Show standing ads and pools in the table", value = FALSE)
    ),
    bslib::layout_column_wrap(
      width = "220px", fill = FALSE,
      shiny::uiOutput(id("median_box")),
      shiny::uiOutput(id("counted_box")),
      shiny::uiOutput(id("listed_box"))
    ),
    bslib::layout_column_wrap(
      width = "420px", fill = FALSE,
      dash_card("Median days listed by position",
                shinycssloaders::withSpinner(plotly::plotlyOutput(id("group_plot"), height = "380px")),
                info = info_popover("About this chart", htmltools::p(class = "mb-0",
                  "Kaplan-Meier median with its 95% interval, for positions with at least 20 endings under the filters."))),
      dash_card("Share of postings still listed, by days since posted",
                shinycssloaders::withSpinner(plotly::plotlyOutput(id("curve_plot"), height = "380px")),
                info = info_popover("About this chart", htmltools::p(class = "mb-0",
                  "Kaplan-Meier estimate: of postings that went up, the share still listed after each number of days.")))
    ),
    dash_card("Postings and how long they were listed",
              htmltools::div(class = "trends-table-container mt-0",
                             shinycssloaders::withSpinner(DT::DTOutput(id("table"), fill = FALSE))))
  )
}

# ---- Server ----

#' Server for a live Listing Duration tab
#'
#' Called by [dashboard_server_shared()] with `durations_live = TRUE`, once per segment.
#' @param input,output,session Shiny server arguments.
#' @param rows [listing_duration_rows()] output for the segment (`NULL` or zero rows shows empty outputs).
#' @param prefix "k12" or "he" (input and output ids `<prefix>_dur_*`).
#' @param unit_label "District" or "Institution" (the table's first column).
#' @return Called for its side effects.
#' @export
listing_durations_server <- function(input, output, session, rows, prefix, unit_label) {
  id <- function(x) paste0(prefix, "_dur_", x)
  if (is.null(rows)) rows <- as.data.frame(stats::setNames(replicate(length(LISTING_DURATION_COLUMNS), logical(0),
                                                                     simplify = FALSE), LISTING_DURATION_COLUMNS))
  choices <- function(x, all) {
    v <- sort(unique(x[!is.na(x) & nzchar(x)]))
    c(stats::setNames("all", all), stats::setNames(v, v))
  }
  shiny::updateSelectInput(session, id("position"), choices = choices(rows$Position, "All"))
  shiny::updateSelectInput(session, id("field"), choices = choices(rows$Field, "All"))
  shiny::updateSelectInput(session, id("unit"), choices = choices(rows$District, paste0("All ", unit_label, "s")))

  picked <- function(x) !is.null(x) && !identical(x, "all") && nzchar(x)
  filtered <- shiny::reactive({
    df <- rows
    st <- input[[id("status")]]
    if (identical(st, "listed")) df <- df[df$Listing %in% "Still listed", , drop = FALSE]
    if (identical(st, "ended")) df <- df[df$Event %in% TRUE, , drop = FALSE]
    if (picked(input[[id("position")]])) df <- df[df$Position %in% input[[id("position")]], , drop = FALSE]
    if (picked(input[[id("field")]])) df <- df[df$Field %in% input[[id("field")]], , drop = FALSE]
    if (picked(input[[id("unit")]])) df <- df[df$District %in% input[[id("unit")]], , drop = FALSE]
    df
  })
  # The status filter narrows the table only: a median over ended postings alone would drop the still-listed
  # ones Kaplan-Meier needs.
  for_medians <- shiny::reactive({
    df <- rows
    if (picked(input[[id("position")]])) df <- df[df$Position %in% input[[id("position")]], , drop = FALSE]
    if (picked(input[[id("field")]])) df <- df[df$Field %in% input[[id("field")]], , drop = FALSE]
    if (picked(input[[id("unit")]])) df <- df[df$District %in% input[[id("unit")]], , drop = FALSE]
    df
  })

  output[[id("median_box")]] <- shiny::renderUI({
    m <- listing_duration_medians(for_medians())
    val <- if (nrow(m) && !is.na(m$Median_Days[1])) paste0(format(m$Median_Days[1]), " days") else "Too few endings"
    sub <- if (nrow(m) && !is.na(m$Median_Days[1]))
      paste0("Median days listed (95% interval ", format(m$Lower_95[1]), "\u2013",
             ifelse(is.na(m$Upper_95[1]), "not yet reached", format(m$Upper_95[1])), ")")
    else "Median days listed (needs 20 endings)"
    kpi_value_box(val, sub, icon = shiny::icon("stopwatch"), color = "blue")
  })
  output[[id("counted_box")]] <- shiny::renderUI({
    m <- listing_duration_medians(for_medians())
    n <- if (nrow(m)) m$Postings[1] else 0L
    e <- if (nrow(m)) m$Endings[1] else 0L
    kpi_value_box(scales::comma(n), paste0("Postings in the median (", scales::comma(e), " ended)"),
                  icon = shiny::icon("list-check"), color = "purple")
  })
  output[[id("listed_box")]] <- shiny::renderUI({
    df <- for_medians()
    kpi_value_box(scales::comma(sum(df$Listing %in% "Still listed")), "Still listed now",
                  icon = shiny::icon("door-open"), color = "green")
  })

  empty_plot <- function(msg) {
    p <- ggplot2::ggplot() + ggplot2::annotate("text", x = 0.5, y = 0.5, label = msg, size = 4, color = "#666666") +
      ggplot2::theme_void()
    plotly::ggplotly(p) %>% plotly::config(displayModeBar = FALSE)
  }
  output[[id("group_plot")]] <- plotly::renderPlotly({
    m <- listing_duration_medians(for_medians(), group = "Position")
    m <- m[!is.na(m$Median_Days), , drop = FALSE]
    if (nrow(m) == 0) return(empty_plot("No position has 20 endings under these filters"))
    m$Upper_Shown <- ifelse(is.na(m$Upper_95), m$Median_Days, m$Upper_95)
    m$Group <- stats::reorder(m$Group, m$Median_Days)
    m$Tip <- paste0("<b>", m$Group, "</b><br>Median: ", format(m$Median_Days), " days<br>95% interval: ",
                    format(m$Lower_95), "\u2013", ifelse(is.na(m$Upper_95), "not yet reached", format(m$Upper_95)),
                    "<br>Postings: ", scales::comma(m$Postings), " (", scales::comma(m$Endings), " ended)")
    p <- ggplot2::ggplot(m, ggplot2::aes(x = Group, y = Median_Days, text = Tip)) +
      ggplot2::geom_linerange(ggplot2::aes(ymin = Lower_95, ymax = Upper_Shown), color = "#9bbce8", linewidth = 2) +
      ggplot2::geom_point(color = "#2a78d6", size = 3) +
      ggplot2::coord_flip() +
      ggplot2::expand_limits(y = 0) +
      ggplot2::labs(x = NULL, y = "Median days listed (bar: 95% interval)") +
      ggplot2::theme_minimal() +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank())
    plotly::ggplotly(p, tooltip = "text") %>% plotly::config(displayModeBar = FALSE)
  })
  output[[id("curve_plot")]] <- plotly::renderPlotly({
    cv <- listing_duration_curve(for_medians())
    if (nrow(cv) == 0) return(empty_plot("Fewer than 20 endings under these filters"))
    cv$Tip <- paste0("After ", format(round(cv$Days, 1)), " days: ", round(100 * cv$Still_Listed), "% still listed")
    p <- ggplot2::ggplot(cv, ggplot2::aes(x = Days, y = Still_Listed, text = Tip, group = 1)) +
      ggplot2::geom_step(color = "#2a78d6", linewidth = 0.8) +
      ggplot2::geom_hline(yintercept = 0.5, linetype = "dashed", color = "#999999", linewidth = 0.4) +
      ggplot2::scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
      ggplot2::labs(x = "Days since posted", y = "Still listed") +
      ggplot2::theme_minimal() +
      ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
    plotly::ggplotly(p, tooltip = "text") %>% plotly::config(displayModeBar = FALSE)
  })

  output[[id("table")]] <- DT::renderDT({
    df <- filtered()
    if (!isTRUE(input[[id("standing")]])) df <- df[!(df$Standing %in% TRUE), , drop = FALSE]
    df <- df[order(-df$Days_Listed), , drop = FALSE]
    show <- data.frame(df$District, df$Title, df$Position, df$Start_Date,
                       ifelse(df$Start_Basis %in% "board posted date", "Board's posted date", "First update that showed it"),
                       ifelse(is.na(df$End_Date), "", df$End_Date), df$Days_Listed, df$Listing,
                       ifelse(df$In_Durations, "Yes", "No"), stringsAsFactors = FALSE)
    names(show) <- c(unit_label, "Title", "Position", "Listed from", "Start from", "Ended", "Days listed", "Listing",
                     "In the median")
    DT::datatable(show, rownames = FALSE, escape = TRUE, extensions = "Buttons",
                  options = list(pageLength = 15, lengthMenu = c(10, 15, 25, 50, 100), dom = "Bfrtip",
                                 buttons = c("copy", "csv", "excel")))
  })
  invisible(NULL)
}
