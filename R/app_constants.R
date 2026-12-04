# Constants every state's app.R had the same copy of (app data-loading move, slice 1, 2026-12-03): the category
# collapse maps, the trend charts' palettes, the Jobs table's hidden helper columns and the "not marked" notes.
# The category names are the classifier's (classify_k12_broad_category(), classify_he_category()), so they live
# with it. An app.R must not define its own copy: it would mask these (check_data_quality() fails on one).
#
# The palettes (from Wyoming's app.R): one fixed hex per category, shared by every chart in its section, so a
# category is never a different color on the current-snapshot chart than on the trend chart. The first 8 slots (by
# all-time volume) are the validated categorical palette from the dataviz skill (fixed order, CVD-checked); slots
# past 8 extend it with further well-separated hues for the lower-volume categories rather than cycling a slot. The
# collapsed ("Simple") and detailed views have separate palettes since they are different category sets.

#' Shared dashboard constants
#'
#' Category collapse maps, trend-chart palettes, the Jobs table's hidden helper columns and the "not marked"
#' notes that every state's dashboard uses.
#'
#' - `k12_collapse_map`, `he_collapse_map`: detail category -> broad category for the collapsed trend charts
#'   (a category not named keeps its own name).
#' - `BASE8`, `EXT_HUES`: the categorical palette (8 base hues, 10 extension hues).
#' - `K12_CATEGORY_COLORS_AGG`, `K12_CATEGORY_COLORS_DETAIL`, `HE_CATEGORY_COLORS_AGG`,
#'   `HE_CATEGORY_COLORS_DETAIL`: one color per category, named by category.
#' - `HIDDEN_COLS`: helper columns the app adds to the postings and leaves out of tables and downloads.
#' - `NOT_MARKED_SHOWING`, `NOT_MARKED_SHOWING_HE`: what the "not marked" switch leaves out, for the
#'   "Showing:" lines.
#' - `WINDOW_WEEKS`: weeks the trend charts' date range spans by default (52).
#' - `VACANCY_RATE_MIN_FTE`: the fewest FTE teachers or faculty a map dot needs for a vacancy rate (10).
#' - `IPEDS_SALARY_SOURCE_URL`: where the IPEDS salary figures are read (the Urban Institute's Education Data Portal).
#' @name dashboard_constants
#' @aliases k12_collapse_map he_collapse_map BASE8 EXT_HUES K12_CATEGORY_COLORS_AGG K12_CATEGORY_COLORS_DETAIL
#'   HE_CATEGORY_COLORS_AGG HE_CATEGORY_COLORS_DETAIL HIDDEN_COLS NOT_MARKED_SHOWING NOT_MARKED_SHOWING_HE
#'   WINDOW_WEEKS VACANCY_RATE_MIN_FTE IPEDS_SALARY_SOURCE_URL
NULL

#' @export
#' @rdname dashboard_constants
k12_collapse_map <- c(
  "Elementary" = "Elementary & Early Childhood",
  "Early Childhood" = "Elementary & Early Childhood",
  "SpEd - General" = "Special Education",
  "SpEd - Resource/LS" = "Special Education",
  "Math" = "Core Academic",
  "Science" = "Core Academic",
  "Engl. LA" = "Core Academic",
  "Soc. St." = "Core Academic",
  "Language" = "Core Academic",
  "CTE - Trades/Ag" = "CTE",
  "CTE - Biz/Family" = "CTE",
  "Music" = "Arts & Enrichment",
  "Art" = "Arts & Enrichment",
  "Physical Education" = "Arts & Enrichment",
  "Library Media" = "Arts & Enrichment",
  "Gifted and Talented" = "Arts & Enrichment"
)

#' @export
#' @rdname dashboard_constants
he_collapse_map <- c(
  "CTE - Trades & Engineering" = "CTE / Career-Technical",
  "CTE - Health Sciences" = "CTE / Career-Technical",
  "CTE - Business & Computing" = "CTE / Career-Technical",
  "Culinary/Hospitality" = "CTE / Career-Technical",
  "Science" = "STEM",
  "Math" = "STEM",
  "Humanities" = "Humanities & Social Sciences",
  "Social Science" = "Humanities & Social Sciences",
  "History" = "Humanities & Social Sciences",
  "Language" = "Humanities & Social Sciences",
  "Criminal Justice" = "Humanities & Social Sciences",
  "Legal" = "Humanities & Social Sciences",
  "Human Services" = "Humanities & Social Sciences",
  "Education" = "Humanities & Social Sciences",
  "The Arts" = "Arts & Physical Education",
  "Physical Education" = "Arts & Physical Education",
  "Extension/Outreach" = "Extension/Outreach & Library",
  "Library" = "Extension/Outreach & Library"
)

#' @export
#' @rdname dashboard_constants
EXT_HUES <- c("#8B5E34", "#5C7A99", "#7A7A3D", "#767671", "#2E8B87",
              "#C77DA8", "#B8860B", "#6B5B95", "#4A6670", "#D97757")

#' @export
#' @rdname dashboard_constants
BASE8 <- c("#2a78d6", "#eb6834", "#1baf7a", "#eda100", "#e87ba4", "#008300", "#4a3aa7", "#e34948")

#' @export
#' @rdname dashboard_constants
K12_CATEGORY_COLORS_AGG <- stats::setNames(BASE8[1:5], c(
  "Special Education", "Core Academic", "Elementary & Early Childhood",
  "Arts & Enrichment", "CTE"
))

#' @export
#' @rdname dashboard_constants
K12_CATEGORY_COLORS_DETAIL <- stats::setNames(c(BASE8, EXT_HUES[1:8]), c(
  "Elementary", "SpEd - General", "SpEd - Resource/LS", "Music", "Math",
  "Engl. LA", "Science", "CTE - Trades/Ag", "Language", "CTE - Biz/Family",
  "Soc. St.", "Physical Education", "Early Childhood", "Art", "Library Media",
  "Gifted and Talented"
))

#' @export
#' @rdname dashboard_constants
HE_CATEGORY_COLORS_AGG <- stats::setNames(BASE8[1:5], c(
  "CTE / Career-Technical", "Humanities & Social Sciences", "STEM",
  "Arts & Physical Education", "Extension/Outreach & Library"
))

#' @export
#' @rdname dashboard_constants
HE_CATEGORY_COLORS_DETAIL <- stats::setNames(c(BASE8, EXT_HUES), c(
  "CTE - Trades & Engineering", "Science", "CTE - Health Sciences", "CTE - Business & Computing",
  "The Arts", "Humanities", "Social Science", "Extension/Outreach", "Math",
  "History", "Education", "Culinary/Hospitality", "Physical Education",
  "Library", "Language", "Criminal Justice", "Legal", "Human Services"
))

#' @export
#' @rdname dashboard_constants
HIDDEN_COLS <- c(".Pay_Value", ".Pay_Unit", ".Map_Name", ".Job_Type", ".Not_Marked", ".Link_Key", ".Run_Date")

#' @export
#' @rdname dashboard_constants
NOT_MARKED_SHOWING <- "excluding substitutes, coaching and postings marked part-time, student or temporary"

#' @export
#' @rdname dashboard_constants
NOT_MARKED_SHOWING_HE <- "excluding adjunct, part-time, student and temporary postings"

# The names above, for the check that no app.R redefines one.
dashboard_constant_names <- function() {
  c("k12_collapse_map", "he_collapse_map", "EXT_HUES", "BASE8", "K12_CATEGORY_COLORS_AGG",
    "K12_CATEGORY_COLORS_DETAIL", "HE_CATEGORY_COLORS_AGG", "HE_CATEGORY_COLORS_DETAIL", "HIDDEN_COLS",
    "NOT_MARKED_SHOWING", "NOT_MARKED_SHOWING_HE", "WINDOW_WEEKS", "VACANCY_RATE_MIN_FTE", "IPEDS_SALARY_SOURCE_URL")
}

#' @export
#' @rdname dashboard_constants
WINDOW_WEEKS <- 52

#' @export
#' @rdname dashboard_constants
VACANCY_RATE_MIN_FTE <- 10

#' @export
#' @rdname dashboard_constants
IPEDS_SALARY_SOURCE_URL <- "https://educationdata.urban.org"
