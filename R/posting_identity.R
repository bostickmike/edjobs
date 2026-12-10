# Posting identity: one ID per posting per run, the same rule in every state (Utah phase 0, gap 2).

#' The board a K-12 row came from
#'
#' The link's host (without `www.`), plus the tenant for AppliTrack, whose host every district shares
#' (`"applitrack.com/bgh2"`); `"no link"` for a blank or non-web link. A statewide feed's own page can be named instead
#' of its host through `feeds` (Wyoming: `c("WSBA statewide feed" = "https://www.wsba-wy.org/vacancies")`). Moved from
#' Wyoming's `posting_spells.R` (`k12_posting_source()`), with the feed page as an argument.
#' @param url Character vector of posting links.
#' @param feeds Named character vector: a feed page's url (compared in lower case) to the board name its rows get.
#' @return Character vector, one board per link.
#' @examples
#' k12_posting_board(c("https://www.applitrack.com/bgh2/onlineapp/default.aspx?AppliTrackJobId=337",
#'                     "https://www.example-sd.org/jobs", NA))
#' @export
k12_posting_board <- function(url, feeds = NULL) {
  u <- tolower(spell_text(url))
  host <- sub("^https?://(www\\.)?([^/?#]+).*$", "\\2", u)
  tenant <- ifelse(grepl("applitrack\\.com/[^/]+/", u), sub("^.*applitrack\\.com/([^/]+)/.*$", "/\\1", u), "")
  out <- ifelse(is.na(u) | !nzchar(u) | !grepl("^https?://", u), "no link", paste0(host, tenant))
  for (f in names(feeds)) out[!is.na(u) & u == tolower(feeds[[f]])] <- f
  out
}

#' A fetcher's own posting ID, in the form [k12_link_posting_id()] gives
#'
#' Lower case and trimmed; blank, `NA` and fallback IDs (Wyoming's old `"fallback | ..."`, [k12_posting_identity()]'s
#' `"fb | ..."`) are `NA`, so a rebuild from the archives builds a fallback again from the fields; SchoolSpring's `"schoolspring:<slug>-<n>"`
#' is `"schoolspring:<n>"`, as its link gives. Moved from Wyoming's `k12_he_classification.R`.
#' @param posting_id Character vector (a raw row's `posting_id`).
#' @return Character vector, `NA` where there is no ID.
#' @export
k12_source_posting_id <- function(posting_id) {
  p <- tolower(trimws(as.character(posting_id)))
  p[is.na(p) | !nzchar(p) | startsWith(p, "fallback") | startsWith(p, "fb | ")] <- NA_character_
  sub("^schoolspring:[^0-9]*?(\\d+)$", "schoolspring:\\1", p)
}

#' A posting's own page or file as its ID
#'
#' A link to one posting's own page or file that carries no platform job number: a PDF (`4.files.edl.io/.../x.pdf`,
#' `resources.finalsite.net/...pdf`), a Trakstar posting (`/jobs/<code>/`), a slug page (`/jobs/substitutes-needed`),
#' or a page keyed by `?id=` / `?jobId=`. Its ID is `"url:<the link in lower case>"` (Montana's form since before the
#' package). Mike's decision 2 (2026-11-28), measured on both states' updates since 2026-08-01: of the same district +
#' title held once in consecutive updates (MT 353, WY 96), the link changed in none. Such a link held by two titles in
#' one run is a board page, and [k12_posting_identity()] does not use it there. Moved from Montana's
#' `is_stable_posting_url()`. Statewide feed pages (OPI's `frmJobListingPublic.aspx`) don't match.
#' @param url Character vector of posting links.
#' @return Character vector, `NA` where the link is not such a page.
#' @examples
#' k12_page_posting_id(c("https://4.files.edl.io/ab12/para.pdf", "https://stlabre.hire.trakstar.com/jobs/fk0pace/",
#'                       "https://www.example-sd.org/employment"))
#' @export
k12_page_posting_id <- function(url) {
  u <- trimws(fix_title_encoding(as.character(url)))
  hit <- !is.na(u) & grepl("^https?://", u, ignore.case = TRUE) &
    grepl("(/jobs?/[^/?#]+|/job-list/[^/?#]+|/opening/\\d+|ViewJob\\.aspx\\?JobID=|[?&](jobId|jobID|id|AppliTrackJobId)=|\\.pdf(?:[?#]|$))",
          u, perl = TRUE)
  out <- rep(NA_character_, length(u))
  out[hit] <- paste0("url:", tolower(u[hit]))
  out
}

# The link IDs k12_link_posting_id() and k12_source_posting_id() give: a platform's own job number (or GUID).
K12_NUMBERED_LINK_ID_RX <- "^(applitrack|schoolspring|paylocity|redrover|tedk12|tylerportico|tylermunis|bamboohr|bie|usajobs):"

# A link held by two titles in one run is a board page, not a posting's -- except a platform job number, which names
# one posting however the title is worded (WY 08-01 to 11-27: 62 of 62 such cases were one posting, a WSBA copy
# with "Closes 1/24" added, a title edited between two link forms, or one Red Rover opening listed twice). Shared by
# k12_posting_identity() and the daily presence check (presence_rows()), so both key a posting alike.
drop_board_page_ids <- function(link_id, title, run = rep("", length(link_id))) {
  t <- spell_key(title)
  numbered <- !is.na(link_id) & grepl(K12_NUMBERED_LINK_ID_RX, link_id)
  shared <- !is.na(link_id) & !numbered &
    stats::ave(t, run, link_id, FUN = function(x) length(unique(x)) > 1) == "TRUE"
  link_id[shared] <- NA_character_
  link_id
}

#' One ID per posting per run
#'
#' A posting's ID is its own per-posting link ([k12_link_posting_id()], else the fetcher's [k12_source_posting_id()],
#' else its own page or file, [k12_page_posting_id()], since 0.118.0).
#' A link held by two or more titles in one run is a board page, not a posting's, and is not used, unless it is a
#' platform's job number (`applitrack:`, `schoolspring:`, ...), which names one posting however its title is worded
#' (0.117.0). A posting with no
#' such link gets **district + board + title + posted date, numbered within the run** (`"#1"`, `"#2"` for two rows
#' alike in all four). Mike chose this rule on 2026-11-28 from a replay of every update since 2026-08-01
#' (`claude-notes/2026-11-28_gap2-posting-id/README.md`): it split one posting into two IDs 65 times in Montana and 3 in
#' Wyoming, all from a changed posted date, against 591 / 168 for Montana's old key (which also held location and the
#' source label, fields the pipeline's own changes kept moving), and it keeps every row. The posted date stays in: a
#' re-dated ad or a same-title relisting is a new posting. Wyoming's Listing Duration used this rule
#' (`assign_posting_identity()`); the differences are the date, now written `YYYY-MM-DD`, and the parts joined with
#' `" | "` (printable in the published files; 0.116.0), neither of which changes which rows group together. A fallback
#' ID reads `"fb | <district> | <board> | <title> | <posted>#<n>"`.
#'
#' Two postings alike in all four are told apart only by their order on the board: counts are right, but if the board
#' reorders them their IDs swap.
#' @param rows A data frame with `District`, `title`, `url` and `date_posted` (text or `Date`; blank is allowed), and
#'   `posting_id` if the fetcher gave one.
#' @param run The run each row belongs to (e.g. `Run_Date`), for a panel of several runs; `NULL` is one run.
#' @param link_id Per-posting IDs, one per row (`NA` where none); by default the link's, else the fetcher's.
#' @param board The board of each row; by default [k12_posting_board()] of its link.
#' @return `rows` with `Posting_ID` and `Posting_Identity_Method` (`"Stable per-posting ID"` or
#'   `"Source fallback: district + board + title + posted date"`).
#' @examples
#' rows <- data.frame(District = "Toyland SD", title = c("Grade 3 Teacher", "Para", "Para"),
#'                    url = "https://toyland.example/jobs", date_posted = "2026-11-02")
#' k12_posting_identity(rows)[c("title", "Posting_ID")]
#' @export
k12_posting_identity <- function(rows, run = NULL, link_id = NULL, board = NULL) {
  n <- nrow(rows)
  if (n == 0) {
    rows$Posting_ID <- character(0); rows$Posting_Identity_Method <- character(0)
    return(rows)
  }
  missing <- setdiff(c("District", "title", "url", "date_posted"), names(rows))
  if (length(missing)) stop("k12_posting_identity(): rows lack ", paste(missing, collapse = ", "))
  if (is.null(link_id)) {
    source_id <- if ("posting_id" %in% names(rows)) k12_source_posting_id(rows$posting_id) else rep(NA_character_, n)
    link_id <- dplyr::coalesce(k12_link_posting_id(rows$url), source_id, k12_page_posting_id(rows$url))
  }
  if (is.null(board)) board <- k12_posting_board(rows$url)
  if (is.null(run)) run <- rep("", n)
  run <- as.character(run)
  stopifnot(length(link_id) == n, length(board) == n, length(run) == n)
  t <- spell_key(rows$title)
  link_id <- drop_board_page_ids(link_id, rows$title, run)
  stable <- !is.na(link_id)
  posted <- as.character(rows$date_posted)
  posted[is.na(posted)] <- ""
  base <- paste("fb", spell_key(rows$District), board, t, posted, sep = " | ")
  occ <- stats::ave(seq_len(n), base, run, FUN = seq_along)
  rows$Posting_ID <- ifelse(stable, link_id, paste0(base, "#", occ))
  rows$Posting_Identity_Method <- ifelse(stable, "Stable per-posting ID",
                                         "Source fallback: district + board + title + posted date")
  rows
}

#' A K-12 row's key in the daily presence check
#'
#' The row's `Posting_ID` when it is a stable per-posting ID (the key [presence_rows()] gives the same posting on its
#' board), else `NA`. For an app's `.Link_Key` (`posting_last_seen()`); Utah since 0.171.0. Montana and Wyoming pass
#' [k12_link_posting_id()] of the link, the same key on the platforms their daily check reads.
#' @param posting_id,method `Posting_ID` and `Posting_Identity_Method` from [k12_posting_identity()].
#' @return Character vector.
#' @export
posting_presence_key <- function(posting_id, method) {
  ifelse(!is.na(method) & method == "Stable per-posting ID", as.character(posting_id), NA_character_)
}
