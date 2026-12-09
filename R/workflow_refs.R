#' edjobs references in a state's GitHub workflows that aren't at its pinned tag
#'
#' Every `uses: bostickmike/edjobs/...@<ref>` in the state's `.github/` (workflows and actions) should be
#' `@v<EDJOBS_VERSION>`: a branch ref left over from a test dispatch would run unreviewed workflow code on main, and a
#' stale tag runs old steps against the new package (MT and WY called presence, live-check and upkeep at tags from
#' November until 2026-12-09, when one rule made every ref follow the pin). A state test fails on any row.
#' @param repo The state repo.
#' @return A data frame (`file`, `line`, `uses`, `expected`), one row per reference at another ref.
#' @export
stale_edjobs_refs <- function(repo = ".") {
  pinned <- trimws(readLines(file.path(repo, "EDJOBS_VERSION"), warn = FALSE)[1])
  files <- list.files(file.path(repo, ".github"), pattern = "\\.ya?ml$", recursive = TRUE, full.names = TRUE)
  rows <- lapply(files, function(f) {
    lines <- readLines(f, warn = FALSE)
    hit <- grep("^\\s*-?\\s*uses:\\s*bostickmike/edjobs/", lines)
    if (!length(hit)) return(NULL)
    uses <- trimws(sub("#.*$", "", sub("^\\s*-?\\s*uses:\\s*", "", lines[hit])))
    data.frame(file = sub(paste0("^", normalizePath(repo), "/?"), "", normalizePath(f)), line = hit, uses = uses,
               expected = paste0(sub("@.*$", "", uses), "@v", pinned), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, c(list(data.frame(file = character(0), line = integer(0), uses = character(0),
                                          expected = character(0))), rows))
  out <- out[out$uses != out$expected, , drop = FALSE]
  rownames(out) <- NULL
  out
}
