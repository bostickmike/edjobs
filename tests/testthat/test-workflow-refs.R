test_that("stale_edjobs_refs() lists every edjobs reference not at the pinned tag", {
  repo <- withr::local_tempdir()
  writeLines("1.2.0", file.path(repo, "EDJOBS_VERSION"))
  dir.create(file.path(repo, ".github", "workflows"), recursive = TRUE)
  writeLines(c("jobs:", "  a:", "    uses: bostickmike/edjobs/.github/workflows/weekly-run.yml@v1.2.0",
               "  b:", "    uses: bostickmike/edjobs/.github/workflows/presence.yml@v0.15.0   # old",
               "  c:", "    steps:", "      - uses: bostickmike/edjobs/.github/actions/setup-r-env@my-branch",
               "      - uses: actions/checkout@v4"),
             file.path(repo, ".github", "workflows", "x.yml"))
  s <- stale_edjobs_refs(repo)
  expect_equal(s$line, c(5L, 8L))
  expect_equal(s$expected, c("bostickmike/edjobs/.github/workflows/presence.yml@v1.2.0",
                             "bostickmike/edjobs/.github/actions/setup-r-env@v1.2.0"))
  expect_equal(s$file, rep(".github/workflows/x.yml", 2))
  writeLines("jobs: {}", file.path(repo, ".github", "workflows", "x.yml"))
  expect_equal(nrow(stale_edjobs_refs(repo)), 0)
})

test_that("no workflow env block repeats a name in another case", {
  # Actions reads env keys case-insensitively: http_proxy beside HTTP_PROXY made pr-tests.yml and weekly-run.yml
  # invalid files in 0.196.0-0.196.2, so every state's PR checks failed in 0 s.
  dir <- testthat::test_path("..", "..", ".github", "workflows")
  skip_if_not(dir.exists(dir), "no .github/workflows (installed package)")
  dupes <- character(0)
  walk <- function(x, where) {
    if (!is.list(x)) return(invisible())
    if (!is.null(x$env) && is.list(x$env)) {
      k <- toupper(names(x$env))
      if (anyDuplicated(k)) dupes <<- c(dupes, paste(where, unique(k[duplicated(k)]), sep = ": "))
    }
    for (n in seq_along(x)) walk(x[[n]], where)
  }
  for (f in list.files(dir, pattern = "[.]ya?ml$", full.names = TRUE)) walk(yaml::read_yaml(f), basename(f))
  expect_equal(dupes, character(0))
})
