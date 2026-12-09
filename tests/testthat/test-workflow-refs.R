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
