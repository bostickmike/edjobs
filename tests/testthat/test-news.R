# 0.148.0-0.150.0 shipped with no NEWS.md entry (found 2026-12-02): every version bump needs its heading.
test_that("NEWS.md has a heading for the DESCRIPTION version", {
  root <- test_path("..", "..")
  skip_if_not(file.exists(file.path(root, "NEWS.md")), "NEWS.md not in the installed package")
  version <- read.dcf(file.path(root, "DESCRIPTION"), fields = "Version")[1, 1]
  news <- readLines(file.path(root, "NEWS.md"), warn = FALSE)
  expect_true(paste("# edjobs", version) %in% news, info = paste("no '# edjobs", version, "' heading in NEWS.md"))
})
