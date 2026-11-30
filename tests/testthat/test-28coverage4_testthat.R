## More unit tests for code that the CI coverage run (NOT_CRAN=true, CI=true) never reached.
## Everything here runs offline, installs nothing, and mocks whatever would reach the network.

# ---------------------------------------------------------------------------
# rmEmptyFiles
# ---------------------------------------------------------------------------
test_that("rmEmptyFiles deletes only the files that are too small", {
  td <- withr::local_tempdir()
  big <- file.path(td, "big.txt")
  small <- file.path(td, "small.txt")
  absent <- file.path(td, "absent.txt")
  mk <- function() {
    writeLines(strrep("a", 500), big)
    writeLines("a", small)
  }

  mk()
  expect_identical(Require:::rmEmptyFiles(c(big, small)), c(TRUE, FALSE))
  expect_true(file.exists(big))
  expect_false(file.exists(small))

  ## order does not matter, and a missing file or an NA is just FALSE
  mk()
  expect_identical(Require:::rmEmptyFiles(c(NA, small, absent, big)), c(FALSE, FALSE, FALSE, TRUE))
  expect_true(file.exists(big))
  expect_false(file.exists(small))

  ## nothing too small: nothing removed
  mk()
  expect_identical(Require:::rmEmptyFiles(c(big, small), minSize = 1), c(TRUE, TRUE))
  expect_true(all(file.exists(c(big, small))))

  ## minSize is respected
  expect_identical(Require:::rmEmptyFiles(c(big, small), minSize = 1000), c(FALSE, FALSE))
  expect_false(any(file.exists(c(big, small))))

  expect_identical(Require:::rmEmptyFiles(character()), logical())
  expect_identical(Require:::rmEmptyFiles(NA_character_), FALSE)
})

# ---------------------------------------------------------------------------
# trimRedundancies -- strict `>` and `<`
# ---------------------------------------------------------------------------
test_that("trimRedundancies keeps the most restrictive of several strict bounds", {
  withr::local_options(Require.verbose = -2)
  tr <- function(x) trimRedundancies(toPkgDTFull(x))$packageFullName

  ## upper bounds: the lowest one is the one that binds
  expect_identical(tr(c("a (<1.0)", "a (<2.0)")), "a (<1.0)")
  expect_identical(tr(c("a (<2.0)", "a (<1.0)")), "a (<1.0)")
  expect_identical(tr(c("a (<=2.0)", "a (<=1.0)")), "a (<=1.0)")
  ## lower bounds: the highest one
  expect_identical(tr(c("a (>1.0)", "a (>2.0)")), "a (>2.0)")
  expect_identical(tr(c("a (>2.0)", "a (>1.0)")), "a (>2.0)")

  ## several packages at once, with an unversioned duplicate
  expect_identical(
    tr(c("a (<1.0)", "a (<2.0)", "a (<3.0)", "b (>1.0)", "b (>2.0)", "c", "c (<0.5)", "c (<0.2)")),
    c("a (<1.0)", "b (>2.0)", "c (<0.2)"))

  ## a satisfiable range keeps its tightest pair
  expect_identical(tr(c("a (>1.0)", "a (>1.5)", "a (<3.0)", "a (<2.0)")), c("a (>1.5)", "a (<2.0)"))
})
