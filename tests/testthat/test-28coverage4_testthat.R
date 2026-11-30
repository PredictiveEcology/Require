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
