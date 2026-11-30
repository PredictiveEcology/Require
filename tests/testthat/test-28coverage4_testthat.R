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

# ---------------------------------------------------------------------------
# lessThanToAt -- more than one `<` / `<=` package
# ---------------------------------------------------------------------------
test_that("lessThanToAt pins each package against its own constraint", {
  withr::local_options(Require.verbose = -2)
  local_mocked_bindings(
    pkgHistoryVersions = function(pkgNoVersion, ...) {
      if (pkgNoVersion == "zzz") {
        data.frame(Version = c("0.1", "0.2", "0.3"))
      } else {
        data.frame(Version = c("1.0.0", "1.5.0", "2.0.0", "2.5.0", "3.0.0"))
      }
    },
    .package = "Require")

  expect_identical(Require:::lessThanToAt(c("x", "aaa (<2.0.0)", "bbb (<3.0.0)")),
                   c("x", "aaa@1.5.0", "bbb@2.5.0"))
  expect_identical(Require:::lessThanToAt(c("aaa (<=1.0.0)", "bbb (<=1.5.0)", "ccc (<= 2.5.0)")),
                   c("aaa@1.0.0", "bbb@1.5.0", "ccc@2.5.0"))
  ## each from its own history, in the order given; the unresolvable one is left as it was
  expect_warning(
    out <- Require:::lessThanToAt(c("zzz (<0.3)", "x", "aaa (<=2.0.0)", "ccc (<0.5)")),
    "Please change required version")
  expect_identical(out, c("zzz@0.2", "x", "aaa@2.0.0", "ccc (<0.5)"))
})

test_that("lessThanToAt leaves a GitHub ref alone when its version is not OK or it has no history", {
  withr::local_options(Require.verbose = -2)
  asked <- character()
  local_mocked_bindings(
    pakCheckGHversionOK = function(pkg, ...) !grepl("ghBad", pkg),
    pkgHistoryVersions = function(pkgNoVersion, ...) {
      asked <<- c(asked, pkgNoVersion)
      if (grepl("/", pkgNoVersion)) NULL else data.frame(Version = c("1.0.0", "1.5.0", "2.0.0"))
    },
    .package = "Require")

  pkgs <- c("acct/ghOK@main (<2.0.0)", "acct/ghBad@main (<3.0.0)", "aaa (<2.0.0)")
  expect_identical(Require:::lessThanToAt(pkgs), c(pkgs[1:2], "aaa@1.5.0"))
  ## the GitHub ref whose version is not OK is not looked up at all
  expect_identical(asked, c("acct/ghOK@main", "aaa"))
})

# ---------------------------------------------------------------------------
# cleanPkgs
# ---------------------------------------------------------------------------
test_that("cleanPkgs tidies the spacing of version specifications, also inside lists", {
  expect_identical(Require:::cleanPkgs(c("a  (>=  1.0)", "b\n(==2)")), c("a (>= 1.0)", "b (== 2)"))

  ## a plain list: each element is cleaned (this recursed without end)
  expect_identical(Require:::cleanPkgs(list("a  (>=  1.0)", c("b\n(==2)", "c"))),
                   list("a (>= 1.0)", c("b (== 2)", "c")))

  ## a list of data.tables: the two package columns are cleaned
  dts <- list(x = data.table::data.table(packageFullName = "a  (>=   1.0)", parentPackage = "p\t (== 1)"))
  out <- Require:::cleanPkgs(dts)
  expect_named(out, "x")
  expect_identical(out$x$packageFullName, "a (>= 1.0)")
  expect_identical(out$x$parentPackage, "p (== 1)")
})
