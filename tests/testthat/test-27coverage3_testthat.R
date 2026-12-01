## Unit tests for code that the CI coverage run (NOT_CRAN=true, CI=true) never reached.
## Everything here runs offline, installs nothing, and mocks whatever would reach the network.

# ---------------------------------------------------------------------------
# confirmEqualsDontViolateInequalitiesThenTrim -- `==` against `>=` / `>` / `<`
# ---------------------------------------------------------------------------
test_that("an `==` pin that violates a `>=` floor is dropped and the floor pinned to its minimum", {
  withr::local_options(Require.verbose = -2)
  f <- Require:::confirmEqualsDontViolateInequalitiesThenTrim

  out <- f(toPkgDTFull(c("a (==1.0)", "a (>= 2.0)", "b")))
  expect_identical(out$Package, c("a", "b"))
  a <- out[Package == "a"]
  expect_identical(a$packageFullName, "a (== 2.0)")
  expect_identical(a$inequality, "==")
  expect_identical(a$versionSpec, "2.0")
  expect_identical(a$installResult, Require:::msgPackageViolation)
  expect_true(is.na(out[Package == "b"]$installResult))

  ## the rejected and kept versions are recorded for later reporting
  viol <- get("violations", envir = Require:::pkgEnv())
  expect_identical(viol$packageFullName, c("a (>= 2.0)", "a (==1.0)"))
  expect_identical(viol$versionToKeep, c("2.0", ""))

  ## it says so at verbose >= 1
  suppressMessages(expect_message(f(toPkgDTFull(c("a (==1.0)", "a (>= 2.0)")), verbose = 1),
                                  "version requirements can not be met"))
})

test_that("an `==` pin that satisfies the inequalities wins, and the inequalities are dropped", {
  withr::local_options(Require.verbose = -2)
  f <- Require:::confirmEqualsDontViolateInequalitiesThenTrim

  out <- f(toPkgDTFull(c("a (==3.0)", "a (>= 2.0)", "b")))
  expect_identical(out$packageFullName, c("a (==3.0)", "b"))
  expect_null(out[["installResult"]])

  ## strict `>` that the pin satisfies
  out <- f(toPkgDTFull(c("a (>1.0)", "a (== 2.0)")))
  expect_identical(out$packageFullName, "a (== 2.0)")

  ## two pins, one floor: the pin that satisfies the floor is the one kept
  out <- f(toPkgDTFull(c("a (==1.0)", "a (==2.0)", "a (>=1.5)")))
  expect_identical(out$packageFullName, "a (==2.0)")
})

test_that("ifViolation = 'stop' leaves the conflicting rows in place", {
  withr::local_options(Require.verbose = -2)
  out <- Require:::confirmEqualsDontViolateInequalitiesThenTrim(
    toPkgDTFull(c("a (==1.0)", "a (>= 2.0)")), ifViolation = "stop")
  expect_identical(out$packageFullName, c("a (==1.0)", "a (>= 2.0)"))
  expect_null(out[["installResult"]])
})

test_that("unversioned duplicates and non-versioned parents are dropped before the comparison", {
  withr::local_options(Require.verbose = -2)
  f <- Require:::confirmEqualsDontViolateInequalitiesThenTrim

  ## "a" alone means "any version", so it adds nothing once "a (>= 2.0)" is there
  out <- f(toPkgDTFull(c("a", "a (>= 2.0)", "b (==1.0)")))
  expect_identical(out$packageFullName, c("a (>= 2.0)", "b (==1.0)"))

  ## with a parentPackage column, rows from an unversioned parent ("c") are dropped when
  ## the package also has rows from the user (NA) or from a versioned parent
  dt <- toPkgDTFull(c("a (==1.0)", "a (>= 2.0)", "a (>= 0.5)"))
  dt[, parentPackage := c(NA, "b (>= 1.0)", "c")]
  out <- f(dt)
  expect_identical(out$packageFullName, "a (== 2.0)")
  expect_identical(out$parentPackage, "b (>= 1.0)")
})

test_that("a `>` floor already implied by a `>=` floor is dropped", {
  withr::local_options(Require.verbose = -2)
  ## b has an `==` and a `>=`, which is what switches the comparison block on
  out <- Require:::confirmEqualsDontViolateInequalitiesThenTrim(
    toPkgDTFull(c("a (>1.0)", "a (>= 2.0)", "b (==1.0)", "b (>=0.5)")))
  expect_identical(out$packageFullName, c("a (>= 2.0)", "b (==1.0)"))
})

test_that("opposite inequalities that cannot both hold keep the lower bound", {
  withr::local_options(Require.verbose = -2)
  f <- Require:::confirmEqualsDontViolateInequalitiesThenTrim

  out <- f(toPkgDTFull(c("a (>3.0)", "a (<= 2.0)")))
  expect_identical(out$packageFullName, "a (>3.0)")
  expect_identical(out$installResult, Require:::msgPackageViolation)

  ## a satisfiable range is left alone
  out <- f(toPkgDTFull(c("a (>=1.0)", "a (<= 2.0)")))
  expect_identical(out$packageFullName, c("a (>=1.0)", "a (<= 2.0)"))
  expect_null(out[["installResult"]])
})

test_that("a rejected `==` pin against a strict `>` floor is not pinned to the excluded version", {
  ## `== 2.0` does not satisfy `> 2.0`, so the strict floor is kept as it is
  f <- Require:::confirmEqualsDontViolateInequalitiesThenTrim
  out <- f(toPkgDTFull(c("a (==1.0)", "a (> 2.0)")), verbose = -2)
  expect_identical(out$packageFullName, "a (> 2.0)")
  expect_identical(out$inequality, ">")
  expect_identical(out$versionSpec, "2.0")
  expect_identical(out$installResult, Require:::msgPackageViolation)

  out <- f(toPkgDTFull(c("a (>3.0)", "a (== 2.0)")), verbose = -2)
  expect_identical(out$packageFullName, "a (>3.0)")

  ## a `>=` floor is still pinned to its minimum
  out <- f(toPkgDTFull(c("a (==1.0)", "a (>= 2.0)")), verbose = -2)
  expect_identical(out$packageFullName, "a (== 2.0)")

  ## the helper itself: only the `>=` row of a rejected package is rewritten
  dt <- toPkgDTFull(c("a (>= 2.0)", "a (> 2.5)", "b (>= 1.0)"))
  Require:::.pinSurvivorToMinimumAfterExactReject(dt, toPkgDTFull("a (==1.0)"))
  expect_identical(dt$packageFullName, c("a (== 2.0)", "a (> 2.5)", "b (>= 1.0)"))
  expect_identical(dt$inequality, c("==", ">", ">="))
})

test_that("compareVersion3 flags each `>` row by whether the other rows already imply it", {
  f <- Require:::compareVersion3
  ## `> 1.0` is implied by `>= 2.0` but not by `>= 0.5`, so not by all
  expect_identical(f(3, c(TRUE, FALSE, FALSE), c("1.0", "2.0", "0.5"), c(">", ">=", ">=")),
                   c(FALSE, NA, NA))
  expect_identical(f(2, c(TRUE, FALSE), c("1.0", "2.0"), c(">", ">=")), c(TRUE, NA))
  ## no `>` row: nothing to flag
  expect_identical(f(2, c(FALSE, FALSE), c("1.0", "2.0"), c(">=", ">=")), c(NA, NA))
})

# ---------------------------------------------------------------------------
# .onLoad / .onAttach
# ---------------------------------------------------------------------------
## .onLoad assigns into the namespace with `<<-`; in an installed (sealed) namespace those
## bindings are locked, so unlock them for the test and relock afterwards.
unlockRequireDeps <- function(envir = parent.frame()) {
  ns <- asNamespace("Require")
  for (b in c(".RequireDependencies", ".RequireDependenciesNoBase")) {
    if (bindingIsLocked(b, ns)) {
      unlockBinding(b, ns)
      withr::defer(lockBinding(b, ns), envir = envir)
    }
  }
  old <- mget(c(".RequireDependencies", ".RequireDependenciesNoBase"), envir = ns)
  withr::defer({
    assign(".RequireDependencies", old[[1]], envir = ns)
    assign(".RequireDependenciesNoBase", old[[2]], envir = ns)
  }, envir = envir)
}

test_that(".onLoad sets the cache dir, turns pak's sysreqs off and fills in missing options", {
  unlockRequireDeps()
  userCache <- withr::local_tempdir()
  oldOptIn <- get0(".sysreqsUserOptIn", envir = Require:::pkgEnv())
  withr::defer(assign(".sysreqsUserOptIn", oldOptIn, envir = Require:::pkgEnv()))
  withr::local_envvar(R_REQUIRE_CACHE = NA, R_USER_CACHE_DIR = userCache,
                      PKG_SYSREQS = NA, PKG_SYSREQS_SUDO = NA)
  withr::local_options(pkg.sysreqs = NULL, pkg.sysreqs_sudo = NULL,
                       Require.verbose = 5, Require.offlineMode = NULL)

  expect_null(Require:::.onLoad(dirname(find.package("Require")), "Require"))

  ## cache dir follows R_USER_CACHE_DIR and is created
  expect_identical(normalizePath(Sys.getenv("R_REQUIRE_CACHE")),
                   normalizePath(tools::R_user_dir("Require", which = "cache")))
  expect_true(startsWith(normalizePath(Sys.getenv("R_REQUIRE_CACHE")), normalizePath(userCache)))
  expect_true(dir.exists(Sys.getenv("R_REQUIRE_CACHE")))
  expect_true(dir.exists(Require:::.requirePkgInfoDir()))

  ## pak may not probe for sudo or install system libraries
  expect_identical(Sys.getenv("PKG_SYSREQS"), "false")
  expect_identical(Sys.getenv("PKG_SYSREQS_SUDO"), "false")
  expect_false(getOption("pkg.sysreqs"))
  expect_false(getOption("pkg.sysreqs_sudo"))
  expect_false(get(".sysreqsUserOptIn", envir = Require:::pkgEnv()))

  ## an option the user set is kept; a missing one gets its default
  expect_identical(getOption("Require.verbose"), 5)
  expect_identical(getOption("Require.offlineMode"), RequireOptions()$Require.offlineMode)

  expect_true(all(c("Require", "pak") %in% extractPkgName(Require:::.RequireDependencies)))
  expect_false(any(Require:::.basePkgs %in% Require:::.RequireDependenciesNoBase))
})

test_that(".onLoad leaves sysreqs and an existing R_REQUIRE_CACHE alone when the user set them", {
  unlockRequireDeps()
  myCache <- withr::local_tempdir()
  oldOptIn <- get0(".sysreqsUserOptIn", envir = Require:::pkgEnv())
  withr::defer(assign(".sysreqsUserOptIn", oldOptIn, envir = Require:::pkgEnv()))
  withr::local_envvar(R_REQUIRE_CACHE = myCache, PKG_SYSREQS = "true", PKG_SYSREQS_SUDO = NA)
  withr::local_options(pkg.sysreqs = NULL, pkg.sysreqs_sudo = NULL)

  Require:::.onLoad(dirname(find.package("Require")), "Require")

  expect_identical(Sys.getenv("R_REQUIRE_CACHE"), myCache)
  expect_identical(Sys.getenv("PKG_SYSREQS"), "true")
  expect_identical(Sys.getenv("PKG_SYSREQS_SUDO"), "")
  expect_null(getOption("pkg.sysreqs"))
  expect_null(getOption("pkg.sysreqs_sudo"))
  expect_true(get(".sysreqsUserOptIn", envir = Require:::pkgEnv()))
})

test_that(".onAttach warns about the deprecated cache settings and greets interactive users", {
  withr::local_options(Require.cachePkgDir = NULL)
  withr::local_envvar(R_REQUIRE_PKG_CACHE = NA)

  ## nothing to say in a non-interactive session with no deprecated settings
  local_mocked_bindings(isInteractive = function() FALSE, .package = "Require")
  expect_no_message(Require:::.onAttach("", "Require"))

  withr::local_options(Require.cachePkgDir = "/some/dir")
  expect_message(Require:::.onAttach("", "Require"),
                 "options\\('Require.cachePkgDir'\\) is deprecated", class = "packageStartupMessage")

  withr::local_options(Require.cachePkgDir = "default")
  withr::local_envvar(R_REQUIRE_PKG_CACHE = "/other/dir")
  expect_message(Require:::.onAttach("", "Require"),
                 "R_REQUIRE_PKG_CACHE is deprecated.+/other/dir", class = "packageStartupMessage")

  withr::local_envvar(R_REQUIRE_PKG_CACHE = NA)
  local_mocked_bindings(isInteractive = function() TRUE,
                        cachePkgDir = function(...) "/the/pak/cache", .package = "Require")
  expect_message(Require:::.onAttach("", "Require"),
                 paste0("Require version: ", utils::packageVersion("Require"),
                        "\n  Using cache directory: /the/pak/cache"),
                 fixed = TRUE, class = "packageStartupMessage")
})

# ---------------------------------------------------------------------------
# cacheDir / fileRenameOrMove / linkOrCopy
# ---------------------------------------------------------------------------
test_that("cacheDir moves a cache found at the pre-R_user_dir location to the new one", {
  root <- normalizePath(withr::local_tempdir(), winslash = "/")
  oldDir <- file.path(root, "oldCache")
  newDir <- file.path(root, "newCache")
  dir.create(file.path(oldDir, "sub"), recursive = TRUE)
  writeLines("one", file.path(oldDir, "top.txt"))
  writeLines("two", file.path(oldDir, "sub", "inner.txt"))

  withr::local_envvar(R_REQUIRE_CACHE = NA)
  withr::local_options(Require.useMemoise = FALSE, Require.verbose = 1)
  local_mocked_bindings(defaultCacheDirOld = oldDir, cacheDefaultDir = function() newDir,
                        .package = "Require")

  expect_message(out <- cacheDir(create = TRUE), "moving them now")
  expect_identical(normalizePath(out, winslash = "/"), newDir)
  expect_false(dir.exists(oldDir))
  expect_identical(readLines(file.path(newDir, "top.txt")), "one")
  expect_identical(readLines(file.path(newDir, "sub", "inner.txt")), "two")

  ## second call: nothing left to move, same answer, no message
  expect_no_message(out2 <- cacheDir())
  expect_identical(out2, out)
})

test_that("fileRenameOrMove moves files into a directory it creates, and reports what it could not move", {
  root <- withr::local_tempdir()
  from <- file.path(root, c("a.txt", "b.txt"))
  writeLines("A", from[1])
  writeLines("B", from[2])
  to <- file.path(root, "new", "deeper", c("a2.txt", "b2.txt"))

  res <- Require:::fileRenameOrMove(from, to)
  expect_identical(res, c(TRUE, TRUE))
  expect_false(any(file.exists(from)))
  expect_identical(vapply(to, readLines, character(1), USE.NAMES = FALSE), c("A", "B"))

  ## a source that does not exist cannot be renamed or copied
  expect_false(Require:::fileRenameOrMove(file.path(root, "missing.txt"), file.path(root, "x.txt")))
  expect_false(file.exists(file.path(root, "x.txt")))
})

test_that("linkOrCopy hard-links a file, and falls back to a symlink or a copy", {
  root <- withr::local_tempdir()
  from <- file.path(root, "from.txt")
  writeLines("A", from)

  to <- file.path(root, "to.txt")
  expect_true(Require:::linkOrCopy(from, to))
  expect_identical(readLines(to), "A")

  ## a missing source can be neither linked nor copied
  expect_false(Require:::linkOrCopy(file.path(root, "missing.txt"), file.path(root, "to2.txt")))

  ## a directory cannot be hard-linked: with allowSymlink it becomes a symlink
  skip_on_os("windows")
  fromDir <- file.path(root, "dir")
  dir.create(fromDir)
  writeLines("B", file.path(fromDir, "inner.txt"))
  toLink <- file.path(root, "dirLink")
  expect_true(Require:::linkOrCopy(fromDir, toLink, allowSymlink = TRUE))
  expect_true(nzchar(Sys.readlink(toLink)))
  expect_identical(readLines(file.path(toLink, "inner.txt")), "B")

  ## without it, the directory is copied into an existing destination
  toDir <- file.path(root, "dest")
  dir.create(toDir)
  expect_true(Require:::linkOrCopy(fromDir, toDir))
  expect_identical(Sys.readlink(toDir), "")
  expect_identical(readLines(file.path(toDir, "dir", "inner.txt")), "B")
})

# ---------------------------------------------------------------------------
# small pure helpers
# ---------------------------------------------------------------------------
test_that("setdiffNamed reports changed, removed and (optionally) new named elements", {
  l1 <- list(a = 1, b = 2, c = 3)
  l2 <- list(a = 1, b = 5, d = 4)
  ## c is only in l1; b differs; a is the same; d (only in l2) is not reported by default
  expect_identical(setdiffNamed(l1, l2), list(c = 3, b = 2))
  ## with missingFill = NULL, d is reported with that value
  out <- setdiffNamed(l1, l2, missingFill = NULL)
  expect_named(out, c("d", "c", "b"))
  expect_null(out$d)
  ## named vectors
  expect_identical(setdiffNamed(c(a = 1, b = 2), c(a = 1, b = 3, z = 1), missingFill = NA),
                   c(z = NA, b = 2))
  expect_length(setdiffNamed(l1, l1), 0)
})

test_that("setdiffNamed accepts a non-NULL missingFill for lists", {
  out <- setdiffNamed(list(a = 1, b = 2), list(a = 1, d = 4), missingFill = "")
  expect_identical(out, list(d = "", b = 2))
  out <- setdiffNamed(list(a = 1, b = 2, c = 3), list(a = 1, b = 5, d = 4, e = 6), missingFill = "missing")
  expect_identical(out, list(d = "missing", e = "missing", c = 3, b = 2))
  ## named vectors still come back as a named vector
  expect_identical(setdiffNamed(c(a = "1", b = "2"), c(a = "1", z = "9"), missingFill = ""),
                   c(z = "", b = "2"))
})

test_that("paddedFloatToChar pads both sides of the decimal point", {
  f <- Require:::paddedFloatToChar
  expect_identical(f(1.25), "1.250")
  expect_identical(f(1.25, padL = 3, padR = 5), "001.25000")
  ## whole numbers get no decimal part
  expect_identical(f(10, padL = 4), "0010")
  expect_identical(f(c(1, 22.5), padL = 3, pad = " "), c("  1", " 22.500"))
  expect_error(f(1, pad = "x"), "pad must be either")
})

test_that("modifyList3 merges left to right and skips NULL arguments", {
  expect_identical(modifyList3(list(a = 1, b = 2), NULL, list(b = 3, c = 4)),
                   list(a = 1, b = 3, c = 4))
})

test_that("getInStack finds an object in a calling frame", {
  inner <- function() Require:::getInStack("objOnlyInOuter")
  outer <- function() {
    objOnlyInOuter <- 42
    inner()
  }
  expect_identical(outer(), 42)
})

test_that("stripGHP removes a token from a URL in a message", {
  expect_identical(Require:::stripGHP("ghp_abc", "cannot open https://ghp_abc:x@github.com/a/b"),
                   "cannot open https://github.com/a/b")
  expect_identical(Require:::stripGHP(mess = "unchanged"), "unchanged")
})

test_that("masterOrMainFromGitRefs picks the default branch out of GitHub refs", {
  refs <- list('"url": "https://api.github.com/repos/a/b/git/refs/heads/dev",',
               '"url": "https://api.github.com/repos/a/b/git/refs/heads/main",')
  expect_identical(Require:::masterOrMainFromGitRefs(refs), "main")
  refs[[2]] <- sub("main", "master", refs[[2]])
  expect_identical(Require:::masterOrMainFromGitRefs(refs), "master")
})

test_that("rbindlistRecursive flattens nested lists of data.tables, filling missing columns", {
  ll <- list(list(data.table::data.table(a = 1), data.table::data.table(a = 2, b = "x")),
             data.table::data.table(b = "y"))
  out <- Require:::rbindlistRecursive(ll)
  expect_identical(out$a, c(1, 2, NA))
  expect_identical(out$b, c(NA, "x", "y"))
  dt <- data.table::data.table(a = 1)
  expect_identical(Require:::rbindlistRecursive(dt), dt)
})

test_that("pkgDepDBFilename lives in Require's bookkeeping dir", {
  cache <- withr::local_tempdir()
  withr::local_envvar(R_REQUIRE_CACHE = cache)
  expect_identical(Require:::pkgDepDBFilename(),
                   file.path(Require:::.requirePkgInfoDir(), "pkgDepDB.rds"))
  expect_true(startsWith(Require:::pkgDepDBFilename(), normPath(cache)))
})

test_that("packageFullName builds 'pkg (ineq ver)' or 'acct/pkg@sha' from snapshot columns", {
  df <- data.frame(Package = c("a", "b", "c"), Version = c("1.0", "2.0", NA),
                   inequality = c(">=", NA, NA),
                   Repo = c(NA, "b", ""), Account = c(NA, "acct", NA), SHAonGH = c(NA, "abc", NA))
  expect_identical(Require:::packageFullName(df), c("a (>=1.0)", "acct/b@abc", "c"))
})

test_that("isBinary recognises Linux binary file names, and a binary repo", {
  skip_on_os(c("windows", "mac"))
  fns <- c("a_1.0.tar.gz", "a_1.0_R_x86_64-pc-linux-gnu.tar.gz", "a_1.0.zip")
  expect_identical(Require:::isBinary(fns, needRepoCheck = FALSE), c(FALSE, TRUE, FALSE))

  ## with the repo check, a source file name still counts when the CRAN repo serves binaries
  local_mocked_bindings(isBinaryCRANRepo = function(...) TRUE, .package = "Require")
  expect_identical(Require:::isBinary(fns), c(TRUE, TRUE, TRUE))
  local_mocked_bindings(isBinaryCRANRepo = function(...) FALSE, .package = "Require")
  expect_identical(Require:::isBinary(fns), c(FALSE, TRUE, FALSE))
})

test_that("colour helpers wrap text in the matching ANSI code, and the tiny helpers answer", {
  for (col in list(list(Require:::red, 31), list(Require:::yellow, 33), list(Require:::blue, 34))) {
    out <- col[[1]]("txt")
    expect_identical(gsub("\033\\[[0-9;]*m", "", out), "txt")
    if (!identical(out, "txt")) expect_match(out, paste0("\033[", col[[2]], "m"), fixed = TRUE)
  }
  expect_identical(Require:::isAre(1:2), "are")
  expect_identical(Require:::isAre(v = 1), "is")
  expect_identical(Require:::deps(TRUE), "depsTRUE")
  expect_identical(Require:::cached(FALSE), "cachedFALSE")
  expect_identical(Require:::isRstudio(), "tools:rstudio" %in% search())
  withr::local_envvar(R_REQUIRE_RUN_ALL_EXAMPLES = "true")
  expect_true(Require:::.runLongExamples())
  withr::local_envvar(R_REQUIRE_RUN_ALL_EXAMPLES = NA)
  expect_false(Require:::.runLongExamples())
})

test_that("sourcePkgs is deprecated and returns the sorted union of its lists", {
  withr::local_options(Require.spatialPkgs = c("sf", "terra"), Require.otherPkgs = "Rcpp")
  expect_warning(out <- sourcePkgs(additional = c("zzz", "sf")), "deprecated")
  expect_identical(out, c("Rcpp", "sf", "terra", "zzz"))
  expect_warning(out <- sourcePkgs(spatialPkgs = "a", otherPkgs = "b"), "deprecated")
  expect_identical(out, c("a", "b"))
})

# ---------------------------------------------------------------------------
# toPkgDepDT
# ---------------------------------------------------------------------------
test_that("toPkgDepDT parses refs, puts GitHub first, and drops exact duplicates", {
  out <- Require:::toPkgDepDT(
    c("a (>= 1.0)", "PredictiveEcology/b@dev (>= 2.0)", "a (>= 1.0)", "stats"), verbose = -2)
  expect_identical(out$Package, c("b", "a", "stats"))
  expect_identical(out$isGitPkg, c(TRUE, FALSE, FALSE))
  expect_identical(out$versionSpec, c("2.0", "1.0", NA))
  expect_identical(out$inequality, c(">=", ">=", NA))
  expect_identical(out$github, c("b", NA, NA))
  expect_identical(out[Package == "b"]$Account, "PredictiveEcology")
  expect_identical(out[Package == "b"]$Branch, "dev")
  ## the GitHub ref already carries its version, so it is not rewritten
  expect_identical(out[Package == "b"]$packageFullName, "PredictiveEcology/b@dev (>= 2.0)")

  expect_identical(NROW(Require:::toPkgDepDT(character(), verbose = -2)), 0L)
})

test_that("toPkgDepDT reports packages that the DESCRIPTION file does not list", {
  expect_message(
    out <- Require:::toPkgDepDT(c("a (>= 1.0)", "zzz", "stats"), neededFromDESCRIPTION = "a",
                                pkg = "foo", verbose = 1),
    "DESCRIPTION file for foo is incomplete; there are missing imports: zzz --")
  expect_identical(out$Package, c("a", "zzz", "stats"))
  ## nothing missing, nothing said
  expect_no_message(Require:::toPkgDepDT(c("a", "stats"), verbose = 1))
})

# ---------------------------------------------------------------------------
# packageHasError / RequireDependencies / updatePackagesWithNames / substitutePackages
# ---------------------------------------------------------------------------
test_that("packageHasError names the packages whose Meta/package.rds cannot be read", {
  lib <- withr::local_tempdir()
  for (p in c("good", "corrupt", "nometa")) {
    dir.create(file.path(lib, p, "Meta"), recursive = TRUE)
    writeLines(c(paste("Package:", p), "Version: 1.0"), file.path(lib, p, "DESCRIPTION"))
  }
  saveRDS(list(DESCRIPTION = c(Package = "good", Version = "1.0")), file.path(lib, "good", "Meta", "package.rds"))
  writeLines("not an rds file", file.path(lib, "corrupt", "Meta", "package.rds"))

  out <- Require:::packageHasError(lib)
  expect_named(out, lib)
  expect_setequal(out[[1]], c("corrupt", "nometa"))
  expect_identical(unname(Require:::packageHasError(lib, packages = c("good", "nometa"))),
                   list("nometa"))
  expect_length(Require:::packageHasError(lib, packages = "good")[[1]], 0)
})

test_that("RequireDependencies reads the installed DESCRIPTION, else the loaded package's Imports", {
  lib <- withr::local_tempdir()
  dir.create(file.path(lib, "Require"))
  writeLines(c("Package: Require", "Version: 9.9.9", "Imports: aaa (>= 1.0), bbb"),
             file.path(lib, "Require", "DESCRIPTION"))
  expect_identical(Require:::RequireDependencies(lib), c("Require", "aaa (>= 1.0)", "bbb"))

  ## not in that library: fall back to the Imports of the Require that is loaded
  fromLoaded <- Require:::RequireDependencies(withr::local_tempdir())
  expect_identical(fromLoaded[1], "Require")
  imports <- trimws(strsplit(utils::packageDescription("Require", fields = "Imports"), ",")[[1]])
  expect_setequal(gsub("[[:space:]]+", " ", fromLoaded[-1]), gsub("[[:space:]]+", " ", imports))

  ## a Require folder with no DESCRIPTION yet (as during R CMD check) falls back the same way
  lib2 <- withr::local_tempdir()
  dir.create(file.path(lib2, "Require"))
  expect_identical(suppressWarnings(Require:::RequireDependencies(lib2)), fromLoaded)
})

test_that("updatePackagesWithNames renames packages the user named, and flags named HEAD refs", {
  pk <- c("a", newName = "acct/b@main", "c")
  out <- Require:::updatePackagesWithNames(toPkgDTFull(pk), pk)
  expect_identical(out$Package, c("a", "newName", "c"))
  expect_identical(out$packageFullName, c("a", "acct/b@main", "c"))

  ## a name of the form "<ref> (HEAD)" marks that package as wanting HEAD, and is not a rename
  pk <- c("a", "acct/b@main (HEAD)" = "acct/b@main", nn = "d")
  out <- Require:::updatePackagesWithNames(toPkgDTFull(pk), pk)
  expect_identical(out$Package, c("a", "b", "nn"))
  expect_identical(out$hasHEAD, c(FALSE, TRUE, FALSE))

  ## no names: untouched
  dt <- toPkgDTFull(c("a", "b"))
  expect_identical(Require:::updatePackagesWithNames(data.table::copy(dt), c("a", "b")), dt)
})

test_that("substitutePackages resolves unquoted names, calls, and elements that only parse", {
  f <- Require:::substitutePackages
  e <- new.env()
  e$v <- "1.0"
  ## bare names inside c(): `a` and `b` are not objects, so they are taken literally
  expect_identical(f(quote(c(a, b)), envir = e), c("a", "b"))
  ## a mix: a named bare name, a GitHub ref, and a call that does evaluate
  expect_identical(
    f(quote(c(x = a, PredictiveEcology/LandR@development, paste0("d (>=", v, ")"))), envir = e),
    c(x = "a", "PredictiveEcology/LandR@development", "d (>=1.0)"))
  expect_identical(f(quote(list("a", b)), envir = e), c("a", "b"))
  ## a name bound to a character vector is replaced by its value
  e$pkgs <- c("p1", "p2 (>= 1.0)")
  expect_identical(f(quote(pkgs), envir = e), c("p1", "p2 (>= 1.0)"))
  ## a name bound to nothing is the package name
  expect_identical(f(quote(notAnObject), envir = e), "notAnObject")
})

# ---------------------------------------------------------------------------
# VersionOnRepos helpers
# ---------------------------------------------------------------------------
test_that("getVersionOnRepos adds the repository version to each package", {
  ## regression: #241 removed the `apCachedCols` constant that getVersionOnRepos() still uses
  ap <- data.table::data.table(Package = c("a", "b", "ghPkg"),
                               Repository = "https://cloud.r-project.org/src/contrib",
                               Version = c("1.2.3", "0.1.0", "0.0.1"), Archs = NA, Depends = NA,
                               Imports = NA, Suggests = NA, LinkingTo = NA, extraCol = "dropped")
  desc <- file.path(withr::local_tempdir(), "DESCRIPTION")
  writeLines(c("Package: ghPkg", "Version: 9.0.0"), desc)
  local_mocked_bindings(available.packagesCached = function(...) data.table::copy(ap),
                        dlGitHubFile = function(pkg, ...) pkg[, DESCFile := desc],
                        .package = "Require")
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  withr::local_options(Require.useMemoise = FALSE)

  out <- Require:::getVersionOnRepos(toPkgDTFull(c("a", "b (>= 0.0.1)", "notOnCRAN", "acct/ghPkg@dev")),
                                     repos = "https://cloud.r-project.org", purge = FALSE)
  data.table::setkeyv(out, "Package")
  expect_identical(out[c("a", "b", "notOnCRAN")]$VersionOnRepos, c("1.2.3", "0.1.0", NA))
  ## a GitHub package takes its version from its DESCRIPTION, not from the CRAN package of that name
  expect_identical(out["ghPkg"]$VersionOnRepos, "9.0.0")
  expect_null(out[["extraCol"]])
  expect_identical(out["b"]$versionSpec, "0.0.1")
})

test_that("Require(upgrade = TRUE) marks a package for install when the repository has a newer version", {
  ## the upgrade branch of Require(), with pak, the installed versions and the repository mocked
  lib <- withr::local_tempdir()
  toInstall <- NULL
  local_mocked_bindings(
    pakDepsToPkgDT = function(packages, ...) toPkgDTFull(packages),
    installedVers = function(pkgDT, ...) {
      pkgDT[, `:=`(Version = c("1.0.0", "2.0.0"), installed = TRUE, LibPath = lib,
                   installedVersionOK = TRUE)]
    },
    available.packagesCached = function(...) {
      data.table::data.table(Package = c("aaa", "bbb"), Repository = "https://cloud.r-project.org/src/contrib",
                             Version = c("1.5.0", "2.0.0"), Archs = NA, Depends = NA, Imports = NA,
                             Suggests = NA, LinkingTo = NA)
    },
    pakInstallFiltered = function(pkgDT, ...) {
      toInstall <<- data.table::copy(pkgDT)
      stop("stop before installing")
    },
    .package = "Require")
  withr::local_options(Require.verbose = -2, Require.offlineMode = FALSE, Require.cloneFrom = FALSE)

  expect_error(Require(c("aaa", "bbb"), upgrade = TRUE, require = FALSE, libPaths = lib, standAlone = TRUE),
               "stop before installing")
  ## aaa is installed at 1.0.0 and the repository has 1.5.0; bbb is current
  expect_identical(toInstall$Package, c("aaa", "bbb"))
  expect_identical(toInstall$VersionOnRepos, c("1.5.0", "2.0.0"))
  expect_identical(toInstall$needInstall, c(Require:::.txtInstall, Require:::.txtDontInstall))
  expect_identical(toInstall$versionSpec, c("1.5.0", NA))

  ## without upgrade, nothing is out of date, so the installer is not reached
  expect_no_error(Require(c("aaa", "bbb"), require = FALSE, libPaths = lib, standAlone = TRUE))
})

test_that("getGitHubVersionOnRepos reads Version and the real Package name from DESCRIPTION", {
  d <- withr::local_tempdir()
  desc <- file.path(d, "DESCRIPTION")
  writeLines(c("Package: realName", "Version: 1.2.3"), desc)
  dt <- toPkgDTFull(c("acct/repoName@main", "acct/gone@main", "acct/noFile@main"))
  dt[, VersionOnRepos := NA_character_]
  local_mocked_bindings(
    dlGitHubFile = function(pkg, ...) pkg[, DESCFile := c(desc, file.path(d, "nope"), NA)],
    .package = "Require")

  out <- Require:::getGitHubVersionOnRepos(dt)
  expect_identical(out$VersionOnRepos, c("1.2.3", NA, NA))
  ## the repo is called repoName but the package inside it is realName
  expect_identical(out$Package, c("realName", "gone", "noFile"))
  ## a DESCRIPTION path that was not downloaded is blanked
  expect_identical(out$DESCFile, c(desc, "", NA))

  ## nothing to look up: dlGitHubFile is not called
  local_mocked_bindings(dlGitHubFile = function(...) stop("should not be called"), .package = "Require")
  dt2 <- toPkgDTFull("acct/repoName@main")[, VersionOnRepos := "9.9.9"]
  expect_identical(Require:::getGitHubVersionOnRepos(dt2)$VersionOnRepos, "9.9.9")
})

test_that("getVersionOnReposLocal takes the version of a GitHub package from a locally cached file", {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  withr::local_options(Require.useMemoise = FALSE)
  infoDir <- Require:::.requirePkgInfoDir(create = TRUE)
  file.create(file.path(infoDir, "pkgB-dev_2.5.0.tar.gz"))

  dt <- toPkgDTFull(c("acct/pkgB@dev", "a"))
  dt[, VersionOnRepos := c(NA, "1.0.0")]
  out <- Require:::getVersionOnReposLocal(dt)

  ## same row order as the input; the CRAN row keeps the version it had
  expect_identical(out$Package, c("pkgB", "a"))
  expect_identical(out$VersionOnRepos, c("2.5.0", "1.0.0"))
  expect_identical(out$haveLocal, c(Require:::.txtLocal, NA))
  expect_null(out[["tmpOrder"]])
})

test_that("getVersionOnReposLocal copes with a GitHub package that has no local file", {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  withr::local_options(Require.useMemoise = FALSE)
  file.create(file.path(Require:::.requirePkgInfoDir(create = TRUE), "pkgB-dev_2.5.0.tar.gz"))
  dt <- toPkgDTFull(c("acct/pkgC@dev", "acct/pkgB@dev", "a"))
  dt[, VersionOnRepos := c(NA, NA, "1.0.0")]
  out <- Require:::getVersionOnReposLocal(dt)
  expect_identical(out$Package, c("pkgC", "pkgB", "a"))
  expect_identical(out$VersionOnRepos, c(NA, "2.5.0", "1.0.0"))
  expect_identical(out$haveLocal, c(NA, Require:::.txtLocal, NA))
})

test_that("offerGitHubSuggestions lists the account's repositories with a similar name", {
  json <- c('    "git_url": "git://github.com/acct/fpCompare.git",',
            '    "git_url": "git://github.com/acct/fpCompar.git",',
            '    "git_url": "git://github.com/acct/somethingElse.git",')
  local_mocked_bindings(
    .downloadFileMasterMainAuth = function(url, destfile, ...) {
      expect_identical(unname(url), "https://api.github.com/users/acct/repos?per_page=500")
      writeLines(json, destfile)
      0L
    }, .package = "Require")
  ## the repo that was asked for is not offered back; the close match is
  expect_identical(Require:::offerGitHubSuggestions("acct", "fpCompar"), "acct/fpCompare")
})

# ---------------------------------------------------------------------------
# setLinuxBinaryRepo
# ---------------------------------------------------------------------------
test_that("setLinuxBinaryRepo puts the Posit binary repo ahead of CRAN, keeping other repos", {
  skip_if(grepl("R Under development", R.version.string))
  bin <- "https://packagemanager.posit.co/cran/__linux__/noble/latest"
  cran <- "https://cloud.r-project.org"
  local_mocked_bindings(
    isUbuntuOrDebian = function() TRUE,
    positBinaryRepos = function(...) bin,
    whIsOfficialCRANrepo = function(currentRepos, ...) lapply(currentRepos, function(r) r[r == cran]),
    .package = "Require")

  ## CRAN second: the binary repo goes right before it, the first repo stays first
  withr::local_options(repos = c(PE = "https://predictiveecology.r-universe.dev", CRAN = cran))
  setLinuxBinaryRepo()
  expect_identical(getOption("repos"),
                   c(PE = "https://predictiveecology.r-universe.dev", CRAN = bin, CRAN = cran))

  ## calling it again does not add the repo twice
  setLinuxBinaryRepo()
  expect_identical(sum(getOption("repos") == bin), 1L)

  ## CRAN first: the binary repo goes first
  options(repos = c(CRAN = cran))
  setLinuxBinaryRepo()
  expect_identical(getOption("repos"), c(CRAN = bin, CRAN = cran))

  ## no repos at all: binary repo, then the backup CRAN
  options(repos = NULL)
  setLinuxBinaryRepo(backupCRAN = cran)
  expect_identical(getOption("repos"), c(CRAN = bin, CRAN = cran))

  ## not Ubuntu/Debian: repos untouched
  local_mocked_bindings(isUbuntuOrDebian = function() FALSE, .package = "Require")
  options(repos = c(CRAN = cran))
  expect_null(setLinuxBinaryRepo())
  expect_identical(getOption("repos"), c(CRAN = cran))
})

# ---------------------------------------------------------------------------
# pkgDep2 / pkgDepIfDepRemoved / detachAll -- with the dependency lookup mocked
# ---------------------------------------------------------------------------
test_that("pkgDep2 asks for first-order deps, then the recursive deps of each", {
  calls <- list()
  local_mocked_bindings(pkgDep = function(packages, recursive, simplify = TRUE, includeSelf = TRUE, ...) {
    calls[[length(calls) + 1]] <<- list(packages = packages, recursive = recursive, includeSelf = includeSelf)
    if (isFALSE(recursive)) list(top = c("d1", "d2")) else list(c(packages, paste0(packages, "Dep")))
  }, .package = "Require")

  out <- pkgDep2("top")
  ## the package itself is not one level in; it was, so its whole tree was one of the entries
  expect_identical(calls[[1]], list(packages = "top", recursive = FALSE, includeSelf = FALSE))
  expect_identical(calls[[2]], list(packages = c("d1", "d2"), recursive = TRUE, includeSelf = TRUE))
  expect_identical(out, list(top = list(c("d1", "d2", "d1Dep", "d2Dep"))))
})

test_that("pkgDepIfDepRemoved works out what goes when a direct dependency is dropped", {
  ## pkg depends on a, b, c; `shared` is needed by a and b, `onlyA` only by a
  local_mocked_bindings(pkgDep2 = function(...) {
    ## a list per package asked for, as pkgDep2 gives; this mock was the inner list alone,
    ## which is how pkgDepIfDepRemoved() reading the outer list as the direct dependencies went unseen
    list(pkg = list("a (>= 1.0)" = c("a (>= 1.0)", "shared", "onlyA"), b = c("b", "shared"), c = "c"))
  }, .package = "Require")

  out <- pkgDepIfDepRemoved("pkg", depsRemoved = "a")
  expect_identical(out$Direct, list(Remaining = c("b", "c"), Removed = "a",
                                    NRemaining = 2L, NRemoved = 1L))
  expect_identical(out$Recursive$Removed, c("a", "onlyA"))
  expect_identical(out$Recursive$Remaining, c("b", "c", "shared"))
  expect_identical(out$Recursive$NRemoved, 2L)
  expect_named(out$IfRemoved, c("a", "b", "c"))

  expect_identical(pkgDepIfDepRemoved(), character())
})

test_that("pkgDepIfDepRemoved's IfRemoved lists what each direct dependency alone brings in", {
  local_mocked_bindings(pkgDep2 = function(...) {
    ## a list per package asked for, as pkgDep2 gives; this mock was the inner list alone,
    ## which is how pkgDepIfDepRemoved() reading the outer list as the direct dependencies went unseen
    list(pkg = list("a (>= 1.0)" = c("a (>= 1.0)", "shared", "onlyA"), b = c("b", "shared"), c = "c"))
  }, .package = "Require")
  out <- pkgDepIfDepRemoved("pkg", depsRemoved = "a")
  ## dropping a takes onlyA with it; `shared` stays because b still needs it
  expect_identical(out$IfRemoved$a, c("a", "onlyA"))
  expect_identical(out$IfRemoved$b, "b")
  expect_identical(out$IfRemoved$c, "c")
})

test_that("detachAll unloads what it can and codes the result 1 / 2 / 3", {
  skip_if(isNamespaceLoaded("stats4"))
  loadNamespace("stats4")
  withr::defer(try(unloadNamespace("stats4"), silent = TRUE))
  local_mocked_bindings(
    pkgDep = function(...) list(),
    pkgDepTopoSortMemoise = function(pkgs, reverse = FALSE, ...) {
      if (isTRUE(reverse)) character() else stats::setNames(vector("list", length(pkgs)), pkgs)
    }, .package = "Require")

  out <- Require:::detachAll(c("stats4", "notInstalledPkgXYZ", "data.table", "rlang"),
                             dontTry = "utils", verbose = -2)
  ## 2 = unloaded; 3 = was not loaded; 1 = deliberately left alone (a Require dependency,
  ## and rlang, whose DLL does not unload cleanly)
  expect_identical(out[["stats4"]], 2)
  expect_identical(out[["notInstalledPkgXYZ"]], 3)
  expect_identical(out[["data.table"]], 1)
  expect_identical(out[["rlang"]], 1)
  expect_false(isNamespaceLoaded("stats4"))
  expect_true(isNamespaceLoaded("data.table"))
})

# ---------------------------------------------------------------------------
# cache clearing
# ---------------------------------------------------------------------------
test_that("cacheClearPackages clears pak's cache and Require's SHA file, and reports pak failures", {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  withr::local_options(Require.useMemoise = FALSE)
  shaFile <- Require:::getSHAFromGitHubDBFilename()
  dir.create(dirname(shaFile), recursive = TRUE)

  deleted <- NULL
  cleaned <- 0
  local_mocked_bindings(cache_delete = function(package, ...) deleted <<- package,
                        cache_clean = function(...) cleaned <<- cleaned + 1, .package = "pak")

  saveRDS(1, shaFile)
  ## ask = TRUE in a non-interactive session: readline() returns "", which is not "n"
  expect_message(cacheClearPackages(c("aaa", "bbb"), ask = TRUE, verbose = -2),
                 "remove\naaa, bbb\nfrom pak's cache")
  expect_identical(deleted, c("aaa", "bbb"))
  expect_false(file.exists(shaFile))

  expect_message(cacheClearPackages(ask = TRUE, verbose = -2), "remove ALL packages")
  expect_identical(cleaned, 1)

  suppressMessages(expect_message(cacheClearPackages(ask = FALSE, Rversion = "1.0", verbose = 1),
                                  "`Rversion` arg ignored"))

  local_mocked_bindings(cache_delete = function(...) stop("disk gone"),
                        cache_clean = function(...) stop("disk gone"), .package = "pak")
  expect_warning(cacheClearPackages("aaa", ask = FALSE, verbose = -2),
                 "pak::cache_delete() failed: disk gone", fixed = TRUE)
  expect_warning(cacheClearPackages(ask = FALSE, verbose = -2),
                 "pak::cache_clean() failed: disk gone", fixed = TRUE)
})

test_that("dealWithCache(force = TRUE) removes Require's on-disk caches", {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir(),
                      R_AVAILABLE_PACKAGES_CACHE_CONTROL_MAX_AGE = NA)
  withr::local_options(Require.useMemoise = FALSE, Require.offlineMode = FALSE)
  repos <- "https://cloud.r-project.org"
  files <- c(Require:::getSHAFromGitHubDBFilename(), Require:::pkgDepDBFilename(),
             Require:::availablePackagesCachedPath(repos, type = c("binary", "source")),
             file.path(Require:::RequireGitHubCacheDir(create = TRUE), "someDESCRIPTION"))
  for (f in files) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    file.create(f)
  }
  expect_true(all(file.exists(files)))

  ## not forced, not purged, cache young: nothing is removed
  Require:::pkgEnvStartTimeCreate()
  Require:::dealWithCache(purge = FALSE, repos = repos)
  expect_true(all(file.exists(files)))

  out <- Require:::dealWithCache(purge = FALSE, repos = repos, force = TRUE)
  expect_false(any(file.exists(files)))
  expect_identical(Sys.getenv("R_AVAILABLE_PACKAGES_CACHE_CONTROL_MAX_AGE"), "0")
})

# ---------------------------------------------------------------------------
# pak error parsing
# ---------------------------------------------------------------------------
test_that("pakErrorHandling returns the refs unchanged for an error it does not know", {
  expect_identical(
    Require:::pakErrorHandling("some unrelated failure", pkg = "aaa", packages = c("aaa", "bbb")),
    c("aaa", "bbb"))
})

test_that("pakErrorHandling: a package pak cannot find is swapped for its archive ref, or dropped", {
  err <- "Error : ! Can't find package called aaa."
  asked <- NULL
  local_mocked_bindings(pakGetArchive = function(pkg2, packages, whRm, ...) {
    asked <<- pkg2
    packages[whRm] <- "url::https://cran/src/contrib/Archive/aaa/aaa_1.0.tar.gz"
    packages
  }, .package = "Require")
  out <- Require:::pakErrorHandling(err, pkg = "aaa", packages = "aaa", verbose = -2)
  expect_identical(asked, "aaa")
  expect_identical(out, "url::https://cran/src/contrib/Archive/aaa/aaa_1.0.tar.gz")

  ## not in the archive either: dropped, and the pak error is passed on as a warning
  local_mocked_bindings(pakGetArchive = function(pkg2, packages, whRm, ...) packages,
                        .package = "Require")
  expect_warning(out <- Require:::pakErrorHandling(err, pkg = "aaa", packages = "aaa", verbose = -2),
                 "Can't find package called aaa")
  expect_identical(out, character())
})

test_that("pakErrorHandling: a dependency that cannot be installed is looked up in the archive", {
  err <- "Error : ! Can't install dependency aaa (>= 2.0.0)"
  pkgs <- c("aaa@>=2.0.0", "bbb")
  local_mocked_bindings(pakGetArchive = function(pkg2, packages, whRm, ...) packages[-whRm],
                        .package = "Require")
  expect_identical(Require:::pakErrorHandling(err, pkg = pkgs, packages = pkgs, verbose = -2), "bbb")

  ## the archive lookup changed nothing: keep everything
  local_mocked_bindings(pakGetArchive = function(pkg2, packages, whRm, ...) packages,
                        .package = "Require")
  expect_identical(Require:::pakErrorHandling(err, pkg = pkgs, packages = pkgs, verbose = -2), pkgs)

  ## pak names a transitive dependency that is not one of our refs: nothing to remove
  expect_identical(
    Require:::pakErrorHandling("Error : ! Can't install dependency zzz (>= 2.0.0)",
                               pkg = pkgs, packages = pkgs, verbose = -2), pkgs)
})

test_that("pakErrorHandling: a GitHub dependency is dropped only when its version cannot satisfy", {
  err <- "Error : ! Can't install dependency acct/aaa (>= 2.0.0)"
  pkgs <- c("acct/aaa (>=2.0.0)", "bbb")
  local_mocked_bindings(pakGetArchive = function(...) stop("not for GitHub refs"),
                        pakCheckGHversionOK = function(pkg, ...) FALSE, .package = "Require")
  expect_identical(Require:::pakErrorHandling(err, pkg = pkgs, packages = pkgs, verbose = -2), "bbb")
  local_mocked_bindings(pakCheckGHversionOK = function(pkg, ...) TRUE, .package = "Require")
  expect_identical(Require:::pakErrorHandling(err, pkg = pkgs, packages = pkgs, verbose = -2), pkgs)
})

test_that("pakErrorHandling: unsolvable dependencies and pak's NA-version error go to the archive", {
  local_mocked_bindings(
    whIsOfficialCRANrepo = function(...) list(CRAN = "https://cloud.r-project.org"),
    pakGetArchive = function(pkg2, packages, whRm, ...) c(packages, paste0("archiveOf:", pkg2)),
    .package = "Require")
  expect_identical(
    Require:::pakErrorHandling("Error : ! Could not solve package dependencies", pkg = "aaa",
                               packages = "aaa", verbose = -2),
    c("aaa", "archiveOf:aaa"))
  expect_identical(
    Require:::pakErrorHandling("Error in if (x) y : missing value where TRUE/FALSE needed", pkg = "aaa",
                               packages = "aaa", verbose = -2),
    c("aaa", "archiveOf:aaa"))
})

test_that("pakErrorHandling: a failed source build clears that package from pak's cache once, then gives up", {
  pe <- Require:::pakEnv()
  old <- get0("failedPkgs", envir = pe)
  withr::defer(assign("failedPkgs", old, envir = pe))
  assign("failedPkgs", NULL, envir = pe)
  deleted <- character()
  local_mocked_bindings(cache_delete = function(package, ...) deleted <<- c(deleted, package),
                        .package = "pak")
  err <- "Error : ! Failed to build source package aaa."

  ## first failure: cache entry deleted, ref kept for the retry
  out <- Require:::pakErrorHandling(err, pkg = "aaa", packages = c("aaa", "bbb"), verbose = -2)
  expect_identical(out, c("aaa", "bbb"))
  expect_identical(deleted, "aaa")
  expect_identical(get("failedPkgs", envir = pe), "aaa")

  ## second failure of the same package: dropped, cache not touched again
  out <- Require:::pakErrorHandling(err, pkg = "aaa", packages = c("aaa", "bbb"), verbose = -2)
  expect_identical(out, "bbb")
  expect_identical(deleted, "aaa")

  ## several refs in the call: the failing package is taken from the error text
  out <- Require:::pakErrorHandling("Error : ! Failed to build source package bbb.",
                                    pkg = c("aaa", "bbb"), packages = c("aaa", "bbb"), verbose = -2)
  expect_identical(out, c("aaa", "bbb"))
  expect_identical(deleted, c("aaa", "bbb"))
  expect_identical(get("failedPkgs", envir = pe), c("aaa", "bbb"))
})

test_that("pakErrorHandling: a corrupt cached archive is deleted from pak's cache", {
  pe <- Require:::pakEnv()
  old <- get0("failedPkgs", envir = pe)
  withr::defer(assign("failedPkgs", old, envir = pe))
  assign("failedPkgs", NULL, envir = pe)
  deleted <- character()
  local_mocked_bindings(cache_delete = function(package, ...) deleted <<- c(deleted, package),
                        .package = "pak")
  err <- "Error: ! error in pak subprocess\n/tmp/cache/pkg/aaa_1.0.0.tar.gz\nunknown archive type"
  out <- Require:::pakErrorHandling(err, pkg = "aaa", packages = c("aaa", "bbb"), verbose = -2)
  expect_identical(deleted[1], "aaa")
  expect_true("bbb" %in% out)
})

test_that("pakErrorHandling: 'no package called pak' stops with the libPaths explanation", {
  err <- "Error in loadNamespace(x) : there is no package called 'pak'"
  expect_error(Require:::pakErrorHandling(err, pkg = "aaa", packages = "aaa", verbose = -2),
               "pak could not load itself in its own subprocess")
})

test_that("pakCheckGHversionOK compares the downloaded version with the requested one", {
  local_mocked_bindings(
    pakCall = function(...) data.frame(fulltarget = "/tmp/dl/aaa_1.5.0.tar.gz"),
    .package = "Require")
  expect_true(Require:::pakCheckGHversionOK("acct/aaa (>=1.0.0)", verbose = -2))
  expect_false(Require:::pakCheckGHversionOK("acct/aaa (>=2.0.0)", verbose = -2))

  ## the download failed: not OK
  local_mocked_bindings(pakCall = function(...) stop("no network"), .package = "Require")
  utils::capture.output(type = "message",
                        ok <- Require:::pakCheckGHversionOK("acct/aaa (>=1.0.0)", verbose = -2))
  expect_false(ok)
})

test_that("pakCachedTarball only offers a cached file whose version meets the constraint", {
  d <- withr::local_tempdir()
  cl <- data.frame(package = c("aaa", "aaa", "bbb"), version = c("1.0.0", "2.0.0", "1.0.0"),
                   platform = "source",
                   fullpath = file.path(d, c("aaa_1.0.0.tar.gz", "aaa_2.0.0.tar.gz", "bbb_1.0.0.tar.gz-t")),
                   stringsAsFactors = FALSE)
  file.create(cl$fullpath)
  local_mocked_bindings(cache_list = function(...) cl, .package = "pak")

  out <- Require:::pakCachedTarball("aaa", versionSpec = "1.5.0", inequality = ">=")
  expect_identical(out, list(path = cl$fullpath[2], is_binary = FALSE, version = "2.0.0"))
  ## nothing cached is new enough
  expect_null(Require:::pakCachedTarball("aaa", versionSpec = "3.0.0", inequality = ">="))
  ## only a partial download is cached
  expect_null(Require:::pakCachedTarball("bbb"))
  ## pak has an empty cache
  local_mocked_bindings(cache_list = function(...) cl[0, ], .package = "pak")
  expect_null(Require:::pakCachedTarball("aaa"))
})

test_that("extractInstallFailures reports a version conflict from pak's solver output", {
  out <- Require:::extractInstallFailures(
    c("Error: Cannot install packages:", "* Conflicts: aaa depends on ccc == 1.0 but bbb depends on ccc == 2.0"))
  out <- data.table::as.data.table(out)
  expect_identical(out$package, "aaa")
  expect_identical(out$reason_type, "version-conflict")
  expect_match(out$reason_detail, "bbb depends on ccc == 2.0", fixed = TRUE)
})
