## More unit tests for code that the CI coverage run (NOT_CRAN=true, CI=true) never reached.
## Everything here runs offline, installs nothing, and mocks whatever would reach the network.

## A library that installed.packages() reads as holding `pkgs`, given as c(name = "version");
## `imports` is c(name = "what it imports").
fakeLib <- function(pkgs, imports = character(), envir = parent.frame()) {
  lib <- withr::local_tempdir(.local_envir = envir)
  for (p in names(pkgs)) {
    dir.create(file.path(lib, p, "Meta"), recursive = TRUE)
    desc <- c(Package = p, Version = pkgs[[p]], Built = paste0("R ", getRversion(), "; ; 2026-01-01 00:00:00 UTC; unix"))
    if (p %in% names(imports)) desc <- c(desc, Imports = imports[[p]])
    write.dcf(as.list(desc), file.path(lib, p, "DESCRIPTION"))
    ## R < 4.4's installed.packages() also needs Built$R here, else "metadata ... is corrupt"
    saveRDS(list(DESCRIPTION = desc, Built = list(R = getRversion())), file.path(lib, p, "Meta", "package.rds"))
  }
  lib
}

# ---------------------------------------------------------------------------
# confirmEqualsDontViolateInequalitiesThenTrim -- `==` with a `<` and a `>`
# ---------------------------------------------------------------------------
test_that("an `==` pin together with a lower and an upper bound is resolved", {
  withr::local_options(Require.verbose = -2)
  f <- function(x) Require:::confirmEqualsDontViolateInequalitiesThenTrim(toPkgDTFull(x))

  ## the pin meets both bounds, so it is what is kept; this stopped with "invalid argument type"
  out <- f(c("a (==2.0)", "a (>=1.0)", "a (<=3.0)", "b"))
  expect_identical(out$packageFullName, c("a (==2.0)", "b"))
  expect_null(out[["installResult"]])
  expect_identical(f(c("a (>1.0)", "a (==2.0)", "a (<3.0)"))$packageFullName, "a (==2.0)")

  ## the pin is below the floor: the floor is pinned to its minimum and the upper bound stays;
  ## this stopped in the same way
  out <- f(c("a (==1.0)", "a (>=2.0)", "a (<=3.0)"))
  expect_identical(out$packageFullName, c("a (== 2.0)", "a (<=3.0)"))
  expect_identical(out$installResult, rep(Require:::msgPackageViolation, 2))
})

test_that("of two minimums, or two maximums, the stronger is kept; an `==` that breaks one is dropped", {
  withr::local_options(Require.verbose = -2)
  f <- function(x) trimRedundancies(x)$packageFullName
  ## both were kept, so the weaker one could be the one that was used
  expect_identical(f(c("a (>2.0)", "a (>=2.0)")), "a (>2.0)")
  expect_identical(f(c("a (>=1.0)", "a (>2.0)")), "a (>2.0)")
  expect_identical(f(c("a (>3.0)", "a (>=2.0)")), "a (>3.0)")
  expect_identical(f(c("a (<3.0)", "a (<=3.0)")), "a (<3.0)")
  expect_identical(f(c("a (<=2.0)", "a (<3.0)")), "a (<=2.0)")
  ## a minimum and a maximum are both needed
  expect_identical(f(c("a (>=1.0)", "a (<=3.0)")), c("a (>=1.0)", "a (<=3.0)"))
  ## an `==` that meets them all is all that is needed
  expect_identical(f(c("a (==2.0)", "a (>=1.0)", "a (<=3.0)")), "a (==2.0)")

  ## an `==` that does not: the inequality is kept, and the user is told
  g <- function(x) Require:::confirmEqualsDontViolateInequalitiesThenTrim(toPkgDTFull(x), verbose = 1)
  msgs <- capture_messages(out <- g(c("a (==1.0)", "a (>1.0)", "b")))
  expect_match(msgs, Require:::.txtFollowingPkgsVersionCantBeMet, all = FALSE)
  ## both rows were removed, so the package was not there at all
  expect_identical(out$packageFullName, c("a (>1.0)", "b"))
  expect_identical(out[Package == "a"]$installResult, Require:::msgPackageViolation)
  expect_identical(f(c("a (==3.0)", "a (<2.0)")), "a (<2.0)")
  ## the higher `>` was dropped
  expect_identical(f(c("a (>1.0)", "a (==2.0)", "a (>2.0)")), "a (>2.0)")
  expect_identical(f(c("a (==1.0)", "a (>1.0)", "a (>=1.0)")), "a (>1.0)")
  ## a rejected `==` pins a `>=` to its version ...
  expect_identical(f(c("a (==1.0)", "a (>=2.0)")), "a (== 2.0)")
  ## ... but not when a maximum rules that version out: it was `== 1.0` next to `< 1.0`
  out <- Require:::confirmEqualsDontViolateInequalitiesThenTrim(toPkgDTFull(c("a (==1.0)", "a (>=1.0)", "a (<1.0)")))
  expect_false("==" %in% out$inequality)
})

# ---------------------------------------------------------------------------
# Require -- what it does before, and instead of, installing
# ---------------------------------------------------------------------------
test_that("Require with no packages says so and returns NULL", {
  expect_message(out <- withVisible(Require(verbose = 1)), Require:::NoPkgsSupplied, fixed = TRUE)
  expect_null(out$value)
  expect_false(out$visible)
  expect_no_message(expect_null(Require(require = NULL, verbose = 0)))
  expect_identical(Require(character(), verbose = -2), logical())
})

test_that("Require stops on install.packagesArgs that have no names", {
  expect_error(Require("aaaR5", install.packagesArgs = list("--no-multiarch"), verbose = -2),
               "install.packagesArgs must be a list with \\*named\\* elements")
})

test_that("Require(install = FALSE) returns a named vector, one element for each package asked for", {
  lib <- fakeLib(c(aaaR5 = "1.0.0"))
  withr::local_options(Require.cloneFrom = FALSE, Require.offlineMode = FALSE, Require.noRemotes = FALSE)
  req <- function(...) Require(..., install = FALSE, libPaths = lib, standAlone = TRUE, verbose = -2)

  ## the names were missing when every package asked for was found under the name asked for
  expect_identical(req("aaaR5", require = FALSE), c(aaaR5 = FALSE))
  expect_identical(req(c("aaaR5 (>= 0.5)", "bbbR5"), require = FALSE),
                   c("aaaR5 (>= 0.5)" = FALSE, bbbR5 = FALSE))

  ## quotation marks that came along with a name are dropped
  expect_identical(req("\"aaaR5\"", require = FALSE), c(aaaR5 = FALSE))
  ## several packages in one string, one per line
  expect_identical(req("\n  aaaR5\n  # not this one\n  bbbR5\n", require = FALSE), c(aaaR5 = FALSE, bbbR5 = FALSE))

  ## a base package is loaded, and counted once; it had a second element, NA
  expect_identical(req("stats"), c(stats = TRUE))
  expect_identical(req(c("aaaR5", "stats", "tools"), require = FALSE), c(aaaR5 = FALSE, stats = FALSE, tools = FALSE))
  out <- req(c("stats", "bbbR5"), returnDetails = TRUE)
  expect_identical(out[c("stats", "bbbR5")], c(stats = TRUE, bbbR5 = FALSE))
  expect_identical(attr(out, "Require")$Package, c("bbbR5", "stats"))
})

test_that("Require.noRemotes asks for a GitHub package by its name, keeping the version needed", {
  lib <- fakeLib(c(aaaR5 = "1.0.0"))
  withr::local_options(Require.cloneFrom = FALSE, Require.offlineMode = FALSE, Require.noRemotes = TRUE)
  mess <- capture_messages(
    out <- Require(c("acct/aaaR5@main (>= 0.5)", "acct/bbbR5"), install = FALSE, require = FALSE, libPaths = lib,
                   standAlone = TRUE, verbose = 1, returnDetails = TRUE))
  expect_match(mess, "acct/aaaR5@main (>= 0.5) -> aaaR5 (>= 0.5)", fixed = TRUE, all = FALSE)
  details <- attr(out, "Require")
  expect_identical(details$packageFullName, c("aaaR5 (>= 0.5)", "bbbR5"))
  expect_identical(details$repoLocation, c("CRAN", "CRAN"))
  expect_identical(details$installedVersionOK, c(TRUE, FALSE))
})

test_that("Require(update = TRUE) is upgrade = TRUE: a package with a newer version on the repositories is installed", {
  lib <- fakeLib(c(aaaR5 = "1.0.0", bbbR5 = "1.0.0"))
  withr::local_options(Require.cloneFrom = FALSE, Require.offlineMode = FALSE)
  toInstall <- NULL
  local_mocked_bindings(
    pakDepsToPkgDT = function(packages, ...) toPkgDTFull(packages),
    getVersionOnRepos = function(pkgInstall, ...) {
      set(pkgInstall, NULL, "VersionOnRepos", ifelse(pkgInstall$Package == "aaaR5", "2.0.0", "1.0.0"))
      pkgInstall
    },
    pakInstallFiltered = function(pkgDT, ...) {
      toInstall <<- pkgDT[needInstall == Require:::.txtInstall]
      pkgDT
    },
    pakDepsCacheInvalidate = function(...) invisible(),
    .package = "Require")
  req <- function(...) Require(c("aaaR5", "bbbR5"), require = FALSE, libPaths = lib, standAlone = TRUE,
                               verbose = -2, ...)
  req()
  expect_null(toInstall)
  req(update = TRUE)
  expect_identical(toInstall$Package, "aaaR5")
  expect_identical(toInstall$versionSpec, "2.0.0")
  toInstall <- NULL
  req(upgrade = TRUE)
  expect_identical(toInstall$Package, "aaaR5")
})

test_that("Require warns about packages with no version to install, and about those that needed the internet", {
  lib <- fakeLib(character())
  withr::local_options(Require.cloneFrom = FALSE, Require.offlineMode = FALSE)
  local_mocked_bindings(
    ## pak's version of a package is not its installed version
    pakDepsToPkgDT = function(packages, ...) toPkgDTFull(packages)[, Version := "9.9.9"],
    pakInstallFiltered = function(pkgDT, ...) {
      set(pkgDT, NULL, "installResult",
          c(Require:::.txtNoneAvailable, Require:::.txtNoInternetNoLocalCantInstall, "OK")[match(
            pkgDT$Package, c("noneR5", "netR5", "okR5"))])
      pkgDT
    },
    pakDepsCacheInvalidate = function(...) invisible(),
    .package = "Require")
  warns <- capture_warnings(
    out <- Require(c("noneR5 (>= 1.0)", "netR5", "okR5"), require = FALSE, libPaths = lib, standAlone = TRUE,
                   verbose = -2, returnDetails = TRUE))
  expect_length(warns, 2)
  expect_match(warns[1], "noneR5 (>= 1.0)", fixed = TRUE)
  expect_match(warns[1], Require:::.txtCouldNotBeInstalled, fixed = TRUE)
  expect_match(warns[2], "netR5.+no internet")
  expect_false(any(grepl("okR5", warns)))
  details <- attr(out, "Require")
  expect_identical(details$VersionOnRepos, rep("9.9.9", 3))
  expect_identical(details$Version, rep(NA_character_, 3))
})

test_that("Require tries pak's download cache for failed installs when there is no internet", {
  lib <- fakeLib(character())
  withr::local_options(Require.cloneFrom = FALSE, Require.offlineMode = FALSE,
                       Require.offlineModeSetAutomatically = NULL)
  offline <- NULL
  local_mocked_bindings(
    pakDepsToPkgDT = function(packages, ...) toPkgDTFull(packages),
    pakInstallFiltered = function(pkgDT, ...) {
      set(pkgDT, NULL, "installResult", c("OK", Require:::.txtCouldNotBeInstalled))
      pkgDT
    },
    pakDepsCacheInvalidate = function(...) invisible(),
    internetExists = function(...) FALSE,
    pakOfflineInstall = function(pkgDT, ...) {
      offline <<- list(mode = getOption("Require.offlineMode"), pkgDT = data.table::copy(pkgDT))
      set(pkgDT, which(is.na(pkgDT$installResult)), "installResult", "OK")
      pkgDT
    },
    .package = "Require")
  mess <- capture_messages(
    out <- Require(c("okR5", "failR5"), require = FALSE, libPaths = lib, standAlone = TRUE, verbose = 1,
                   returnDetails = TRUE))
  expect_match(mess, "no internet detected; retrying via local pak download cache", all = FALSE)
  ## only the failed package is left to install, and it is installed offline
  expect_true(offline$mode)
  expect_identical(offline$pkgDT$installResult, c("OK", NA))
  expect_identical(offline$pkgDT[Package == "failR5"]$needInstall, Require:::.txtInstall)
  expect_identical(attr(out, "Require")$installResult, c("OK", "OK"))
  ## offline mode was Require's doing, so it is off again afterwards
  expect_false(getOption("Require.offlineMode"))

  ## with internet, the failure stands
  offline <- NULL
  local_mocked_bindings(internetExists = function(...) TRUE, .package = "Require")
  Require(c("okR5", "failR5"), require = FALSE, libPaths = lib, standAlone = TRUE, verbose = -2)
  expect_null(offline)
})

test_that("Require finds an installed package when pak returns no packages at all", {
  lib <- fakeLib(c(aaaR5 = "1.0.0"))
  withr::local_options(Require.cloneFrom = FALSE, Require.offlineMode = FALSE)
  local_mocked_bindings(pakDepsToPkgDT = function(packages, ...) toPkgDTFull(character()), .package = "Require")
  out <- Require(c("aaaR5", "goneR5"), require = FALSE, libPaths = lib, standAlone = TRUE, verbose = -2,
                 returnDetails = TRUE)
  expect_identical(c(out), c(aaaR5 = FALSE, goneR5 = FALSE))
  details <- attr(out, "Require")
  expect_identical(details$Package, "aaaR5")
  expect_identical(details$Version, "1.0.0")
  expect_identical(details$loadOrder, 1L)
})

# ---------------------------------------------------------------------------
# available.packagesCached
# ---------------------------------------------------------------------------
## Replaces the download of a repository's package list; `fetched` records each "repo type" asked for.
localFakeRepos <- function(envir = parent.frame()) {
  log <- new.env()
  log$fetched <- character()
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir(.local_envir = envir),
                      R_AVAILABLE_PACKAGES_CACHE_CONTROL_MAX_AGE = NA, .local_envir = envir)
  withr::local_options(Require.offlineMode = FALSE, Require.verbose = -2, .local_envir = envir)
  local_mocked_bindings(
    available.packagesWithCallingHandlers = function(repo, type, ...) {
      log$fetched <- c(log$fetched, paste(repo, type))
      ## the version says which repository it came from
      m <- cbind(Package = c("aaaR5", "bbbR5"), Version = paste0("1.", nchar(repo)),
                 Repository = paste0(repo, "/src/contrib"))
      rownames(m) <- m[, "Package"]
      m
    }, .package = "Require", .env = envir)
  ## what is kept in memory, so that a test can make it read the file
  log$forget <- function() {
    env <- Require:::pkgDepEnv()
    rm(list = grep("^availablePackages_.*r5\\.example\\.org", ls(env), value = TRUE), envir = env)
  }
  withr::defer(log$forget(), envir = envir)
  log
}

test_that("available.packagesCached downloads a repository's list once, then uses memory, then its file", {
  log <- localFakeRepos()
  repos <- c(CRAN = "https://one-r5.example.org")
  ## the arguments by name: available.packagesCached() cannot be given them through `...`
  ap <- function(purge, returnDataTable = TRUE)
    available.packagesCached(repos = repos, purge = purge, type = "source", returnDataTable = returnDataTable)

  out <- ap(purge = FALSE)
  expect_s3_class(out, "data.table")
  expect_identical(out$Package, c("aaaR5", "bbbR5"))
  expect_identical(log$fetched, "https://one-r5.example.org source")
  f <- Require:::availablePackagesCachedPath(repos, "source")
  expect_true(file.exists(f))

  ## from memory: the file is not needed
  unlink(f)
  expect_identical(ap(purge = FALSE), out)
  expect_length(log$fetched, 1)

  ## as a matrix, as available.packages() gives
  m <- ap(purge = FALSE, returnDataTable = FALSE)
  expect_true(is.matrix(m))
  expect_identical(rownames(m), c("aaaR5", "bbbR5"))
  expect_identical(unname(m[, "Version"]), out$Version)

  ## from the file
  saveRDS(out[1], f)
  log$forget()
  expect_identical(ap(purge = FALSE)$Package, "aaaR5")
  expect_length(log$fetched, 1)

  ## a file that cannot be read, or that has no packages, is downloaded again
  log$forget()
  writeLines(strrep("not an rds file ", 50), f)
  expect_identical(ap(purge = FALSE), out)
  expect_length(log$fetched, 2)
  log$forget()
  saveRDS(out[0], f, compress = FALSE) # a file under 200 bytes is deleted before it is read
  expect_gt(file.size(f), 200)
  expect_identical(ap(purge = FALSE), out)
  expect_length(log$fetched, 3)

  ## purge downloads again, whatever is in memory
  expect_identical(ap(purge = TRUE), out)
  expect_length(log$fetched, 4)
})

test_that("available.packagesCached downloads again, once, after the cache has been purged", {
  log <- localFakeRepos()
  repos <- c(CRAN = "https://two-r5.example.org")
  available.packagesCached(repos = repos, purge = FALSE, type = "source")
  ## as dealWithCache(purge = TRUE) leaves it
  withr::local_envvar(R_AVAILABLE_PACKAGES_CACHE_CONTROL_MAX_AGE = 0)
  log$forget()
  available.packagesCached(repos = repos, purge = FALSE, type = "source")
  expect_length(log$fetched, 2)
  expect_identical(Sys.getenv("R_AVAILABLE_PACKAGES_CACHE_CONTROL_MAX_AGE"), "")
  log$forget()
  available.packagesCached(repos = repos, purge = FALSE, type = "source")
  expect_length(log$fetched, 2)
})

test_that("available.packagesCached takes a list of repositories, with or without https://", {
  log <- localFakeRepos()
  out <- available.packagesCached(repos = list(A = "a-r5.example.org", B = "https://b-r5.example.org"),
                                  purge = FALSE, type = "source")
  expect_identical(log$fetched, c("https://a-r5.example.org source", "https://b-r5.example.org source"))
  expect_identical(out$Package, rep(c("aaaR5", "bbbR5"), 2))
  expect_identical(unique(out$Repository),
                   c("https://a-r5.example.org/src/contrib", "https://b-r5.example.org/src/contrib"))

  ## offline mode does not purge, so what is in memory is used
  withr::local_options(Require.offlineMode = TRUE)
  expect_identical(
    available.packagesCached(repos = list(A = "a-r5.example.org", B = "https://b-r5.example.org"),
                             purge = TRUE, type = "source"), out)
  expect_length(log$fetched, 2)
})

test_that("available.packagesCached keeps repositories apart when their urls start the same", {
  log <- localFakeRepos()
  jan <- available.packagesCached(repos = c(CRAN = "https://snapshots-r5.example.org/2026-01-01"),
                                  purge = FALSE, type = "source")
  ## this was the January list: in memory the two had the same name, the first 20 characters of the url
  feb <- available.packagesCached(repos = c(CRAN = "https://snapshots-r5.example.org/cran/2026-02-01"),
                                  purge = FALSE, type = "source")
  expect_length(log$fetched, 2)
  expect_match(jan$Repository, "2026-01-01", fixed = TRUE)
  expect_match(feb$Repository, "2026-02-01", fixed = TRUE)
  expect_false(identical(jan$Version, feb$Version))
})

test_that("available.packagesCached(type = 'both') has binary and source where there are binaries", {
  log <- localFakeRepos()
  local_mocked_bindings(isWindows = function() TRUE, .package = "Require")
  out <- available.packagesCached(repos = c(CRAN = "https://both-r5.example.org"), purge = FALSE, type = "both")
  expect_identical(log$fetched, paste("https://both-r5.example.org", c("binary", "source")))
  expect_identical(NROW(out), 4L)
})

# ---------------------------------------------------------------------------
# pkgDepTopoSort / pkgDepTopoSortMemoise / detachAll
# ---------------------------------------------------------------------------
test_that("pkgDepTopoSort(reverse = TRUE) finds what depends on a package, in one step or all", {
  withr::local_options(Require.verbose = -2)
  ## cR5 -> bR5 -> aR5 and eR5 -> dR5
  lib <- fakeLib(c(aR5 = "1.0", bR5 = "1.0", cR5 = "1.0", dR5 = "1.0", eR5 = "1.0"),
                 imports = c(bR5 = "aR5", cR5 = "bR5 (>= 0.1)", eR5 = "dR5"))

  out <- pkgDepTopoSort(c("aR5", "dR5", "cR5"), reverse = TRUE, libPaths = lib)
  expect_setequal(names(out), c("aR5", "dR5", "cR5"))
  expect_identical(out$aR5, c("bR5", "cR5"))
  expect_identical(out$dR5, "eR5")
  expect_null(out$cR5)

  ## it stopped with "attempt to set an attribute on NULL"
  out <- pkgDepTopoSort(c("aR5", "dR5", "cR5"), reverse = TRUE, recursive = FALSE, libPaths = lib)
  expect_identical(out$aR5, "bR5")
  expect_identical(out$dR5, "eR5")
  expect_null(out$cR5)
})

test_that("pkgDepTopoSort(topoSort = FALSE) orders by number of dependencies; a package is not its own dependency", {
  g <- list(a = c("b", "c", "a (>= 1.0)"), b = "c", c = character())
  out <- pkgDepTopoSort(names(g), deps = g, topoSort = FALSE)
  expect_named(out, c("c", "b", "a"))
  expect_identical(out$a, c("b", "c"))
  expect_identical(unname(unlist(attr(out, "installSafeGroups"))), c(0, 0, 0))

  expect_named(pkgDepTopoSort(names(g), deps = g), c("c", "b", "a"))
})

## Empties what pkgDepTopoSortMemoise() has saved, and puts it back afterwards.
localNoSavedTopoSort <- function(envir = parent.frame()) {
  pe <- Require:::pkgEnv()
  old <- get0("pkgDepTopoSort", envir = pe, inherits = FALSE)
  withr::defer(if (is.null(old)) suppressWarnings(rm("pkgDepTopoSort", envir = pe)) else
    assign("pkgDepTopoSort", old, envir = pe), envir = envir)
  suppressWarnings(rm("pkgDepTopoSort", envir = pe))
}

test_that("pkgDepTopoSortMemoise works each set of arguments out once", {
  localNoSavedTopoSort()

  n <- 0
  local_mocked_bindings(pkgDepTopoSort = function(packages, deps, ...) {
    n <<- n + 1
    list(packages = packages, deps = deps, n = n)
  }, .package = "Require")
  m <- Require:::pkgDepTopoSortMemoise
  withr::local_options(Require.useMemoise = TRUE)

  first <- m(packages = "aR5", deps = list(aR5 = "bR5"))
  second <- m(packages = "aR5", deps = list(aR5 = "cR5"))
  expect_identical(n, 2)
  expect_identical(m(packages = "aR5", deps = list(aR5 = "bR5")), first)
  expect_identical(m(packages = "aR5", deps = list(aR5 = "cR5")), second)
  ## only the latest set of arguments for a package was found again
  expect_identical(n, 2)
  m(packages = "zR5", deps = list(aR5 = "bR5"))
  expect_identical(n, 3)

  ## it stopped with "could not find function"
  withr::local_options(Require.useMemoise = FALSE)
  expect_identical(m(packages = "aR5", deps = list(aR5 = "bR5"))$n, 4)
  expect_identical(m(packages = "aR5", deps = list(aR5 = "bR5"))$n, 5)
})

test_that("detachAll leaves the packages R attaches at startup alone", {
  withr::local_options(Require.verbose = -2)
  ## utils and stats come up as packages to unload, here as packages that depend on the one named
  local_mocked_bindings(
    pkgDep = function(...) list(),
    pkgDepTopoSortMemoise = function(packages, reverse = FALSE, ...) {
      if (isTRUE(reverse)) c("utils", "stats") else stats::setNames(vector("list", length(packages)), packages)
    }, .package = "Require")
  out <- Require:::detachAll("notLoadedR5", verbose = -2)
  ## utils was taken off the search path, then failed to unload, so it stayed off
  expect_true(all(c("package:utils", "package:stats") %in% search()))
  ## or named directly
  out <- Require:::detachAll("utils", verbose = -2)
  expect_true("package:utils" %in% search())
})

test_that("detachAll unloads a package", {
  skip_if(isNamespaceLoaded("stats4"))
  loadNamespace("stats4")
  withr::defer(try(unloadNamespace("stats4"), silent = TRUE))
  ## only the dependency lookup is replaced: detachAll() stopped with "argument "packages" is missing"
  local_mocked_bindings(
    pkgDep = function(packages, ...) stats::setNames(lapply(packages, function(p) character()), packages),
    .package = "Require")
  localNoSavedTopoSort()
  out <- Require:::detachAll("stats4", verbose = -2)
  expect_identical(out[["stats4"]], 2)
  expect_false(isNamespaceLoaded("stats4"))
})

# ---------------------------------------------------------------------------
# compareVersion2 / parseMultiLinePackages
# ---------------------------------------------------------------------------
test_that("compareVersion2 takes versions as numeric_version, and \"NA\" as a missing version", {
  expect_identical(unname(compareVersion2(package_version("1.2.0"), "1.1.0", ">=")), TRUE)
  expect_identical(unname(compareVersion2("1.2.0", package_version(c("1.1.0", "1.3")), ">=")), c(TRUE, FALSE))
  expect_identical(unname(compareVersion2(package_version("1.2.0"), package_version("1.2.0"), "==")), TRUE)
  expect_identical(unname(compareVersion2(c("NA", "1.0", "1.0"), c("1.0", "NA", "1.0"), ">=")), c(NA, NA, TRUE))
  expect_identical(unname(compareVersion2(c("1.0", "2.0"), "1.5", c(">", NA))), c(FALSE, NA))
})

test_that("parseMultiLinePackages keeps a name only for an element that is one package", {
  p <- Require:::parseMultiLinePackages
  expect_identical(p(c(x = "aR5", y = "\n bR5 \n", z = "cR5\ndR5")),
                   c(x = "aR5", y = "bR5", "cR5", "dR5"))
  ## nothing but comments and blank lines
  expect_identical(p("\n# only\n  \n"), character(0))
  expect_identical(p(c(a = "\n# only\n")), character(0))
  expect_identical(p(c("aR5", "\n# only\n")), "aR5")
})

# ---------------------------------------------------------------------------
# DESCRIPTION files, and the environments their contents are kept in
# ---------------------------------------------------------------------------
test_that("DESCRIPTIONFileVersionV gives NA for a DESCRIPTION with no Version", {
  d <- withr::local_tempdir()
  with <- file.path(d, "with")
  without <- file.path(d, "without")
  writeLines(c("Package: aR5", "Version: 1.2.3"), with)
  writeLines("Package: bR5", without)
  expect_identical(Require:::DESCRIPTIONFileVersionV(c(with, without)), c("1.2.3", NA))
  expect_identical(Require:::DESCRIPTIONFileVersionV(with, purge = TRUE), "1.2.3")
  ## the lines of a DESCRIPTION instead of its file
  expect_identical(Require:::DESCRIPTIONFileVersionV(list(c("Package: cR5", "Version: 3.0"))), "3.0")
})

test_that("DESCRIPTIONFileDeps can drop the version requirements, and takes NULL", {
  f <- withr::local_tempfile()
  writeLines(c("Package: aR5", "Version: 1.0", "Imports: bR5 (>= 1.0), cR5", "Depends: R (>= 4.3), dR5"), f)
  expect_identical(Require:::DESCRIPTIONFileDeps(f), c("dR5", "bR5 (>= 1.0)", "cR5"))
  ## R itself is not a package: without its version it was left in
  expect_identical(Require:::DESCRIPTIONFileDeps(f, keepVersionNumber = FALSE), c("dR5", "bR5", "cR5"))
  expect_identical(Require:::DESCRIPTIONFileDeps(c("Package: depsR5", "Version: 1.0", "Depends: R, R6, dR5")),
                   c("R6", "dR5"))
  expect_identical(Require:::DESCRIPTIONFileDeps(f, which = "Imports", keepSeparate = TRUE),
                   list(Imports = c("bR5 (>= 1.0)", "cR5")))
  expect_length(Require:::DESCRIPTIONFileDeps(NULL), 0)
  ## two DESCRIPTIONs with the same package and version are read each for itself: they shared a result
  expect_identical(Require:::DESCRIPTIONFileDeps(c("Package: sameR5", "Version: 1.0", "Imports: xR5")), "xR5")
  expect_identical(Require:::DESCRIPTIONFileDeps(c("Package: sameR5", "Version: 1.0", "Imports: yR5")), "yR5")
  ## a file that changes is read again
  writeLines(c("Package: aR5", "Version: 1.1", "Imports: eR5"), f)
  expect_identical(Require:::DESCRIPTIONFileDeps(f), "eR5")
  expect_identical(Require:::DESCRIPTIONFileVersionV(f), "1.1")
})

test_that(".cleanup removes Require's own user cache folder, and no other package's", {
  withr::local_envvar(R_USER_CACHE_DIR = withr::local_tempdir())
  mine <- tools::R_user_dir("Require", "cache")
  other <- tools::R_user_dir("otherPkgR5", "cache")
  dir.create(mine, recursive = TRUE)
  dir.create(other, recursive = TRUE)
  Require:::.cleanupUserCacheDir()
  ## every package's folder was deleted
  expect_false(dir.exists(mine))
  expect_true(dir.exists(other))
  ## the "R" folder above goes too when Require's was all there was in it
  unlink(other, recursive = TRUE)
  dir.create(mine, recursive = TRUE)
  Require:::.cleanupUserCacheDir()
  expect_false(dir.exists(dirname(mine)))
})

test_that("a base package asked for with a version is loaded", {
  withr::local_options(Require.verbose = -2)
  if ("package:stats4" %in% search()) withr::defer(library(stats4)) else
    withr::defer(try(detach("package:stats4"), silent = TRUE))
  ## it was not attached, and its result was NA
  out <- Require("stats4 (>= 1.0)", install = FALSE)
  expect_identical(out, c("stats4 (>= 1.0)" = TRUE))
  expect_true("package:stats4" %in% search())
})

test_that("the environments Require keeps its results in are made when first asked for", {
  ## with Require.cachePersist they are in .GlobalEnv, where there may be none yet
  old <- get0(Require:::.envPkgName, envir = .GlobalEnv, inherits = FALSE)
  withr::defer(if (is.null(old)) rm(list = Require:::.envPkgName, envir = .GlobalEnv) else
    assign(Require:::.envPkgName, old, envir = .GlobalEnv))
  if (!is.null(old)) rm(list = Require:::.envPkgName, envir = .GlobalEnv)
  withr::local_options(Require.cachePersist = TRUE, Require.offlineMode = FALSE)

  pe <- Require:::pkgEnv()
  expect_true(is.environment(pe))
  expect_identical(get(Require:::.envPkgName, envir = .GlobalEnv), pe)
  expect_identical(Require:::pkgEnv(), pe)
  expect_false(identical(pe, Require:::pkgEnv(envir = new.env())))
  forget <- function() rm(list = ls(pe, all.names = TRUE), envir = pe)

  ## asking for an inner one makes the one it is in, not the inner one itself
  expect_null(Require:::pkgDepEnv())
  expect_null(Require:::envPkgDepDeps())
  expect_true(is.environment(Require:::pkgDepEnv()))

  ## making an inner one makes the one it is in
  forget()
  deps <- Require:::envPkgDepDepsCreate()
  expect_identical(Require:::envPkgDepDeps(), deps)
})

test_that(".setupExample sets the options for the examples and returns the ones it replaced", {
  withr::local_options(Ncpus = 7L, Require.RequirePkgCache = "somewhere")
  old <- Require:::.setupExample()
  expect_identical(getOption("Ncpus"), 2L)
  expect_false(getOption("Require.RequirePkgCache"))
  expect_identical(old$opts, list(Ncpus = 7L, Require.RequirePkgCache = "somewhere"))
})

# ---------------------------------------------------------------------------
# Require() result order / fillDefaults / pkgDepTopoSort(returnFull) / detachAll
# ---------------------------------------------------------------------------
test_that("Require() returns its result in the order the packages were asked for, base packages too", {
  withr::local_options(Require.verbose = -2)
  pkgs <- c("stats", "data.table", "tools", "utils")
  ## the base packages came back after the others
  expect_identical(names(Require(pkgs, install = FALSE)), pkgs)
  expect_identical(names(Require(rev(pkgs), install = FALSE)), rev(pkgs))
})

test_that("fillDefaults fills only arguments with no default of their own", {
  from <- function(a = 1, b = 2, ...) NULL
  f <- function(a, b = 3, d, e = 4) {
    Require:::fillDefaults(from)
    list(a = a, b = b, e = e, dMissing = missing(d))
  }
  ## e, which `from` lacks, was set to NULL; b, which has its own default, was set to 2
  expect_identical(f(), list(a = 1, b = 3, e = 4, dMissing = TRUE))
  expect_identical(f(a = 5), list(a = 5, b = 3, e = 4, dMissing = TRUE))
  ## a function with `...` stopped with "argument is missing, with no default";
  ## a local function stopped with "object 'g' not found"
  g <- function(a, ...) {
    Require:::fillDefaults(from)
    a
  }
  expect_identical(g(), 1)
})

test_that("pkgDepTopoSort(returnFull = FALSE) gives the dependencies in the set, with or without topoSort", {
  d <- list(a = c("b", "x"), b = c("x", "y"), c = character())
  for (ts in c(TRUE, FALSE)) {
    out <- pkgDepTopoSort(names(d), deps = d, returnFull = FALSE, topoSort = ts)
    ## with topoSort = FALSE every element was empty
    expect_identical(out[["a"]], "b", info = paste("topoSort =", ts))
    expect_identical(out[["b"]], character(), info = paste("topoSort =", ts))
  }
  expect_identical(pkgDepTopoSort(names(d), deps = d, returnFull = TRUE)[["a"]], c("b", "x"))
})

test_that("detachAll leaves alone the loaded packages that do not depend on it", {
  for (p in c("stats4", "splines")) try(unloadNamespace(p), silent = TRUE)
  skip_if(isNamespaceLoaded("stats4") || isNamespaceLoaded("splines"))
  loadNamespace("stats4")
  loadNamespace("splines")
  withr::defer({
    try(unloadNamespace("stats4"), silent = TRUE)
    try(unloadNamespace("splines"), silent = TRUE)
  })
  local_mocked_bindings(
    pkgDep = function(packages, ...) stats::setNames(lapply(packages, function(p) character()), packages),
    .package = "Require")
  localNoSavedTopoSort()
  out <- Require:::detachAll("stats4", verbose = -2)
  expect_identical(out[["stats4"]], 2)
  expect_false(isNamespaceLoaded("stats4"))
  ## every loaded package was taken as one that depends on stats4, and unloaded
  expect_true(isNamespaceLoaded("splines"))
  expect_false("splines" %in% names(out))
})
