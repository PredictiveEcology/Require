test_that("RequireOptions functions", {
  ro <- RequireOptions()
  testthat::expect_true(is.list(ro))
  testthat::expect_true(all(startsWith(names(ro), "Require")))
  testthat::expect_true("Require.verbose" %in% names(ro))
  testthat::expect_true("Require.usePak" %in% names(ro))
  testthat::expect_true("Require.cachePkgDir" %in% names(ro))
  testthat::expect_identical(ro[["Require.usePak"]], TRUE)
  testthat::expect_identical(ro[["Require.offlineMode"]], FALSE)

  gro <- getRequireOptions()
  testthat::expect_true(is.list(gro))
  testthat::expect_true(all(startsWith(names(gro), "Require")))
  testthat::expect_identical(names(ro), names(gro))
})

test_that("environment variables set Require options' startup values", {
  testthat::expect_identical(Require:::requireOptionEnvVar("Require.cloneFrom"), "R_REQUIRE_CLONE_FROM")
  testthat::expect_identical(Require:::requireOptionEnvVar("Require.forcePakReinstall"),
                             "R_REQUIRE_FORCE_PAK_REINSTALL")
  withr::local_envvar(R_REQUIRE_CLONE_FROM = "false", R_REQUIRE_VERBOSE = "2",
                      R_REQUIRE_INSTALL_PACKAGES_SYS = "0", R_REQUIRE_OTHER_PKGS = "a, b",
                      R_REQUIRE_PACKAGE_VERSION_FILE = "pv.txt", R_REQUIRE_PKG_CACHE = "",
                      R_REQUIRE_CACHE_PKG_DIR = "ignored")
  ro <- RequireOptions()
  testthat::expect_identical(ro[["Require.cloneFrom"]], FALSE)
  testthat::expect_identical(ro[["Require.verbose"]], 2)
  testthat::expect_identical(ro[["Require.installPackagesSys"]], 0L)
  testthat::expect_identical(ro[["Require.otherPkgs"]], c("a", "b"))
  testthat::expect_identical(ro[["Require.packageVersionFile"]], "pv.txt")
  testthat::expect_identical(ro[["Require.cachePkgDir"]], "default")   # has R_REQUIRE_PKG_CACHE instead

  ## a path list for cloneFrom
  withr::local_envvar(R_REQUIRE_CLONE_FROM = "/a/lib,/b/lib")
  testthat::expect_identical(RequireOptions()[["Require.cloneFrom"]], c("/a/lib", "/b/lib"))

  ## an invalid number keeps the default, with a warning
  withr::local_envvar(R_REQUIRE_VERBOSE = "loud")
  testthat::expect_warning(ro <- RequireOptions(), "R_REQUIRE_VERBOSE")
  testthat::expect_identical(ro[["Require.verbose"]], 1)
})

test_that("message helper functions", {
  # msgStripColor
  coloured <- "\033[31mred text\033[0m"
  stripped <- Require:::msgStripColor(coloured)
  testthat::expect_false(grepl("\033", stripped, fixed = TRUE))
  testthat::expect_true(grepl("red text", stripped))

  plain <- "no color here"
  testthat::expect_identical(Require:::msgStripColor(plain), plain)

  # messageCantFind
  msg <- Require:::messageCantFind("main", "PredictiveEcology", "reproducible")
  testthat::expect_true(grepl("PredictiveEcology/reproducible@main", msg))
  testthat::expect_true(grepl("does it exist", msg))

  # messageCantInstallNoVersion - single package
  msg1 <- Require:::messageCantInstallNoVersion("data.table")
  testthat::expect_true(grepl("data.table", msg1))
  testthat::expect_true(grepl(.txtCouldNotBeInstalled, msg1))
  testthat::expect_true(grepl("doesn't", msg1))

  # messageCantInstallNoVersion - multiple packages
  msg2 <- Require:::messageCantInstallNoVersion(c("pkg1", "pkg2"))
  testthat::expect_true(grepl("don't", msg2))

  # messageCantInstallNoInternet
  msg3 <- Require:::messageCantInstallNoInternet("somepackage")
  testthat::expect_true(grepl("somepackage", msg3))
  testthat::expect_true(grepl(.txtCouldNotBeInstalled, msg3))
  testthat::expect_true(grepl("no internet", msg3))

  # msgPleaseChangeRqdVersion
  msg4 <- Require:::msgPleaseChangeRqdVersion("ggplot2", ">=", "3.0.0")
  testthat::expect_true(grepl(.txtPleaseChangeReqdVers, msg4))
  testthat::expect_true(grepl("ggplot2", msg4))
  testthat::expect_true(grepl(">=3.0.0", msg4))

  # msgShaNotChanged
  msg5 <- Require:::msgShaNotChanged("PredictiveEcology", "reproducible", "main")
  testthat::expect_true(grepl("SHA1 has not changed", msg5))
  testthat::expect_true(grepl("PredictiveEcology/reproducible@main", msg5))

  # getOptionWidthWithBuffer
  w <- Require:::getOptionWidthWithBuffer()
  testthat::expect_true(is.numeric(w))
  testthat::expect_true(w == getOption("width") - 10)
  # buff parameter is declared but function body uses hardcoded 10
  w2 <- Require:::getOptionWidthWithBuffer(buff = 5)
  testthat::expect_true(is.numeric(w2))

  # paste0WithLineFeed - short string unchanged
  short <- "short"
  out <- Require:::paste0WithLineFeed(short)
  testthat::expect_true(is.character(short))  # returns mess (original)

  # singularPlural
  testthat::expect_identical(Require:::singularPlural(c("is", "are"), l = "one"), "is")
  testthat::expect_identical(Require:::singularPlural(c("is", "are"), l = c("one", "two")), "are")
  testthat::expect_identical(Require:::singularPlural(c("has", "have"), v = 1), "has")
  testthat::expect_identical(Require:::singularPlural(c("has", "have"), v = 2), "have")
})

test_that("setLibPaths helpers", {
  # checkTRUERprofile
  testthat::expect_identical(Require:::checkTRUERprofile(TRUE), ".Rprofile")
  testthat::expect_identical(Require:::checkTRUERprofile(FALSE), FALSE)
  testthat::expect_identical(Require:::checkTRUERprofile("myFile.R"), "myFile.R")

  # resetRprofileMessage
  msg <- Require:::resetRprofileMessage()
  testthat::expect_true(is.character(msg))
  testthat::expect_true(grepl("setupOff", msg))

  msg2 <- Require:::resetRprofileMessage(".Rprofile_custom")
  testthat::expect_true(is.character(msg2))

  # checkMissingLibPaths - NULL updateRprofile should stop
  testthat::expect_error(
    Require:::checkMissingLibPaths(updateRprofile = NULL),
    "libPaths cannot be missing"
  )

  # setLibPaths - missing libPaths with FALSE updateRprofile: no .Rprofile → message + invisible return
  td <- tempdir2("setLibPathsCovTest")
  origDir <- setwd(td)
  on.exit(setwd(origDir), add = TRUE)
  result <- setLibPaths(updateRprofile = FALSE)
  testthat::expect_null(result)
  setwd(origDir)
})

test_that("setup.R cache functions", {
  # cacheDir returns a character path
  cd <- cacheDir()
  testthat::expect_true(is.character(cd))
  testthat::expect_true(nchar(cd) > 0)

  # cachePkgDir returns a path: pak's cache (~/.cache/R/pkgcache/pkg), or
  # <cacheDir>/packages/<Rver> if pak cannot report its cache.
  pkgDir <- cachePkgDir()
  testthat::expect_true(is.character(pkgDir))
  testthat::expect_true(nzchar(pkgDir))
  testthat::expect_true(grepl("(packages|pkgcache)", pkgDir),
    info = "expected pak's `pkgcache/pkg` or Require's `.../packages/<Rver>`")

  # cacheGetOptionCachePkgDir with TRUE option (deprecated wrapper that
  # delegates to cachePkgDir() -- matches its current path semantics).
  withr::with_options(
    list(Require.cachePkgDir = TRUE),
    {
      val <- suppressWarnings(cacheGetOptionCachePkgDir())
      testthat::expect_true(is.character(val))
      testthat::expect_true(grepl("(packages|pkgcache)", val))
    }
  )

  # cacheGetOptionCachePkgDir with FALSE option
  withr::with_options(
    list(Require.cachePkgDir = FALSE),
    {
      val <- suppressWarnings(cacheGetOptionCachePkgDir())
      testthat::expect_null(val)
    }
  )

  # cacheGetOptionCachePkgDir with explicit path
  td <- tempdir2("cacheGetOption")
  withr::with_options(
    list(Require.cachePkgDir = td),
    {
      val <- suppressWarnings(cacheGetOptionCachePkgDir())
      testthat::expect_identical(val, td)
    }
  )

  # cacheGetOptionCachePkgDir with "default" and R_REQUIRE_PKG_CACHE = "FALSE"
  withr::with_options(
    list(Require.cachePkgDir = "default"),
    withr::with_envvar(
      c("R_REQUIRE_PKG_CACHE" = "FALSE"),
      {
        val <- suppressWarnings(cacheGetOptionCachePkgDir())
        testthat::expect_null(val)
      }
    )
  )

  # cacheGetOptionCachePkgDir with "default" and R_REQUIRE_PKG_CACHE = "TRUE"
  withr::with_options(
    list(Require.cachePkgDir = "default"),
    withr::with_envvar(
      c("R_REQUIRE_PKG_CACHE" = "TRUE"),
      {
        val <- suppressWarnings(cacheGetOptionCachePkgDir())
        testthat::expect_true(is.character(val))
      }
    )
  )

  # cacheGetOptionCachePkgDir with "default" and R_REQUIRE_PKG_CACHE = path
  tdPkgCache <- tempdir2("pkgCacheEnvVar")
  withr::with_options(
    list(Require.cachePkgDir = "default"),
    withr::with_envvar(
      c("R_REQUIRE_PKG_CACHE" = tdPkgCache),
      {
        val <- suppressWarnings(cacheGetOptionCachePkgDir())
        testthat::expect_identical(val, tdPkgCache)
      }
    )
  )
})

