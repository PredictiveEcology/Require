## Unit tests for the lines the CI coverage run (NOT_CRAN=true, CI=true) still did not reach,
## the error-handling branches among them: each is given the error, warning or message it is
## there to catch. Everything runs offline and installs nothing.

## A library that installed.packages() reads as holding `pkgs`, given as c(name = "version").
## `extra` is a list of more DESCRIPTION fields, c(Field = "value"), named by package.
fakeLib7 <- function(pkgs, extra = list(), envir = parent.frame()) {
  lib <- withr::local_tempdir(.local_envir = envir)
  for (p in names(pkgs)) {
    dir.create(file.path(lib, p, "Meta"), recursive = TRUE)
    desc <- c(Package = p, Version = pkgs[[p]], Built = paste0("R ", getRversion(), "; ; 2026-01-01 00:00:00 UTC; unix"),
              extra[[p]])
    write.dcf(as.list(desc), file.path(lib, p, "DESCRIPTION"))
    saveRDS(list(DESCRIPTION = desc, Built = list(R = getRversion())), file.path(lib, p, "Meta", "package.rds"))
  }
  lib
}

## A DESCRIPTION of more than 100 bytes: smaller cached files are treated as failed downloads.
fakeDESCRIPTION7 <- function(pkg, version) {
  paste0(c(paste0("Package: ", pkg), paste0("Version: ", version), "Title: A Fake Package For Tests",
           "Description: Long enough to be more than one hundred bytes on disk, so it is kept.",
           "License: GPL-3"), collapse = "\n")
}

## Stands in for utils::download.file(). `content` is a list of text to write, named by a regular
## expression for the url; any other url fails as a 404 does. `seen$urls` records every url.
fakeDownloadFile7 <- function(content, seen = new.env()) {
  seen$urls <- character()
  function(url, destfile, ...) {
    seen$urls <- c(seen$urls, url)
    hit <- names(content)[vapply(names(content), grepl, logical(1), x = url)]
    if (!length(hit)) stop("cannot open URL '", url, "'")
    if (is.raw(content[[hit[1]]])) writeBin(content[[hit[1]]], destfile) else cat(content[[hit[1]]], file = destfile)
    0L
  }
}

## No token, no GITHUB_PAT, an empty Require cache, and nothing that looks at the internet.
localNoGitHubAccess7 <- function(envir = parent.frame()) {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir(.local_envir = envir),
                      GITHUB_PAT = NA, GITHUB_TOKEN = NA, .local_envir = envir)
  withr::local_options(Require.verbose = -2, Require.offlineMode = FALSE,
                       Require.offlineModeSetAutomatically = NULL, Require.checkInternet = FALSE,
                       .local_envir = envir)
  local_mocked_bindings(getGitCredsToken = function() NULL, internetExists = function(...) TRUE,
                        urlExists = function(...) TRUE, .package = "Require", .env = envir)
}

## What api.github.com/repos/<acct>/<repo>/git/refs sends, for branches given as c(name = sha).
fakeGitRefs7 <- function(branches) {
  paste0("[", paste0(
    '{"ref":"refs/heads/', names(branches), '","node_id":"x",',
    '"url":"https://api.github.com/repos/acct/repo/git/refs/heads/', names(branches), '",',
    '"object":{"sha":"', branches, '","type":"commit",',
    '"url":"https://api.github.com/repos/acct/repo/git/commits/', branches, '"}}', collapse = ","), "]")
}

# ---------------------------------------------------------------------------
# available.packagesWithCallingHandlers / enableSSLWorkaround
# ---------------------------------------------------------------------------
## What utils::available.packages() warns when it cannot read a repository's index
warnNoIndex7 <- function(repo) {
  warning("unable to access index for repository ", repo, "/src/contrib:\n  cannot open URL '",
          repo, "/src/contrib/PACKAGES'", call. = FALSE)
}
apMatrix7 <- function(pkgs = character()) {
  matrix(c(pkgs, rep("1.0", length(pkgs))), ncol = 2, dimnames = list(pkgs, c("Package", "Version")))
}

test_that("available.packagesWithCallingHandlers retries once with the SSL workaround when the index cannot be read", {
  withr::local_options(Require.offlineMode = FALSE, Require.offlineModeSetAutomatically = NULL)
  expect_match("unable to access index for repository https://x/src/contrib", Require:::.txtUnableToAccessIndex)
  calls <- list()
  local_mocked_bindings(
    available.packages = function(repos, type, ignore_repo_cache, ...) {
      calls[[length(calls) + 1]] <<- list(ignore_repo_cache = ignore_repo_cache,
                                          ssl = Sys.getenv("R_LIBCURL_SSL_REVOKE_BEST_EFFORT"))
      if (length(calls) == 1) {
        warnNoIndex7(repos)
        return(apMatrix7())
      }
      apMatrix7("aaaR7")
    },
    setOfflineModeTRUE = function(...) stop("must not go offline: the second try worked"),
    .package = "Require")

  ## the variable was not set: it is set for the second try only, and unset again afterwards
  withr::local_envvar(R_LIBCURL_SSL_REVOKE_BEST_EFFORT = NA)
  expect_no_warning(out <- Require:::available.packagesWithCallingHandlers("https://x", "source", verbose = -2))
  expect_identical(rownames(out), "aaaR7")
  expect_identical(calls, list(list(ignore_repo_cache = FALSE, ssl = ""),
                               list(ignore_repo_cache = TRUE, ssl = "TRUE")))
  expect_identical(Sys.getenv("R_LIBCURL_SSL_REVOKE_BEST_EFFORT", unset = NA), NA_character_)

  ## the variable was set by the user: their value is put back
  withr::local_envvar(R_LIBCURL_SSL_REVOKE_BEST_EFFORT = "userValue")
  calls <- list()
  out <- Require:::available.packagesWithCallingHandlers("https://x", "source", verbose = -2)
  expect_identical(vapply(calls, `[[`, "", "ssl"), c("userValue", "TRUE"))
  expect_identical(Sys.getenv("R_LIBCURL_SSL_REVOKE_BEST_EFFORT"), "userValue")
})

test_that("available.packagesWithCallingHandlers sets offline mode when the index cannot be read on the second try either", {
  withr::local_options(Require.offlineMode = FALSE, Require.offlineModeSetAutomatically = NULL)
  withr::local_envvar(R_LIBCURL_SSL_REVOKE_BEST_EFFORT = NA)
  n <- 0
  local_mocked_bindings(
    available.packages = function(repos, ...) {
      n <<- n + 1
      warnNoIndex7(repos)
      apMatrix7()
    },
    internetExists = function(...) FALSE,
    .package = "Require")
  expect_message(out <- Require:::available.packagesWithCallingHandlers("https://x", "source", verbose = 1),
                 "Internet appears to be unavailable")
  expect_identical(n, 2)
  expect_identical(NROW(out), 0L)
  expect_true(getOption("Require.offlineMode"))
  expect_true(getOption("Require.offlineModeSetAutomatically"))

  ## the same when available.packages() stops rather than warns
  withr::local_options(Require.offlineMode = FALSE, Require.offlineModeSetAutomatically = NULL)
  n <- 0
  local_mocked_bindings(
    available.packages = function(repos, ...) {
      n <<- n + 1
      stop("cannot open URL '", repos, "/src/contrib/PACKAGES'")
    }, .package = "Require")
  out <- suppressMessages(Require:::available.packagesWithCallingHandlers("https://x", "source", verbose = -2))
  expect_s3_class(out, "try-error")
  expect_identical(n, 2)
  expect_true(getOption("Require.offlineMode"))
})

test_that("available.packagesWithCallingHandlers drops the PACKAGES.rds warnings and passes on any other", {
  withr::local_options(Require.offlineMode = FALSE)
  n <- 0
  local_mocked_bindings(
    available.packages = function(repos, ...) {
      n <<- n + 1
      ## r-universe has no PACKAGES.rds; R then reads PACKAGES.gz
      warning("cannot open URL '", repos, "/src/contrib/PACKAGES.rds': HTTP status was '404 Not Found'")
      warning("downloaded length 0 != reported length 162")
      if (identical(repos, "https://odd")) warning("number of items to replace is odd")
      apMatrix7("aaaR7")
    },
    setOfflineModeTRUE = function(...) stop("must not go offline"),
    .package = "Require")
  expect_no_warning(out <- Require:::available.packagesWithCallingHandlers("https://x", "source"))
  expect_identical(rownames(out), "aaaR7")
  expect_identical(n, 1)

  expect_warning(out <- Require:::available.packagesWithCallingHandlers("https://odd", "source"),
                 "^number of items to replace is odd$")
  expect_identical(rownames(out), "aaaR7")
  expect_identical(n, 2)
})

# ---------------------------------------------------------------------------
# dlArchiveVersionsAvailable
# ---------------------------------------------------------------------------
test_that("dlArchiveVersionsAvailable reads a repository's archive index once, and gives NULL for a package not in it", {
  ## also when it is the first thing called in a session: it stopped with "use of NULL environment is defunct"
  pe <- Require:::pkgEnv()
  saved <- get0(Require:::.envPkgDepName, envir = pe)
  withr::defer(assign(Require:::.envPkgDepName, saved, envir = pe))
  suppressWarnings(rm(list = Require:::.envPkgDepName, envir = pe))
  repoDir <- withr::local_tempdir()
  dir.create(file.path(repoDir, "src", "contrib", "Meta"), recursive = TRUE)
  repo <- paste0("file://", normalizePath(repoDir, winslash = "/"))
  archiveFile <- Require:::archiveFile(repo)
  withr::defer(suppressWarnings(rm(list = archiveFile, envir = Require:::pkgDepEnv())))
  mk <- function(files, mtime) data.frame(size = 100, mtime = as.POSIXct(mtime, tz = "UTC"), row.names = files)
  saveRDS(list(aaaR7 = mk(c("aaaR7/aaaR7_1.1.tar.gz", "aaaR7/aaaR7_1.0.tar.gz"), c("2021-01-01", "2020-01-01"))),
          file.path(repoDir, "src", "contrib", "Meta", "archive.rds"))

  out <- dlArchiveVersionsAvailable(c("aaaR7", "notArchivedR7"), repos = repo, verbose = -2)
  expect_named(out, c("aaaR7", "notArchivedR7"))
  ## oldest first
  expect_identical(out$aaaR7$PackageUrl, c("aaaR7/aaaR7_1.0.tar.gz", "aaaR7/aaaR7_1.1.tar.gz"))
  expect_identical(unique(out$aaaR7$repo), repo)
  expect_null(out$notArchivedR7)

  ## the index is kept for the session: the file is not read again
  unlink(file.path(repoDir, "src", "contrib", "Meta", "archive.rds"))
  expect_identical(dlArchiveVersionsAvailable("aaaR7", repos = repo, verbose = -2)$aaaR7$PackageUrl,
                   out$aaaR7$PackageUrl)
})

test_that("available.packagesCached works when it is the first thing called in a session", {
  ## it stopped with "use of NULL environment is defunct"
  pe <- Require:::pkgEnv()
  saved <- get0(Require:::.envPkgDepName, envir = pe)
  withr::defer(assign(Require:::.envPkgDepName, saved, envir = pe))
  suppressWarnings(rm(list = Require:::.envPkgDepName, envir = pe))
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir(), R_AVAILABLE_PACKAGES_CACHE_CONTROL_MAX_AGE = NA)
  withr::local_options(Require.offlineMode = FALSE, Require.verbose = -2)
  local_mocked_bindings(
    available.packagesWithCallingHandlers = function(repo, type, ...) {
      m <- cbind(Package = c("aaaR7", "bbbR7"), Version = "1.0", Repository = paste0(repo, "/src/contrib"))
      rownames(m) <- m[, "Package"]
      m
    }, .package = "Require")
  out <- available.packagesCached(repos = c(CRAN = "https://one-r7.example.org"), purge = FALSE, type = "source")
  expect_identical(out$Package, c("aaaR7", "bbbR7"))
  expect_true(is.environment(Require:::pkgDepEnv()))
})

test_that("dlArchiveVersionsAvailable gives nothing for a repository that has no archive index, or a broken one", {
  withr::local_options(Require.offlineMode = FALSE, Require.offlineModeSetAutomatically = NULL,
                       Require.checkInternet = FALSE)
  repoDir <- withr::local_tempdir()
  dir.create(file.path(repoDir, "src", "contrib", "Meta"), recursive = TRUE)
  repo <- paste0("file://", normalizePath(repoDir, winslash = "/"))
  withr::defer(suppressWarnings(rm(list = Require:::archiveFile(repo), envir = Require:::pkgDepEnv())))

  ## no archive.rds, as on r-universe: url() warns "cannot open ..." and the internet is there
  forced <- NULL
  local_mocked_bindings(internetExists = function(verbose, force = FALSE) {
    forced <<- force
    TRUE
  }, .package = "Require")
  expect_no_warning(out <- dlArchiveVersionsAvailable(c("aaaR7", "bbbR7"), repos = repo, verbose = -2))
  expect_named(out, c("aaaR7", "bbbR7"))
  expect_null(out$aaaR7)
  expect_false(getOption("Require.offlineMode"))
  ## the internet is looked for this once; the user's Require.checkInternet = FALSE was set to TRUE, for good
  expect_true(forced)
  expect_false(getOption("Require.checkInternet"))
  expect_false(exists(Require:::archiveFile(repo), envir = Require:::pkgDepEnv(), inherits = FALSE))

  ## the same warning, and the internet is not there: offline mode is set
  local_mocked_bindings(internetExists = function(...) FALSE, .package = "Require")
  expect_message(out <- dlArchiveVersionsAvailable("aaaR7", repos = repo, verbose = 1),
                 "Internet appears to be unavailable")
  expect_null(out$aaaR7)
  expect_true(getOption("Require.offlineMode"))

  ## an archive.rds that is not an R object: readRDS() stops, and that is caught too
  withr::local_options(Require.offlineMode = FALSE, Require.offlineModeSetAutomatically = NULL)
  writeLines("not an rds file", file.path(repoDir, "src", "contrib", "Meta", "archive.rds"))
  expect_no_error(out <- dlArchiveVersionsAvailable("aaaR7", repos = repo, verbose = -2))
  expect_null(out$aaaR7)
  expect_false(getOption("Require.offlineMode"))
})

# ---------------------------------------------------------------------------
# small helpers in Require-helpers.R
# ---------------------------------------------------------------------------
test_that("DESCRIPTIONFileOtherV takes the last value when a field is there more than once", {
  f <- withr::local_tempfile()
  writeLines(c("Package: a", "RemoteSha: abc", "RemoteSha: def"), f)
  expect_identical(DESCRIPTIONFileOtherV(f), "def")
  expect_identical(DESCRIPTIONFileOtherV(f, other = "Package"), "a")
  expect_identical(DESCRIPTIONFileOtherV(f, other = "RemoteRef"), NA)
})

test_that("toPkgDT(deepCopy = TRUE) gives a data.table that does not share the vector passed", {
  pkgs <- c("a (>= 1.0)", "acct/b@main")
  out <- Require:::toPkgDT(pkgs, deepCopy = TRUE)
  expect_identical(out$Package, c("a", "b"))
  expect_identical(out$packageFullName, pkgs)
  data.table::set(out, 1L, "packageFullName", "changed")
  expect_identical(pkgs[1], "a (>= 1.0)")
})

test_that("rpackageFolder gives NULL for no path, and adds the R version in an interactive session", {
  expect_null(Require:::rpackageFolder(NULL))
  expect_null(Require:::rpackageFolder(FALSE))
  d <- withr::local_tempdir()
  expect_identical(Require:::rpackageFolder(d, exact = TRUE), d)
  withr::local_envvar(R_LIBS_SITE = "")
  local_mocked_bindings(isInteractive = function() FALSE, .package = "Require")
  expect_identical(Require:::rpackageFolder(d), d)
  local_mocked_bindings(isInteractive = function() TRUE, .package = "Require")
  inter <- Require:::rpackageFolder(d)
  expect_identical(inter, file.path(d, Require:::versionMajorMinor()))
  ## not added twice
  expect_identical(Require:::rpackageFolder(inter), inter)
})

test_that("on Windows and macOS a file is binary when the repository is a binary one", {
  local_mocked_bindings(isWindows = function() TRUE, isMacOS = function() FALSE, .package = "Require")
  expect_true(Require:::isBinaryCRANRepo("https://cran.r-project.org/bin/windows/contrib/4.4"))
  expect_false(Require:::isBinaryCRANRepo("https://cran.r-project.org"))
  ## a tar.gz is not a Windows binary, unless it is from a binary repository
  expect_false(Require:::isBinary("aaa_1.0.tar.gz", repos = "https://cran.r-project.org"))
  expect_true(Require:::isBinary("aaa_1.0.tar.gz", repos = "https://cran.r-project.org/bin/windows/contrib/4.4"))
  expect_true(Require:::isBinary("aaa_1.0.zip", repos = "https://cran.r-project.org"))
  expect_true(Require:::isBinary("aaa_1.0.zip", needRepoCheck = FALSE))
})

test_that("internetExists is FALSE in offline mode, without looking", {
  withr::local_options(Require.offlineMode = TRUE, Require.checkInternet = TRUE)
  local_mocked_bindings(urlExists = function(...) stop("must not look"), .package = "Require")
  expect_false(internetExists())
  expect_false(internetExists(force = TRUE))
})

test_that("urlExists tries a url that cannot be read five times, then says FALSE", {
  f <- withr::local_tempfile()
  writeLines("hello", f)
  expect_true(Require:::urlExists(paste0("file://", normalizePath(f, winslash = "/"))))

  slept <- 0
  local_mocked_bindings(Sys.sleep = function(time) slept <<- slept + 1, .package = "base")
  expect_false(Require:::urlExists(paste0("file://", normalizePath(f, winslash = "/"), "_notThere")))
  expect_identical(slept, 5)
})

test_that("getSHAFromGitHubDBFilename has no file when there is no Require cache folder", {
  local_mocked_bindings(.requirePkgInfoDir = function(...) NULL, .package = "Require")
  expect_identical(Require:::getSHAFromGitHubDBFilename(), character())
  local_mocked_bindings(.requirePkgInfoDir = function(...) "", .package = "Require")
  expect_identical(Require:::getSHAFromGitHubDBFilename(), character())
})

test_that("gitcredsToken gives the stored password as a token, and NULL when there is no credential store", {
  skip_if_not_installed("gitcreds")
  local_mocked_bindings(gitcreds_get = function(...) list(username = "PersonalAccessToken", password = "ghp_abc"),
                        .package = "gitcreds")
  expect_identical(Require:::gitcredsToken(), "token ghp_abc")
  local_mocked_bindings(gitcreds_get = function(...) stop("Could not find any credentials"), .package = "gitcreds")
  expect_null(Require:::gitcredsToken())
})

test_that("masterMainHEAD turns a master or main url into HEAD when HEAD is what is needed", {
  f <- Require:::masterMainHEAD
  ## HEAD is the default branch whatever its name, so there is no second branch to try
  expect_identical(f("https://raw.githubusercontent.com/acct/repo/master/DESCRIPTION", need = "HEAD"),
                   "https://raw.githubusercontent.com/acct/repo/HEAD/DESCRIPTION")
  expect_identical(f("https://raw.githubusercontent.com/acct/repo/master/DESCRIPTION", need = "main"),
                   c("https://raw.githubusercontent.com/acct/repo/master/DESCRIPTION",
                     "https://raw.githubusercontent.com/acct/repo/main/DESCRIPTION"))
  ## any other branch is left alone
  expect_identical(f("https://raw.githubusercontent.com/acct/repo/dev/DESCRIPTION", need = "HEAD"),
                   "https://raw.githubusercontent.com/acct/repo/dev/DESCRIPTION")
})

# ---------------------------------------------------------------------------
# useLoadedIfSufficient
# ---------------------------------------------------------------------------
test_that("useLoadedIfSufficient uses a loaded package only when its version meets what is asked for", {
  f <- Require:::useLoadedIfSufficient
  ## nothing to look at
  empty <- toPkgDTFull(character())
  expect_identical(f(empty), empty)
  noCol <- Require:::toPkgDT("data.table")
  expect_identical(names(f(noCol)), c("Package", "packageFullName"))

  dtVer <- as.character(getNamespaceVersion("data.table"))
  dtLib <- dirname(system.file(package = "data.table"))
  pkgDT <- toPkgDTFull(c("data.table (>= 0.0.1)", "data.table (>= 999.0.0)"))
  data.table::set(pkgDT, NULL, "needInstall", Require:::.txtInstall)
  msgs <- capture_messages(out <- f(pkgDT, libPaths = dtLib, standAlone = TRUE, verbose = 2))
  ## the loaded version meets the first, and is too old for the second
  expect_identical(out$needInstall, c(Require:::.txtDontInstall, Require:::.txtInstall))
  expect_identical(out$loadedSufficient, c(TRUE, FALSE))
  expect_identical(out$Version[1], dtVer)
  expect_match(paste(msgs, collapse = ""), paste0("data.table ", dtVer, " satisfies >= 0.0.1"), fixed = TRUE)
})

test_that("useLoadedIfSufficient does not use a loaded package whose files are gone", {
  f <- Require:::useLoadedIfSufficient
  lib <- fakeLib7(c(data.table = "0.0.1"))
  pkgDT <- toPkgDTFull("data.table")
  data.table::set(pkgDT, NULL, "needInstall", Require:::.txtInstall)
  ## system.file() gives "" for a namespace that is loaded but no longer on disk
  out <- with_mocked_bindings(f(data.table::copy(pkgDT), libPaths = lib, standAlone = TRUE, verbose = -2),
                              system.file = function(...) "", .package = "base")
  ## ... but it is in the library asked about, so the loaded one is used, and no LibPath is made up
  expect_identical(out$needInstall, Require:::.txtDontInstall)
  expect_true(out$loadedSufficient)
  expect_true(is.null(out[["LibPath"]]) || is.na(out$LibPath))

  ## not in the library either: it has to be installed
  emptyLib <- withr::local_tempdir()
  out <- with_mocked_bindings(f(data.table::copy(pkgDT), libPaths = emptyLib, standAlone = TRUE, verbose = -2),
                              system.file = function(...) "", .package = "base")
  expect_identical(out$needInstall, Require:::.txtInstall)
  expect_false(out$loadedSufficient)
})

# ---------------------------------------------------------------------------
# GitHub downloads, with the network mocked
# ---------------------------------------------------------------------------
test_that("dlGitHubFile asks for the commit when the table has one, and takes no subfolder when none is recorded", {
  localNoGitHubAccess7()
  sha <- strrep("d", 40)
  seen <- new.env()
  local_mocked_bindings(
    download.file = fakeDownloadFile7(seen = seen, stats::setNames(
      list(fakeDESCRIPTION7("pkgA", "1.2.3"), fakeDESCRIPTION7("pkgB", "0.1.0")),
      c(paste0("acct/pkgA/", sha, "/DESCRIPTION"), "acct/pkgB/dev/DESCRIPTION"))),
    .package = "Require")

  pkgDT <- Require:::parseGitHub("acct/pkgA@dev")
  data.table::set(pkgDT, NULL, "shas", sha)
  out <- Require:::dlGitHubFile(pkgDT)
  expect_identical(out$Branch, sha)
  expect_identical(basename(out$DESCFile), paste0("acct_pkgA_", sha, "_DESCRIPTION"))
  expect_identical(Require:::DESCRIPTIONFileVersionV(out$DESCFile), "1.2.3")
  expect_match(seen$urls, paste0("raw.githubusercontent.com/acct/pkgA/", sha, "/DESCRIPTION"), fixed = TRUE)

  ## a parsed table that has lost its hasSubFolder column
  pkgDT <- Require:::parseGitHub("acct/pkgB@dev")
  data.table::set(pkgDT, NULL, "hasSubFolder", NULL)
  out <- Require:::dlGitHubFile(pkgDT)
  expect_false(out$hasSubFolder)
  expect_identical(basename(out$DESCFile), "acct_pkgB_dev_DESCRIPTION")
  expect_identical(Require:::DESCRIPTIONFileVersionV(out$DESCFile), "0.1.0")
})

test_that("downloadRepo returns the error, and makes no folder, when the download stops", {
  localNoGitHubAccess7()
  dest <- withr::local_tempdir()
  local_mocked_bindings(.downloadFileMasterMainAuth = function(...) stop("Timeout was reached"), .package = "Require")
  out <- Require:::downloadRepo("acct/repoA@dev", destDir = dest)
  expect_s3_class(out, "try-error")
  expect_match(out, "Timeout was reached")
  expect_false(dir.exists(file.path(dest, "repoA")))
})

test_that("getSHAfromGitHub takes main when no branch is given", {
  localNoGitHubAccess7()
  shaMain <- strrep("a", 40)
  local_mocked_bindings(
    download.file = fakeDownloadFile7(list(
      "repos/acct/repo/git/refs" = fakeGitRefs7(c(main = shaMain, development = strrep("b", 40))))),
    .package = "Require")
  ## this stopped with 'argument "br" is missing, with no default'
  expect_identical(Require:::getSHAfromGitHub("acct", "repo"), shaMain)
})

test_that("getSHAfromGitHub looks on the next page of refs when the first has neither main nor master", {
  localNoGitHubAccess7()
  shaMain <- strrep("a", 40)
  seen <- new.env()
  local_mocked_bindings(
    download.file = fakeDownloadFile7(seen = seen, list(
      "git/refs\\?per_page=100&page=1$" = fakeGitRefs7(c(aBranch = strrep("b", 40), bBranch = strrep("c", 40))),
      "git/refs\\?per_page=100&page=2$" = fakeGitRefs7(c(main = shaMain, zBranch = strrep("e", 40))))),
    .package = "Require")
  expect_identical(Require:::getSHAfromGitHub("acct", "repo", "main"), shaMain)
  expect_identical(sub("^.+page=", "", seen$urls), c("1", "2"))
})

test_that("getSHAfromGitHub reads a list of refs that came down on several lines", {
  localNoGitHubAccess7()
  shaMain <- strrep("a", 40)
  ## a fresh saved list (under 60 seconds old) is read, not downloaded again
  tf <- file.path(Require:::RequireGitHubCacheDir(), "listOfRepos_acct@repo")
  dir.create(dirname(tf), recursive = TRUE, showWarnings = FALSE)
  refs <- fakeGitRefs7(c(main = shaMain, development = strrep("b", 40)))
  writeLines(strsplit(refs, "(?<=,)", perl = TRUE)[[1]], tf)
  expect_gt(length(readLines(tf)), 1)
  local_mocked_bindings(download.file = function(...) stop("should not download"), .package = "Require")
  expect_identical(Require:::getSHAfromGitHub("acct", "repo", "main"), shaMain)
})

test_that("getSHAfromGitHub stops when the refs cannot be downloaded, and goes offline when they cannot be read", {
  localNoGitHubAccess7()
  local_mocked_bindings(download.file = fakeDownloadFile7(list()), .package = "Require")
  ## nothing came down: the repository may be private, or misspelled
  expect_error(Require:::getSHAfromGitHub("acct", "gone", "dev"), Require:::.txtGitHubMissingToken, fixed = TRUE)
  expect_error(Require:::offerGitHubSuggestions("acct", "gone"), Require:::.txtGitHubMissingToken, fixed = TRUE)

  ## the saved list of refs cannot be opened: "cannot open the connection" is taken as no internet
  tf <- file.path(Require:::RequireGitHubCacheDir(), "listOfRepos_acct@repo")
  dir.create(tf, recursive = TRUE) # readLines() on a folder fails as on an unreadable file
  local_mocked_bindings(internetExists = function(...) FALSE, .package = "Require")
  out <- Require:::getSHAfromGitHub("acct", "repo", "dev", verbose = -2)
  expect_s3_class(out, "try-error")
  expect_match(out, "cannot open the connection")
  expect_true(getOption("Require.offlineMode"))
  expect_true(getOption("Require.offlineModeSetAutomatically"))
})

test_that(".downloadFileMasterMainAuth without a token takes a warning from the download as a sign of no internet", {
  localNoGitHubAccess7()
  d <- withr::local_tempdir()
  local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      warning("URL '", url, "': Timeout of 60 seconds was reached")
      cat(fakeDESCRIPTION7("pkgA", "1.0.0"), file = destfile)
      0L
    },
    internetExists = function(...) FALSE,
    .package = "Require")
  expect_no_warning(
    out <- Require:::.downloadFileMasterMainAuth("https://raw.githubusercontent.com/acct/pkgA/dev/DESCRIPTION",
                                                 destfile = file.path(d, "DESCRIPTION"), verbose = -2))
  expect_true(file.exists(file.path(d, "DESCRIPTION")))
  expect_true(getOption("Require.offlineMode"))
})

test_that(".downloadFileMasterMainAuth with a token retries a failed request, then returns its error", {
  skip_if_not_installed("curl")
  skip_if_not_installed("gitcreds")
  localNoGitHubAccess7()
  d <- withr::local_tempdir()
  asked <- character()
  local_mocked_bindings(
    getGitCredsToken = function() "token abc",
    curlGETauth = function(url, ...) {
      asked <<- c(asked, url)
      stop("Timeout was reached")
    },
    .package = "Require")
  url <- "https://raw.githubusercontent.com/acct/pkgA/dev/DESCRIPTION"
  ## it stopped with "is.response(x) is not TRUE" from reading the content of the try-error, on the first failure
  out <- Require:::.downloadFileMasterMainAuth(url, destfile = file.path(d, "DESCRIPTION"), verbose = -2)
  expect_s3_class(out[[1]], "try-error")
  expect_match(out[[1]], "Timeout was reached")
  expect_identical(asked, rep(url, 4)) # 2 tries, twice
  expect_false(file.exists(file.path(d, "DESCRIPTION")))
})

test_that(".downloadFileMasterMainAuthWithHandlers goes offline when neither the url nor anything else can be reached", {
  localNoGitHubAccess7()
  asked <- character()
  local_mocked_bindings(
    .downloadFileMasterMainAuth = function(...) stop("cannot open URL"),
    urlExists = function(url) {
      asked <<- c(asked, url)
      FALSE
    },
    internetExists = function(...) FALSE,
    .package = "Require")
  d <- withr::local_tempdir()
  url <- "https://raw.githubusercontent.com/acct/pkgA/dev/DESCRIPTION"
  ## with no file there is nothing to use, so it stops as for a repository that does not exist
  capture.output(type = "message", # try() prints the error it caught
    expect_error(
      Require:::.downloadFileMasterMainAuthWithHandlers("acct", "pkgA", "dev", "acct/pkgA@dev", "DESCRIPTION",
                                                        url, file.path(d, "DESCRIPTION"), verbose = -2),
      "does not seem to exist: \nacct/pkgA@dev"))
  ## the url itself, then one that is always there
  expect_identical(asked, c(url, "https://www.google.com"))
  expect_true(getOption("Require.offlineMode"))
})

# ---------------------------------------------------------------------------
# installedVers / browserDeveloper / detachAll
# ---------------------------------------------------------------------------
test_that("browserDeveloper stops with its message, and only prints it for the developer", {
  si <- Require:::SysInfo
  si[["user"]] <- "someoneElse"
  local_mocked_bindings(SysInfo = si, .package = "Require")
  expect_error(Require:::browserDeveloper("Error 999"), "^Error 999$")
  ## a table with no Package column cannot be joined to what is installed
  expect_error(Require:::installedVers(data.table::data.table(x = 1), libPaths = .libPaths()), "^Error 123$")

  si[["user"]] <- "emcintir"
  local_mocked_bindings(SysInfo = si, .package = "Require")
  expect_output(expect_identical(Require:::browserDeveloper("Error 999"), "Error 999"), "Error 999")
})

test_that("detachAll(doSort = FALSE) unloads in the order given, and codes a failed unload as 1", {
  try(unloadNamespace("stats4"), silent = TRUE)
  skip_if(isNamespaceLoaded("stats4"))
  loadNamespace("stats4")
  withr::defer(try(unloadNamespace("stats4"), silent = TRUE))
  local_mocked_bindings(
    pkgDep = function(...) list(),
    pkgDepTopoSortMemoise = function(packages, reverse = FALSE, ...) {
      if (isTRUE(reverse)) character() else stop("doSort = FALSE must not sort")
    }, .package = "Require")

  ## unloadNamespace() stops when another loaded package imports the one named
  out <- with_mocked_bindings(
    Require:::detachAll("stats4", doSort = FALSE, verbose = -2),
    unloadNamespace = function(ns) stop("package 'stats4' is required by 'somethingR7' so will not be detached"),
    .package = "base")
  expect_identical(out[["stats4"]], 1)
  expect_true(isNamespaceLoaded("stats4"))

  out <- Require:::detachAll("stats4", doSort = FALSE, verbose = -2)
  expect_identical(out[["stats4"]], 2)
  expect_false(isNamespaceLoaded("stats4"))
})

# ---------------------------------------------------------------------------
# doLoads
# ---------------------------------------------------------------------------
## One row for doLoads(): a package that is taken as installed at a version that is OK.
loadsDT7 <- function(pkg, ...) {
  data.table::data.table(Package = pkg, packageFullName = pkg, loadOrder = seq_along(pkg),
                         installedVersionOK = TRUE, installResult = NA_character_, installed = TRUE, ...)
}
## stats4 loaded but not attached, and put back that way
localStats4Loaded7 <- function(envir = parent.frame()) {
  wasAttached <- "package:stats4" %in% search()
  wasLoaded <- isNamespaceLoaded("stats4")
  if (wasAttached) detach("package:stats4")
  loadNamespace("stats4")
  withr::defer({
    if ("package:stats4" %in% search() && !wasAttached) detach("package:stats4")
    if (!"package:stats4" %in% search() && wasAttached) attachNamespace("stats4")
    if (!wasLoaded) try(unloadNamespace("stats4"), silent = TRUE)
  }, envir = envir)
}

test_that("doLoads attaches only the packages named when `require` is a character vector", {
  localStats4Loaded7()
  pkgDT <- loadsDT7(c("stats4", "notInstalledR7"))
  out <- Require:::doLoads("stats4", pkgDT, libPaths = .Library, verbose = -2)
  expect_identical(out, c(stats4 = TRUE))
  expect_true("package:stats4" %in% search())
})

test_that("doLoads(require = FALSE) loads nothing, also for a table with no load order", {
  pkgDT <- loadsDT7(c("stats4", "notInstalledR7"))
  data.table::set(pkgDT, NULL, "loadOrder", NULL)
  expect_identical(Require:::doLoads(FALSE, pkgDT, libPaths = .Library, verbose = -2),
                   c(stats4 = FALSE, notInstalledR7 = FALSE))
  expect_false("package:stats4" %in% search())
})

test_that("doLoads attaches a loaded package that is not in the libraries asked about", {
  localStats4Loaded7()
  emptyLib <- withr::local_tempdir()

  ## flagged as loaded at a version that will do: require() is not pointed at the library
  pkgDT <- loadsDT7("stats4", loadedSufficient = TRUE)
  expect_no_warning(out <- Require:::doLoads(TRUE, pkgDT, libPaths = emptyLib, verbose = -2))
  expect_identical(out, c(stats4 = TRUE))
  expect_true("package:stats4" %in% search())
  detach("package:stats4")

  ## require() gives FALSE for a loaded package it cannot replace with the copy in the library
  ## ("cannot be unloaded: ... is imported by ..."); the loaded one is attached instead
  requireFails <- function(...) invisible(FALSE)
  expect_no_warning(
    out <- with_mocked_bindings(Require:::doLoads(TRUE, loadsDT7("stats4"), libPaths = emptyLib, verbose = -2),
                                require = requireFails, .package = "base"))
  expect_identical(out, c(stats4 = TRUE))
  expect_true("package:stats4" %in% search())
  detach("package:stats4")

  ## ... and when it cannot be attached either (its .onAttach stops): FALSE, with a warning
  expect_warning(
    out <- with_mocked_bindings(
      Require:::doLoads(TRUE, loadsDT7("stats4"), libPaths = emptyLib, verbose = -2),
      require = requireFails,
      attachNamespace = function(...) stop(".onAttach failed in attachNamespace() for 'stats4'"),
      .package = "base"),
    "require\\(\"stats4\"\\) returned FALSE -- package will not be attached")
  expect_identical(out, c(stats4 = FALSE))
  expect_false("package:stats4" %in% search())
})

test_that("doLoads warns, with require()'s own warning, about a package that is not there", {
  emptyLib <- withr::local_tempdir()
  expect_warning(
    out <- suppressMessages(Require:::doLoads(TRUE, loadsDT7("notInstalledR7"), libPaths = emptyLib, verbose = 1)),
    "require\\(\"notInstalledR7\"\\) returned FALSE -- package will not be attached \\(.*no package called.*notInstalledR7.*\\)\n  Searched in: ")
  expect_identical(out, c(notInstalledR7 = FALSE))
  ## require() is quiet when Require is, so there is no reason to give
  expect_warning(Require:::doLoads(TRUE, loadsDT7("notInstalledR7"), libPaths = emptyLib, verbose = -2),
                 "returned FALSE -- package will not be attached\n  Searched in: ")
})

# ---------------------------------------------------------------------------
# Require() and the helpers it calls before and after installing
# ---------------------------------------------------------------------------
test_that("Require says which packages pak left out and are not installed either", {
  lib <- fakeLib7(c(aaaR7 = "1.0.0"))
  withr::local_options(Require.cloneFrom = FALSE, Require.offlineMode = FALSE)
  local_mocked_bindings(pakDepsToPkgDT = function(packages, ...) toPkgDTFull(character()), .package = "Require")
  msgs <- capture_messages(
    out <- Require(c("goneR7", "aaaR7 (>= 2.0.0)"), require = FALSE, libPaths = lib, standAlone = TRUE,
                   verbose = 1))
  expect_match(paste(msgs, collapse = ""),
               "absent from dep tree and not loadable \\(not installed or constraint not satisfied\\): goneR7, aaaR7")
  expect_identical(unname(out), c(FALSE, FALSE))
})

test_that("Require(pkgs) takes the packages from a list held in a variable", {
  e <- new.env()
  e$pkgs <- list("aaaR7", "acct/bbbR7@dev", "cccR7 (>= 1.0)")
  ## it took the name of the variable as the package
  expect_identical(Require:::substitutePackages(quote(pkgs), envir = e),
                   c("aaaR7", "acct/bbbR7@dev", "cccR7 (>= 1.0)"))
  lib <- fakeLib7(c(aaaR7 = "1.0.0"))
  pkgs <- list("aaaR7", "bbbR7")
  out <- Require(pkgs, install = FALSE, require = FALSE, libPaths = lib, standAlone = TRUE, verbose = -2)
  expect_identical(out, c(aaaR7 = FALSE, bbbR7 = FALSE))
})

test_that("a package pinned to a commit, but with no DESCRIPTION in the library, is left as it is", {
  lib <- withr::local_tempdir()
  pkgDT <- toPkgDTFull("acct/ghR7@abcdef1")
  data.table::set(pkgDT, NULL, c("installedVersionOK", "isPkgInstalled"), list(TRUE, TRUE))
  out <- Require:::installedShaDiffersFromPin(data.table::copy(pkgDT), lib)
  expect_true(out$installedVersionOK)

  ## with one, installed from another commit: it is not OK
  dir.create(file.path(lib, "ghR7"))
  writeLines(c("Package: ghR7", "Version: 1.0.0", paste0("RemoteSha: ", strrep("9", 40))),
             file.path(lib, "ghR7", "DESCRIPTION"))
  out <- Require:::installedShaDiffersFromPin(data.table::copy(pkgDT), lib)
  expect_false(out$installedVersionOK)
})

test_that("whichToInstall takes a (HEAD) package as a GitHub one when the table does not say where it is from", {
  pkgDT <- toPkgDTFull(c("aaaR7 (HEAD)", "bbbR7"))
  data.table::set(pkgDT, NULL, "Version", c("1.0.0", "1.0.0"))
  data.table::set(pkgDT, NULL, "VersionOnRepos", c("1.0.0", "1.0.0"))
  data.table::set(pkgDT, NULL, "repoLocation", NULL)
  out <- Require:::whichToInstall(pkgDT, install = TRUE, verbose = -2, libPaths = withr::local_tempdir())
  ## so the version on the repositories does not settle it: it is installed
  expect_identical(out$needInstall, c(Require:::.txtInstall, Require:::.txtDontInstall))

  ## known to be from CRAN, and already at the version there: not installed
  pkgDT <- toPkgDTFull(c("aaaR7 (HEAD)", "bbbR7"))
  data.table::set(pkgDT, NULL, "Version", c("1.0.0", "1.0.0"))
  data.table::set(pkgDT, NULL, "VersionOnRepos", c("1.0.0", "1.0.0"))
  out <- Require:::whichToInstall(pkgDT, install = TRUE, verbose = -2, libPaths = withr::local_tempdir())
  expect_identical(out$needInstall, rep(Require:::.txtDontInstall, 2))
})

test_that("recordLoadOrder numbers each package once, in the order asked for", {
  out <- Require:::recordLoadOrder(c("bbbR7", "aaaR7", "bbbR7"), toPkgDTFull(c("aaaR7", "bbbR7", "cccR7")))
  expect_identical(out$loadOrder, c(1L, 2L, NA))
})

test_that("updatePackagesWithNames gives each package the name it was asked for under, HEAD ones aside", {
  f <- Require:::updatePackagesWithNames
  pkgDT <- toPkgDTFull(c("acct/repoR7@dev", "bbbR7"))
  out <- f(pkgDT, c(MyPkg = "acct/repoR7@dev", "bbbR7"))
  expect_identical(out$Package, c("MyPkg", "bbbR7"))

  ## every name is a (HEAD) spec: none is a package name
  pkgDT <- toPkgDTFull(c("aaaR7 (HEAD)", "bbbR7 (HEAD)"))
  out <- f(pkgDT, c("aaaR7 (HEAD)" = "aaaR7 (HEAD)", "bbbR7 (HEAD)" = "bbbR7 (HEAD)"))
  expect_identical(out$Package, c("aaaR7", "bbbR7"))
  expect_identical(out$hasHEAD, c(TRUE, TRUE))
})

test_that("of the same requirement from several parents, each one is kept until the versions are compared", {
  ## none of the parents has a version of its own
  pkgDT <- toPkgDTFull(c("aaaR7 (>=1.0)", "aaaR7 (>=2.0)", "bbbR7"))
  data.table::set(pkgDT, NULL, "parentPackage", c("p", "q", "r"))
  out <- Require:::confirmEqualsDontViolateInequalitiesThenTrim(pkgDT)
  expect_identical(out$packageFullName, c("aaaR7 (>=2.0)", "bbbR7"))

  ## one parent has: only what it asks for is kept
  pkgDT <- toPkgDTFull(c("aaaR7 (>=1.0)", "aaaR7 (>=2.0)", "bbbR7"))
  data.table::set(pkgDT, NULL, "parentPackage", c("p (>=1)", "q", NA))
  out <- Require:::confirmEqualsDontViolateInequalitiesThenTrim(pkgDT)
  expect_identical(out$packageFullName, c("aaaR7 (>=1.0)", "bbbR7"))
})

test_that(".pinSurvivorToMinimumAfterExactReject changes nothing when what was removed has no versions", {
  f <- Require:::.pinSurvivorToMinimumAfterExactReject
  pkgDT <- toPkgDTFull(c("aaaR7 (>=2.0)", "bbbR7"))
  before <- data.table::copy(pkgDT)
  expect_identical(f(pkgDT, data.table::data.table(Package = "aaaR7")), before)
  expect_identical(f(pkgDT, data.table::data.table()), before)
  ## a rejected `==` pins the `>=` that is left
  f(pkgDT, data.table::data.table(Package = "aaaR7", inequality = "=="))
  expect_identical(pkgDT$packageFullName, c("aaaR7 (== 2.0)", "bbbR7"))
})

test_that("trimRedundancies keeps a package asked for from CRAN and from GitHub, with no versions, as both", {
  expect_identical(trimRedundancies(c("aaaR7", "acct/aaaR7@dev", "bbbR7"))$packageFullName,
                   c("aaaR7", "acct/aaaR7@dev", "bbbR7"))
})

test_that("types() gives binary then source on Windows and macOS, source alone elsewhere", {
  ## types(2L) gave NULL
  local_mocked_bindings(isWindows = function() TRUE, isMacOS = function() FALSE, .package = "Require")
  expect_identical(Require:::types(2L), c("binary", "source"))
  expect_identical(Require:::types(), "binary")
  local_mocked_bindings(isWindows = function() FALSE, isMacOS = function() FALSE, .package = "Require")
  expect_identical(Require:::types(2L), "source")
})

test_that("isGitHub tells a GitHub tarball from its file name, by the commit in it", {
  expect_identical(
    Require:::isGitHub(filenames = c(paste0("/x/acct-repoR7-", strrep("a", 40), "_1.0.0.tar.gz"), "/x/aaaR7_1.0.0.tar.gz")),
    c(TRUE, FALSE))
})

test_that("parseMultiLinePackages gives no packages for a string of comments and blank lines", {
  expect_identical(Require:::parseMultiLinePackages("\n  # aaaR7\n\n   # bbbR7\n"), character(0))
  expect_identical(Require:::parseMultiLinePackages(c(x = "\n  aaaR7\n", "bbbR7")), c(x = "aaaR7", "bbbR7"))
})

test_that("needToRestartR marks Require's own dependencies as not installable in this session", {
  f <- Require:::needToRestartR
  mk <- function() {
    pkgDT <- toPkgDTFull(c("data.table", "Require", "aaaR7"))
    data.table::set(pkgDT, NULL, "needInstall", Require:::.txtInstall)
    pkgDT
  }
  ## pak installs in another process, so Require itself can be updated: after
  ## a restart. A leftover Require.installPackagesSys = 0 no longer changes that
  ## (issue #204: the option is gone).
  withr::local_options(Require.installPackagesSys = 0)
  out <- f(mk())
  expect_identical(out$installResult, c(rep("Need to restart R", 2), NA))
  expect_identical(out$installed, c(TRUE, TRUE, NA))
  expect_false("Require.installPackagesSys" %in% names(RequireOptions()))
})

test_that("getVersionOnRepos replaces the repository columns a table already has", {
  ap <- data.table::data.table(Package = c("aaaR7", "bbbR7"), Repository = "https://cloud.r-project.org/src/contrib",
                               Version = c("1.2.3", "0.1.0"), Archs = NA, Depends = NA,
                               Imports = NA, Suggests = NA, LinkingTo = NA)
  local_mocked_bindings(available.packagesCached = function(...) data.table::copy(ap), .package = "Require")
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  pkgDT <- toPkgDTFull(c("aaaR7", "bbbR7"))
  data.table::set(pkgDT, NULL, "Repository", "https://stale.example.org/src/contrib")
  data.table::set(pkgDT, NULL, "VersionOnRepos", c("0.0.1", "0.0.1"))
  out <- Require:::getVersionOnRepos(pkgDT, repos = "https://cloud.r-project.org", purge = FALSE)
  data.table::setkeyv(out, "Package")
  expect_identical(out$Repository, rep("https://cloud.r-project.org/src/contrib", 2))
  expect_identical(out$VersionOnRepos, c("1.2.3", "0.1.0"))
  expect_false(any(startsWith(names(out), "i.")))
})

test_that("getVersionOnReposLocal takes the version of a GitHub package from a file in Require's cache, a binary first", {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  withr::local_options(repos = c(CRAN = "https://cloud.r-project.org"))
  local_mocked_bindings(isWindows = function() FALSE, isMacOS = function() FALSE, .package = "Require")
  d <- Require:::.requirePkgInfoDir(create = TRUE)
  file.create(file.path(d, c("ghR7-dev_1.1.0.tar.gz", "ghR7-dev_1.2.0_R_x86_64-pc-linux-gnu.tar.gz",
                             "srcR7-dev_0.3.0.tar.gz", "srcR7-dev_0.3.0.zip")))
  pkgDT <- toPkgDTFull(c("acct/ghR7@dev", "acct/srcR7@dev", "acct/noneR7@dev", "cranR7"))
  data.table::set(pkgDT, NULL, "VersionOnRepos", c(NA, NA, NA, "1.0"))
  out <- Require:::getVersionOnReposLocal(pkgDT)
  expect_identical(out$Package, c("ghR7", "srcR7", "noneR7", "cranR7"))
  expect_identical(out$localFile, c("ghR7-dev_1.2.0_R_x86_64-pc-linux-gnu.tar.gz", "srcR7-dev_0.3.0.tar.gz", "", NA))
  expect_identical(out$VersionOnRepos, c("1.2.0", "0.3.0", NA, "1.0"))
  expect_identical(out$haveLocal, c(Require:::.txtLocal, Require:::.txtLocal, NA, NA))
})

# ---------------------------------------------------------------------------
# snapshots and updatePackages
# ---------------------------------------------------------------------------
## A library with a CRAN package, a GitHub package on a branch and one installed from a commit
ghLib7 <- function(envir = parent.frame()) {
  gh <- function(repo, ref, sha) c(GithubRepo = repo, GithubUsername = "acct", GithubRef = ref, GithubSHA1 = sha)
  fakeLib7(c(aaaR7 = "1.0.0", ghR7 = "0.5.0", shaR7 = "0.6.0"),
           extra = list(ghR7 = gh("ghR7", "dev", strrep("a", 40)), shaR7 = gh("shaR7", strrep("b", 40), strrep("b", 40))),
           envir = envir)
}

test_that("pkgSnapshot2(exact = FALSE) gives minimum versions, and branches rather than commits", {
  lib <- ghLib7()
  expect_identical(pkgSnapshot2(libPaths = lib, standAlone = TRUE, exact = FALSE),
                   c("aaaR7 (>=1.0.0)", "acct/ghR7@dev", paste0("acct/shaR7@", strrep("b", 40))))
  expect_identical(pkgSnapshot2(libPaths = lib, standAlone = TRUE),
                   c("aaaR7 (==1.0.0)", paste0("acct/ghR7@", strrep("a", 40)), paste0("acct/shaR7@", strrep("b", 40))))
})

test_that("updatePackages asks before moving a package installed from a commit on to a branch", {
  lib <- ghLib7()
  asked <- NULL
  local_mocked_bindings(Install = function(packages, ...) asked <<- packages, .package = "Require")
  sha <- paste0("acct/shaR7@", strrep("b", 40))
  upd <- function(answer, inter = TRUE) {
    asked <<- NULL
    local_mocked_bindings(isInteractive = function() inter, .package = "Require")
    capture_messages(with_mocked_bindings(
      updatePackages(libPaths = lib, verbose = -2),
      readline = function(prompt = "") if (inter) answer else stop("not asked in a script"),
      .package = "base"))
  }

  ## yes: the commit is dropped, so the newest of the repository is taken
  msgs <- upd("Y")
  expect_match(msgs, "installed with an exact hash from github", all = FALSE)
  expect_match(msgs, sha, fixed = TRUE, all = FALSE)
  expect_true("acct/shaR7 (HEAD)" %in% asked)
  expect_true(all(c("aaaR7 (HEAD)", "acct/ghR7@dev (HEAD)") %in% asked))

  ## no: it is left out of the update; so it is in a script, where nobody can be asked
  for (inter in c(TRUE, FALSE)) {
    msgs <- upd("n", inter)
    expect_match(msgs, "Not updating these packages", all = FALSE)
    expect_false(any(grepl("shaR7", asked)))
    expect_true(all(c("aaaR7 (HEAD)", "acct/ghR7@dev (HEAD)") %in% asked))
  }
})

test_that("doPkgSnapshot installs what the snapshot file lists, from its repositories, under its package names", {
  d <- withr::local_tempdir()
  snap <- file.path(d, "snap.txt")
  data.table::fwrite(data.table::data.table(
    Package = c("aaaR7", "MyPkgR7", "stats"), Version = c("1.0.0", "0.5.0", "4.4.0"),
    Repository = c("https://cloud.r-project.org", "https://extra.example.org", "CRAN"),
    packageFullName = c("aaaR7 (==1.0.0)", paste0("acct/repoR7@", strrep("a", 40)), "stats (==4.4.0)")), snap)
  withr::local_options(Require.packageVersionFile = snap,
                       repos = c(CRAN = "https://cloud.r-project.org"))
  got <- NULL
  local_mocked_bindings(
    dealWithSnapshotViolations = function(pkgSnapshotObj, ...) pkgSnapshotObj,
    Require = function(packages, ...) {
      got <<- c(list(packages = packages), list(...))
      "installed"
    }, .package = "Require")
  withr::defer(suppressWarnings(rm(list = intersect(c("pakPinnedInstall", "pakPinnedClosed"), ls(Require:::pakEnv())),
                                   envir = Require:::pakEnv())))

  ## TRUE means the file named in the option
  f <- function(pvf, ...) Require:::doPkgSnapshot(pvf, purge = FALSE, libPaths = d, install_githubArgs = list(),
                                                  install.packagesArgs = list(), verbose = -2,
                                                  returnDetails = FALSE, ...)
  expect_identical(f(TRUE), "installed")
  ## base packages are not installed; a package whose name is not its repository's is named
  expect_identical(got$packages, c("aaaR7 (==1.0.0)", MyPkgR7 = paste0("acct/repoR7@", strrep("a", 40))))
  ## the snapshot's repositories come first, each once
  expect_identical(unname(got$repos), c("https://cloud.r-project.org", "https://extra.example.org"))
  expect_false(got$require)
  expect_true(got$install)
  ## the pinned-install flags are only there during the install
  expect_false(any(c("pakPinnedInstall", "pakPinnedClosed") %in% ls(Require:::pakEnv())))

  expect_false(f(FALSE))
})

# ---------------------------------------------------------------------------
# cloning: clonablePackages / copyPackageFilesInner / replaceDirByRename / withCloneLock
# ---------------------------------------------------------------------------
test_that("clonablePackages takes nothing from a library that is being installed into, nor a broken package", {
  lib <- fakeLib7(c(okR7 = "1.0.0", badR7 = "1.0.0"))
  writeLines("not an rds file", file.path(lib, "badR7", "Meta", "package.rds"))
  capture.output(cp <- Require:::clonablePackages(lib, c("okR7", "badR7")))
  expect_identical(cp$Package, "okR7")

  dir.create(file.path(lib, "00LOCK"))
  expect_identical(NROW(Require:::clonablePackages(lib, c("okR7", "badR7"))), 0L)
})

test_that("copyPackageFilesInner copies a package folder, and skips one that is not there or is its own target", {
  from <- fakeLib7(c(okR7 = "1.0.0"))
  to <- withr::local_tempdir()
  out <- Require:::copyPackageFilesInner(c("okR7", "notThereR7"), fromLib = from, toLib = to, method = "copy")
  expect_identical(out, list(TRUE, FALSE))
  expect_true(file.exists(file.path(to, "okR7", "DESCRIPTION")))
  expect_false(dir.exists(file.path(to, "notThereR7")))
  ## into the library it is in: nothing to do
  expect_identical(Require:::copyPackageFilesInner("okR7", fromLib = from, toLib = from, method = "copy"), list(FALSE))
  expect_true(file.exists(file.path(from, "okR7", "DESCRIPTION")))
  expect_identical(dir(to, all.files = TRUE, no.. = TRUE), "okR7") # no lock or working folder left
})

test_that("replaceDirByRename leaves the folder that was there when a rename fails", {
  d <- withr::local_tempdir()
  mk <- function() {
    unlink(dir(d, full.names = TRUE), recursive = TRUE)
    dir.create(file.path(d, "new"))
    dir.create(file.path(d, "pkg"))
    writeLines("new", file.path(d, "new", "f"))
    writeLines("old", file.path(d, "pkg", "f"))
  }
  realRename <- base::file.rename
  ## e.g. a file in it is open on Windows: the folder cannot be moved aside
  mk()
  ok <- with_mocked_bindings(Require:::replaceDirByRename(file.path(d, "new"), file.path(d, "pkg")),
                             file.rename = function(from, to) FALSE, .package = "base")
  expect_false(ok)
  expect_identical(readLines(file.path(d, "pkg", "f")), "old")
  expect_identical(sort(dir(d)), c("new", "pkg"))

  ## it was moved aside, but the new one cannot be put in its place: the old one is put back
  mk()
  ok <- with_mocked_bindings(Require:::replaceDirByRename(file.path(d, "new"), file.path(d, "pkg")),
                             file.rename = function(from, to) if (basename(from) == "new") FALSE else realRename(from, to),
                             .package = "base")
  expect_false(ok)
  expect_identical(readLines(file.path(d, "pkg", "f")), "old")
  expect_identical(sort(dir(d)), c("new", "pkg"))

  mk()
  expect_true(Require:::replaceDirByRename(file.path(d, "new"), file.path(d, "pkg")))
  expect_identical(readLines(file.path(d, "pkg", "f")), "new")
  expect_identical(dir(d), "pkg")
})

test_that("withCloneLock takes over a lock folder that names no owner once it is old enough", {
  lib <- withr::local_tempdir()
  lock <- file.path(lib, "00LOCK-RequireClone")
  dir.create(lock)
  writeLines("not ours", file.path(lock, "someFile")) # (an empty folder is simply replaced)
  ## too new to be taken as abandoned: it waits, then gives up
  expect_error(Require:::withCloneLock(lib, function(refreshLock) "ran", wait = 0, noOwnerGrace = 3600),
               "Another process has been cloning into")
  expect_true(dir.exists(lock))
  expect_identical(Require:::withCloneLock(lib, function(refreshLock) "ran", wait = 5, noOwnerGrace = -1), "ran")
  expect_false(dir.exists(lock))
  expect_identical(dir(lib, all.files = TRUE, no.. = TRUE), character())
})

test_that("withCloneLock gives a lock back when another process took it while it was being removed", {
  lib <- withr::local_tempdir()
  lock <- file.path(lib, "00LOCK-RequireClone")
  dir.create(lock)
  writeLines("111 otherHostR7 1 1", file.path(lock, "owner"))
  realRename <- base::file.rename
  seenOwners <- character()
  ## between reading the owner and moving the lock aside, the lock becomes another process's
  rename <- function(from, to) {
    if (grepl("00LOCK-RequireCloneDead-", to)) {
      seenOwners <<- c(seenOwners, readLines(file.path(from, "owner")))
      if (length(seenOwners) == 1) writeLines("222 otherHostR7 2 2", file.path(from, "owner"))
    }
    realRename(from, to)
  }
  out <- with_mocked_bindings(
    Require:::withCloneLock(lib, function(refreshLock) "ran", wait = 5, staleOtherHost = -1),
    file.rename = rename, .package = "base")
  expect_identical(out, "ran")
  ## the second time round the lock was there again, with the new owner
  expect_identical(seenOwners, c("111 otherHostR7 1 1", "222 otherHostR7 2 2"))
  expect_identical(dir(lib, all.files = TRUE, no.. = TRUE), character())
})

# ---------------------------------------------------------------------------
# cloneCheck.R
# ---------------------------------------------------------------------------
test_that("a clone-check file that cannot be read is ignored", {
  lib <- withr::local_tempdir()
  bad <- file.path(lib, paste0(Require:::.txtCloneCheckFile, "_20260101000000_1_1"))
  writeLines(c("Package\tVersion", "aaaR7\t1.0.0"), bad) # no Mtime or Status
  empty <- file.path(lib, paste0(Require:::.txtCloneCheckFile, "_20260101000000_1_2"))
  file.create(empty) # read.delim() stops on an empty file
  expect_null(Require:::cloneCheckRead(bad))
  expect_null(Require:::cloneCheckRead(empty))
  good <- file.path(lib, paste0(Require:::.txtCloneCheckFile, "_20260101000000_1_3"))
  Require:::cloneCheckWrite(data.frame(Package = "bbbR7", Version = "2.0.0", From = "x", Mtime = "1",
                                       Status = "excluded", Reason = "did not load"), good)
  expect_identical(Require:::cloneCheckRead(good)$Package, "bbbR7")

  expect_identical(Require:::cloneCheckExcluded(lib), "bbbR7 2.0.0")
  expect_identical(Require:::cloneCheckRepair(lib, verbose = -2), character())
  expect_true(all(file.exists(c(bad, empty, good))))
})

test_that("cloneCheckRecord records only the clones that are there; cloneCheckStart says when it does not wait", {
  lib <- fakeLib7(c(okR7 = "1.0.0"))
  pe <- Require:::pkgEnv()
  saved <- get0("cloneCheckPending", envir = pe, inherits = FALSE)
  withr::defer(assign("cloneCheckPending", saved, envir = pe))
  assign("cloneCheckPending", NULL, envir = pe)

  cp <- data.table::data.table(Package = "notClonedR7", Version = "1.0.0", LibPath = "/from")
  Require:::cloneCheckRecord(cp, lib)
  expect_null(get0("cloneCheckPending", envir = pe)[[lib]])
  ## nothing recorded, nothing to check
  expect_null(Require:::cloneCheckStart(lib, wait = FALSE, verbose = 1))

  cp <- data.table::data.table(Package = c("okR7", "notClonedR7"), Version = "1.0.0", LibPath = "/from")
  Require:::cloneCheckRecord(cp, lib)
  expect_identical(get0("cloneCheckPending", envir = pe)[[lib]]$Package, "okR7")

  ran <- NULL
  msgs <- capture_messages(f <- with_mocked_bindings(
    Require:::cloneCheckStart(lib, wait = FALSE, verbose = 1),
    system2 = function(command, args, wait, ...) {
      ran <<- list(command = command, wait = wait)
      0L
    }, .package = "base"))
  expect_match(msgs, "Checking that the 1 cloned package load (in the background; any that fail are reinstalled",
               fixed = TRUE, all = FALSE)
  expect_false(ran$wait)
  expect_identical(basename(ran$command), "Rscript")
  expect_identical(Require:::cloneCheckRead(f)$Status, "untested")
  expect_null(get0("cloneCheckPending", envir = pe)[[lib]])
})

# ---------------------------------------------------------------------------
# setup.R / setLibPaths.R / helpers.R / pkgSnapshot.R
# ---------------------------------------------------------------------------
test_that("normPathMemoise makes its store when there is none", {
  withr::local_options(Require.useMemoise = TRUE)
  pe <- Require:::pkgEnv()
  saved <- get0("normPath", envir = pe, inherits = FALSE)
  withr::defer(assign("normPath", saved, envir = pe))
  suppressWarnings(rm(list = "normPath", envir = pe))
  d <- withr::local_tempdir()
  expect_identical(unname(Require:::normPathMemoise(file.path(d, "x"))), unname(normPath(file.path(d, "x"))))
  expect_identical(ls(get("normPath", envir = pe), all.names = TRUE), file.path(d, "x"))
})

test_that("cachePkgDir is Require's own folder when pak cannot say where its cache is", {
  skip_if_not_installed("pak")
  cache <- withr::local_tempdir()
  withr::local_envvar(R_REQUIRE_CACHE = cache)
  ## what pkgcache stops with under R CMD check
  local_mocked_bindings(
    cache_summary = function(...) stop("R_USER_CACHE_DIR env var not set during package check, see https://github.com/r-lib/pkgcache#README"),
    .package = "pak")
  expected <- file.path(cache, "packages", Require:::versionMajorMinor())
  expect_identical(basename(dirname(cachePkgDir())), "packages")
  expect_false(dir.exists(expected))
  made <- cachePkgDir(create = TRUE)
  expect_true(dir.exists(expected))
  expect_identical(unname(normPath(made)), unname(normPath(expected)))
})

test_that("cacheDefaultDir is Require's folder in the user cache directory", {
  withr::local_envvar(R_USER_CACHE_DIR = withr::local_tempdir())
  expect_identical(cacheDefaultDir(), normalizePath(file.path(Sys.getenv("R_USER_CACHE_DIR"), "R", "Require"),
                                                    mustWork = FALSE))
})

test_that("setup() is deprecated, and names the library it would have set", {
  d <- withr::local_tempdir()
  withr::local_dir(d)
  ver <- Require:::versionMajorMinor()
  ## no folder given: "R" in the working directory
  expect_warning(setup(), paste0("setup is deprecated.+\\.libPaths\\('.*R.*', include.site = FALSE\\)"))
  expect_warning(setup(RPackageFolders = "myLibR7", standAlone = FALSE),
                 "\\.libPaths\\('.*myLibR7.*', include.site = TRUE\\)")
  expect_warning(setup(file.path(d, "otherR7")), "otherR7")
})

test_that("setupOff says so when there is no .Rprofile to change", {
  d <- withr::local_tempdir()
  withr::local_dir(d)
  withr::local_options(Require.verbose = 1)
  realExists <- base::file.exists
  notInHome <- function(...) if (any(startsWith(c(...), "~"))) FALSE else realExists(...)
  ## not in an RStudio project: this used to stop with rprojroot's "No root directory found"
  expect_message(with_mocked_bindings(setupOff(verbose = 1), file.exists = notInHome, .package = "base"),
                 "No .Rprofile file; nothing to do")
  ## the .Rprofile of the RStudio project the working directory is in is the one used
  writeLines(c("Version: 1.0", ""), file.path(d, "projR7.Rproj"))
  writeLines("x <- 1", file.path(d, ".Rprofile"))
  dir.create(file.path(d, "sub"))
  withr::local_dir(file.path(d, "sub"))
  expect_message(with_mocked_bindings(setupOff(verbose = 1), file.exists = notInHome, .package = "base"),
                 "setLibPaths was not run to change the .Rprofile file; nothing to do")
  expect_identical(readLines(file.path(d, ".Rprofile")), "x <- 1")
})

test_that("findRprojDir finds the project folder from a subfolder, and NULL when there is none", {
  d <- normalizePath(withr::local_tempdir(), winslash = "/")
  dir.create(file.path(d, "a", "b"), recursive = TRUE)
  expect_null(Require:::findRprojDir(file.path(d, "a", "b")))
  writeLines("Version: 1.0", file.path(d, "p.Rproj"))
  expect_identical(Require:::findRprojDir(file.path(d, "a", "b")), d)
  expect_identical(Require:::findRprojDir(d), d)
})

test_that("a new .Rprofile is added to .gitignore, once, and says how to undo it", {
  d <- withr::local_tempdir()
  withr::local_dir(d)
  lib <- file.path(d, "lib")
  writeLines("*.html", ".gitignore")
  suppressMessages(Require:::setLibPathsUpdateRprofile(lib, standAlone = TRUE, updateRprofile = TRUE, verbose = 1))
  expect_identical(readLines(".gitignore"), c("*.html", ".Rprofile"))
  expect_match(readLines(".Rprofile"), "To reset libPaths to previous state, run: Require::setupOff()",
               fixed = TRUE, all = FALSE)
  ## quiet: the .Rprofile does not print that at every startup
  unlink(".Rprofile")
  Require:::setLibPathsUpdateRprofile(lib, standAlone = TRUE, updateRprofile = TRUE, verbose = 0)
  expect_identical(readLines(".gitignore"), c("*.html", ".Rprofile"))
  expect_false(any(grepl("To reset libPaths", readLines(".Rprofile"))))
})

test_that("checkMissingLibPaths changes nothing in an .Rprofile that setLibPaths did not write", {
  d <- withr::local_tempdir()
  withr::local_dir(d)
  writeLines("x <- 1", ".Rprofile")
  lp <- .libPaths()
  expect_message(Require:::checkMissingLibPaths(updateRprofile = TRUE, verbose = 1),
                 "There was no custom libPaths setting in .Rprofile; nothing changed")
  expect_identical(readLines(".Rprofile"), "x <- 1")
  expect_identical(.libPaths(), lp)
  ## nor when there is no .Rprofile
  unlink(".Rprofile")
  expect_message(Require:::checkMissingLibPaths(updateRprofile = TRUE, verbose = 1), "nothing changed")
  expect_false(file.exists(".Rprofile"))
  ## with nothing about the .Rprofile said, a library is needed
  expect_error(Require:::checkMissingLibPaths(), "libPaths cannot be missing")
})

test_that("whIsOfficialCRANrepo downloads the list of mirrors again when the saved one cannot be read", {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir(), R_LIBCURL_SSL_REVOKE_BEST_EFFORT = NA)
  mirrors <- file.path(Require:::.requirePkgInfoDir(create = TRUE), ".mirrors.csv")
  file.create(mirrors) # an interrupted download: read.csv() stops on it
  n <- 0
  local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      n <<- n + 1
      writeLines(c("Name,Country,URL", "0-Cloud,0-Cloud,https://cloud.r-project.org/",
                   "Canada (BC),Canada,https://mirror.rcg.sfu.ca/mirror/CRAN/"), destfile)
      0L
    }, .package = "Require")
  out <- Require:::whIsOfficialCRANrepo(c("https://cloud.r-project.org", "https://notCRAN.example.org"))
  expect_identical(n, 1)
  expect_identical(out, list("cloud.r-project.org/", character()))
  expect_identical(NROW(utils::read.csv(mirrors)), 2L)
  expect_identical(Sys.getenv("R_LIBCURL_SSL_REVOKE_BEST_EFFORT", unset = NA), NA_character_)
})

test_that("normPath of a logical is NA; modifyList2 needs all lists or all vectors", {
  expect_identical(normPath(NA), NA_character_)
  expect_identical(normPath(TRUE), NA_character_)
  expect_error(modifyList2(list(a = 1), c(b = 2)), "All elements must be named lists or named vectors")
  ## the later one of a name is the one kept, as for lists; it was the earlier one
  expect_identical(modifyList2(c(a = 1, b = 1), c(b = 2, c = 3)), c(a = 1, b = 2, c = 3))
  expect_identical(modifyList2(c(a = "a", b = "b"), NULL, c(a = "z")), c(b = "b", a = "z"))
  expect_identical(modifyList2(list(a = 1, b = 1), list(b = 2, c = 3)), list(a = 1, b = 2, c = 3))
})

test_that(".cleanup removes Require's temporary folders and cached packages, and puts the options back", {
  fakeTmp <- withr::local_tempdir()
  dir.create(file.path(fakeTmp, "Require", "sub"), recursive = TRUE)
  writeLines("x", file.path(fakeTmp, "other.txt"))
  withr::local_options(Require.tempPath = NULL, Ncpus = 7L, Require.RequirePkgCache = "user")
  cleared <- NULL
  userCache <- FALSE
  local_mocked_bindings(
    cacheClearPackages = function(...) cleared <<- list(...),
    .cleanupUserCacheDir = function() userCache <<- TRUE,
    .package = "Require")
  opts <- with_mocked_bindings(Require:::.setupExample(), tempdir = function(...) fakeTmp, .package = "base")
  expect_identical(getOption("Ncpus"), 2L)
  with_mocked_bindings(Require:::.cleanup(opts), tempdir = function(...) fakeTmp, .package = "base")
  expect_false(dir.exists(file.path(fakeTmp, "Require")))
  expect_true(file.exists(file.path(fakeTmp, "other.txt")))
  ## nobody is asked
  expect_false(cleared$ask)
  expect_true(userCache)
  expect_identical(getOption("Ncpus"), 7L)
  expect_identical(getOption("Require.RequirePkgCache"), "user")
})

test_that("the deprecated `libPath` argument is taken as libPaths; checkLibPaths without one gives .libPaths()", {
  lib <- withr::local_tempdir()
  ## (R matches `libPath` to the `libPaths` argument itself)
  out <- Require:::dealWithMissingLibPaths(standAlone = TRUE, libPath = lib)
  expect_identical(out, lib)
  expect_identical(Require:::checkLibPaths(), .libPaths())
  ## `ifMissing` is used, and made, when there is none
  alt <- file.path(lib, "altR7")
  expect_identical(unname(Require:::checkLibPaths(ifMissing = alt, exact = TRUE)), unname(normPath(alt)))
  expect_true(dir.exists(alt))
})

test_that(".pakRuntimeHelpers holds the callr and processx functions pak needs at run time", {
  out <- withVisible(Require:::.pakRuntimeHelpers())
  expect_false(out$visible)
  expect_identical(out$value, list(callr::r, processx::run))
})

# ---------------------------------------------------------------------------
# pkgDep.R / pkgDep3.R
# ---------------------------------------------------------------------------
test_that("purgeBasedOnTimeSinceCached purges when nothing was saved, or what was saved is too old", {
  f <- Require:::purgeBasedOnTimeSinceCached
  withr::local_envvar(R_AVAILABLE_PACKAGES_CACHE_CONTROL_MAX_AGE = "60")
  expect_true(f(NULL))
  expect_true(f(Sys.time() - 120))
  expect_false(f(Sys.time() - 5))
})

test_that("cachePurge(packages = TRUE) also clears the cached packages, without asking", {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  cleared <- NULL
  local_mocked_bindings(cacheClearPackages = function(...) cleared <<- list(...), .package = "Require")
  cachePurge(packages = FALSE)
  expect_null(cleared)
  cachePurge(packages = TRUE)
  expect_identical(cleared, list(ask = FALSE))
})

test_that("cacheClearPackages(ask = TRUE) clears nothing when the answer is no", {
  skip_if_not_installed("pak")
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  shaFile <- Require:::getSHAFromGitHubDBFilename()
  dir.create(dirname(shaFile), recursive = TRUE)
  saveRDS(list(), shaFile)
  cleaned <- deleted <- NULL
  local_mocked_bindings(cache_clean = function(...) cleaned <<- TRUE,
                        cache_delete = function(package, ...) deleted <<- package, .package = "pak")
  ask <- function(answer, ...) capture_messages(with_mocked_bindings(
    cacheClearPackages(..., ask = TRUE, verbose = -2), readline = function(prompt = "") answer, .package = "base"))

  msgs <- ask("No")
  expect_match(msgs, "remove ALL packages from pak's cache", all = FALSE)
  expect_match(msgs, "Aborting", all = FALSE)
  expect_null(cleaned)
  expect_true(file.exists(shaFile))
  msgs <- ask("n", packages = c("aaaR7", "bbbR7"))
  expect_match(msgs, "remove\naaaR7, bbbR7\nfrom pak's cache", all = FALSE)
  expect_null(deleted)

  ## anything else is yes
  msgs <- ask("", packages = c("aaaR7", "bbbR7"))
  expect_false(any(grepl("Aborting", msgs)))
  expect_identical(deleted, c("aaaR7", "bbbR7"))
  expect_false(file.exists(shaFile))
})

test_that("clearRequirePackageCache is deprecated and passes its packages on to cacheClearPackages", {
  got <- NULL
  local_mocked_bindings(cacheClearPackages = function(...) got <<- list(...), .package = "Require")
  expect_warning(clearRequirePackageCache(packages = "aaaR7", ask = FALSE, verbose = -2),
                 "clearRequirePackageCache\\(\\) is deprecated")
  expect_identical(got$packages, "aaaR7")
  expect_false(got$ask)
  expect_warning(clearRequirePackageCache(ask = FALSE, verbose = -2), "deprecated")
  expect_null(got$packages)
})

test_that("pkgDep2(simplify = FALSE) gives, for each direct dependency, its own dependencies", {
  asked <- list()
  local_mocked_bindings(pkgDep = function(packages, recursive, simplify = TRUE, includeSelf = TRUE, ...) {
    asked[[length(asked) + 1]] <<- list(packages = packages, recursive = recursive, includeSelf = includeSelf)
    if (isFALSE(recursive))
      list(deps = list(aaaR7 = data.table::data.table(Package = c("bbbR7", "cccR7"),
                                                      packageFullName = c("bbbR7 (>= 1.0)", "cccR7"))))
    else
      paste0("depsOf:", packages)
  }, .package = "Require")
  out <- pkgDep2("aaaR7", simplify = FALSE)
  expect_identical(out$aaaR7, c("depsOf:bbbR7 (>= 1.0)", "depsOf:cccR7"))
  expect_identical(asked[[1]], list(packages = "aaaR7", recursive = FALSE, includeSelf = FALSE))
  expect_true(asked[[2]]$recursive)
})

test_that("pkgDep called on its own turns off an offline mode that was set automatically", {
  local_mocked_bindings(
    pakPkgDep = function(packages, ...) stats::setNames(as.list(packages), packages),
    .package = "Require")
  auto <- function() options(Require.offlineMode = TRUE, Require.offlineModeSetAutomatically = TRUE)
  withr::local_options(Require.offlineMode = FALSE, Require.offlineModeSetAutomatically = NULL)

  ## it stayed on, so every later call was offline too, until the next Require()
  auto()
  expect_identical(pkgDep("aaaR7", verbose = -2), list(aaaR7 = "aaaR7"))
  expect_false(getOption("Require.offlineMode"))
  expect_null(getOption("Require.offlineModeSetAutomatically"))

  ## inside Require(), which does that itself when it is done, it is left
  auto()
  fromRequire <- function() {
    stRequire <- Sys.time()
    pkgDep("aaaR7", verbose = -2)
  }
  fromRequire()
  expect_true(getOption("Require.offlineMode"))

  ## offline mode set by the user is never turned off
  options(Require.offlineMode = TRUE, Require.offlineModeSetAutomatically = NULL)
  pkgDep("aaaR7", verbose = -2)
  expect_true(getOption("Require.offlineMode"))
})

test_that("pkgDep of no packages is empty; installed.packagesDeps reads the library when given none", {
  expect_identical(NROW(pkgDep(character(), verbose = -2)), 0L)
  lib <- fakeLib7(c(aaaR7 = "1.0.0", bbbR7 = "1.0.0"),
                  extra = list(aaaR7 = c(Depends = "R (>= 4.0)", Imports = "bbbR7 (>= 0.5), cccR7")))
  out <- Require:::installed.packagesDeps(libPaths = lib, which = c("Depends", "Imports"))
  data.table::setkeyv(out, "Package")
  expect_identical(out["aaaR7"]$deps, "bbbR7 (>= 0.5), cccR7")
  expect_identical(out["bbbR7"]$deps, "")
})

test_that("rmRifInPackageCol drops the R dependency from vectors, tables, and lists of them", {
  f <- Require:::rmRifInPackageCol
  expect_identical(f(c("R (>= 4.0)", "aaaR7", "Rcpp")), c("aaaR7", "Rcpp"))
  dt <- data.table::data.table(Package = c("R", "aaaR7"), packageFullName = c("R (>= 4.0)", "aaaR7"))
  out <- f(list(x = c("R (>= 4.0)", "aaaR7"), y = dt))
  expect_identical(out$x, "aaaR7")
  expect_identical(out$y$Package, "aaaR7")
})

# ===========================================================================
# R/pak.R
# ===========================================================================
## Unit tests for the parts of R/pak.R that the CI coverage run (NOT_CRAN=true, CI=true) never
## reached, the error handling above all. Nothing is installed and nothing is downloaded: pak is
## replaced by functions that return what pak returns, or stop with what pak stops with.

## Writes packages, given as c(name = "version"), into `lib` as installed.packages() reads them.
writeInstalledPak <- function(lib, pkgs) {
  for (p in names(pkgs)) {
    dir.create(file.path(lib, p, "Meta"), recursive = TRUE, showWarnings = FALSE)
    desc <- c(Package = p, Version = pkgs[[p]], Built = paste0("R ", getRversion(), "; ; 2026-01-01 00:00:00 UTC; unix"))
    write.dcf(as.list(desc), file.path(lib, p, "DESCRIPTION"))
    ## R < 4.4's installed.packages() also needs Built$R here, else "metadata ... is corrupt"
    saveRDS(list(DESCRIPTION = desc, Built = list(R = getRversion())), file.path(lib, p, "Meta", "package.rds"))
  }
  invisible(lib)
}

## requireNamespace() that does not find `pkgs`, as on a machine where they are not installed.
localNotInstalled <- function(pkgs, envir = parent.frame()) {
  real <- base::requireNamespace
  local_mocked_bindings(
    requireNamespace = function(package, ...) if (package %in% pkgs) FALSE else real(package, ...),
    .package = "base", .env = envir)
}

## Runs `expr`, collecting its warnings and messages and hiding what it prints.
collectPak <- function(expr) {
  warns <- mess <- character()
  printed <- capture.output(
    out <- withCallingHandlers(
      expr,
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        mess <<- c(mess, conditionMessage(m))
        invokeRestart("muffleMessage")
      }))
  list(out = out, warns = warns, mess = mess, printed = printed)
}

## What pak::pkg_deps() returns: a row for each package, `deps` holding its direct dependencies.
pkgDepsResult <- function(deps, ref = names(deps)) {
  depDF <- function(d) data.frame(ref = d, type = rep("imports", length(d)), package = sub("^.*/|_.*$", "", basename(d)),
                                  op = rep("", length(d)), version = rep("", length(d)), stringsAsFactors = FALSE)
  out <- data.frame(ref = ref, package = names(deps), stringsAsFactors = FALSE)
  out$deps <- lapply(deps, depDF)
  out
}

# ---------------------------------------------------------------------------
# small helpers
# ---------------------------------------------------------------------------
test_that("regexEscape escapes what a regular expression would read as syntax, and keeps nothing as nothing", {
  expect_identical(Require:::regexEscape(character()), character())
  expect_identical(Require:::regexEscape("a.b(1)"), "a\\.b\\(1\\)")
  expect_true(grepl(Require:::regexEscape("data.table [1.0]"), "data.table [1.0]"))
  expect_false(grepl(Require:::regexEscape("data.table"), "dataXtable"))
})

test_that("pakBiocFixture finds the Bioconductor config that pak bundles in its own library", {
  pakDir <- withr::local_tempdir()
  cand <- file.path(pakDir, "library", "pkgcache", "fixtures", "bioc-config.yaml")
  dir.create(dirname(cand), recursive = TRUE)
  writeLines(c("r_ver_for_bioc_ver:", "release_version: \"3.21\"", "devel_version: \"3.22\""), cand)
  ## pkgcache is not installed as a package of its own, which is how pak ships it
  local_mocked_bindings(
    system.file = function(..., package = "base") "",
    find.package = function(package, ...) pakDir,
    .package = "base")
  expect_identical(Require:::pakBiocFixture(), list(version = "3.21", path = cand))

  ## pak's library has no such file
  unlink(cand)
  expect_identical(Require:::pakBiocFixture(), list(version = NA_character_, path = ""))

  ## pak cannot be found at all
  local_mocked_bindings(find.package = function(package, ...) stop("there is no package called 'pak'"),
                        .package = "base")
  expect_identical(Require:::pakBiocFixture(), list(version = NA_character_, path = ""))
})

test_that("setBiocConfigEnvForPak sets nothing when pak's bundled Bioconductor config is not found", {
  withr::local_envvar(R_BIOC_VERSION = NA, R_BIOC_CONFIG_URL = NA)
  local_mocked_bindings(pakBiocFixture = function() list(version = NA_character_, path = ""),
                        .package = "Require")
  expect_false(Require:::setBiocConfigEnvForPak())
  expect_identical(Sys.getenv("R_BIOC_VERSION"), "")
  expect_identical(Sys.getenv("R_BIOC_CONFIG_URL"), "")
})

test_that("pakCall runs the call when Require.verbose is not set", {
  ## pakCall() switches pak's system-requirements step off, in the environment and in options()
  withr::local_options(Require.verbose = NULL, pkg.sysreqs = NULL, pkg.sysreqs_sudo = NULL)
  withr::local_envvar(PKG_SYSREQS = NA, PKG_SYSREQS_SUDO = NA)
  expect_identical(Require:::pakCall(1 + 1), 2)
  expect_identical(Require:::pakCall(1 + 1, verbose = NULL), 2)
  expect_error(Require:::pakCall(stop("pak said no"), verbose = NULL), "pak said no")
})

# ---------------------------------------------------------------------------
# pakErrorHandling
# ---------------------------------------------------------------------------
test_that("pakErrorHandling: a corrupt cached archive is cleared and tried again, then only that package is dropped", {
  pe <- Require:::pakEnv()
  old <- get0("failedPkgs", envir = pe)
  withr::defer(assign("failedPkgs", old, envir = pe))
  assign("failedPkgs", NULL, envir = pe)
  deleted <- character()
  local_mocked_bindings(cache_delete = function(package, ...) deleted <<- c(deleted, package),
                        .package = "pak")
  err <- "Error: ! error in pak subprocess\n/tmp/cache/pkg/aaa_1.0.0.tar.gz\nunknown archive type"

  ## first time: the cached file is deleted and every ref is kept for another try; `aaa` was dropped
  out <- Require:::pakErrorHandling(err, pkg = "aaa", packages = c("aaa", "bbb"), verbose = -2)
  expect_identical(out, c("aaa", "bbb"))
  expect_identical(deleted, "aaa")

  ## it failed again: `aaa` is dropped and `bbb` stays; `bbb` was dropped as well
  out <- Require:::pakErrorHandling(err, pkg = "aaa", packages = c("aaa", "bbb"), verbose = -2)
  expect_identical(out, "bbb")
  expect_identical(deleted, "aaa")
})

test_that("pakErrorHandling keeps every ref when pak's line stops before naming the dependency", {
  pkgs <- c("aaa", "bbb")
  expect_identical(
    Require:::pakErrorHandling("Error : ! Can't install dependency", pkg = pkgs, packages = pkgs, verbose = -2),
    pkgs)
})

test_that("pakErrorHandling drops a ref whose download failed, and keeps the others", {
  ## an error with no handler of its own (here, a failed download) drops the package it names
  err <- paste0("Error : ! error in pak subprocess\n",
                "! Failed to download aaa from https://cloud.r-project.org/src/contrib/aaa_1.0.0.tar.gz.")
  expect_identical(Require:::pakErrorHandling(err, pkg = "aaa", packages = c("aaa", "bbb"), verbose = -2), "bbb")
})

test_that("pakErrorHandling passes on a conflict that is about none of the refs it was given", {
  err <- "Error : ! error in pak subprocess\n* aaa: Conflicts with acct/aaa@main, to be installed"
  expect_error(Require:::pakErrorHandling(err, pkg = "aaa", packages = c("aaa", "bbb"), verbose = -2),
               "aaa: Conflicts with acct/aaa@main", fixed = TRUE)
})

# ---------------------------------------------------------------------------
# what is installed
# ---------------------------------------------------------------------------
test_that(".pakSatisfiedInstalled: a requirement on a package that is not installed changes nothing", {
  lib <- writeInstalledPak(withr::local_tempdir(), c(aaa = "1.0.0", bbb = "1.0.0"))
  pkgDT <- toPkgDTFull(c("aaa (>=2.0.0)", "aaa (>=0.5.0)", "bbb (>=1.0.0)", "ccc (>=1.0.0)"))
  ## aaa fails its first requirement, and is not looked at again; ccc is not there
  expect_identical(Require:::.pakSatisfiedInstalled(lib, pkgDT), "bbb")
})

test_that("pinInstalledForPak pins an installed package to its version, and leaves the others", {
  lib <- writeInstalledPak(withr::local_tempdir(), c(aaa = "1.2.3", bbb = "0.1.0"))
  expect_identical(Require:::pinInstalledForPak(character(), lib), character())
  ## pinned already, on GitHub, not installed, and with a version the user asked for: all left
  expect_identical(
    Require:::pinInstalledForPak(c("aaa", "bbb@0.0.9", "acct/aaa", "ccc", "bbb", ""), lib,
                                 resolvedPkgs = c("aaa", "bbb (>=0.2.0)")),
    c("aaa@1.2.3", "bbb@0.0.9", "acct/aaa", "ccc", "bbb", ""))
})

# ---------------------------------------------------------------------------
# pakPkgDep
# ---------------------------------------------------------------------------
## Replaces pakCall() under pakPkgDep(): `handler(refs, dependencies, n)` gets what the n-th
## pak::pkg_deps() call was asked, and returns its result or stops. Returns the calls made.
localFakePkgDeps <- function(handler, ..., envir = parent.frame()) {
  log <- new.env()
  log$calls <- list()
  pe <- Require:::pakEnv()
  before <- ls(pe, all.names = TRUE)
  withr::defer(rm(list = setdiff(ls(pe, all.names = TRUE), before), envir = pe), envir = envir)
  local_mocked_bindings(
    pakCall = function(expr, verbose) {
      cl <- substitute(expr)
      refs <- eval(cl[[2L]], envir = parent.frame())
      dependencies <- eval(cl$dependencies, envir = parent.frame())
      log$calls[[length(log$calls) + 1L]] <- list(refs = refs, dependencies = dependencies)
      handler(refs, dependencies, length(log$calls))
    },
    ..., .package = "Require", .env = envir)
  log
}
pakPkgDepOf <- function(packages, which = "Imports", ...)
  Require:::pakPkgDep(packages, which = which, simplify = TRUE, includeSelf = TRUE, includeBase = FALSE,
                      keepVersionNumber = TRUE, verbose = -2, ...)

test_that("pakPkgDep stops when pak is not installed", {
  localNotInstalled("pak")
  expect_error(suppressMessages(pakPkgDepOf("aaa")), "Please install pak")
})

test_that("pakPkgDep asks once more, without dependencies, then gives up on a package pak keeps failing on", {
  log <- localFakePkgDeps(function(refs, dependencies, n) {
    ## it asked again and again, for ever
    if (n > 4) return(pkgDepsResult(list(aaa = character())))
    stop("Could not resolve host: cloud.r-project.org")
  })
  out <- pakPkgDepOf("aaa")
  expect_identical(out, list(aaa = character()))
  expect_identical(log$calls, list(list(refs = "aaa", dependencies = NA),
                                   list(refs = "aaa", dependencies = FALSE)))
})

test_that("pakPkgDep adds the archive refs of dependencies that are no longer on CRAN, and names them plainly", {
  archive <- paste0("url::https://cloud.r-project.org/src/contrib/Archive/", c("yyy/yyy_1.0.0", "zzz/zzz_2.0.0"), ".tar.gz")
  log <- localFakePkgDeps(
    function(refs, dependencies, n) {
      if (n == 1) stop("Can't find package called zzz.")
      pkgDepsResult(list(aaa = c(archive, "bbb"), yyy = character(), zzz = character(), bbb = character()),
                    ref = c("aaa", archive, "bbb"))
    },
    pakGetArchive = function(pkg2, packages, whRm, ...) c(packages, archive))
  out <- pakPkgDepOf("aaa (>=1.0.0)")
  ## the second time pak is given the archive refs too, and still asked for dependencies
  expect_identical(log$calls, list(list(refs = "aaa", dependencies = NA),
                                   list(refs = c("aaa", archive), dependencies = NA)))
  expect_identical(out, list("aaa (>=1.0.0)" = c("aaa (>=1.0.0)", "bbb", "yyy", "zzz")))
})

test_that("pakPkgDep goes on with the ref that replaces one pak could not find", {
  archive <- "url::https://cloud.r-project.org/src/contrib/Archive/aaa/aaa_1.0.0.tar.gz"
  log <- localFakePkgDeps(
    function(refs, dependencies, n) {
      if (n == 1) stop("Can't find package called aaa.")
      pkgDepsResult(list(aaa = "bbb", bbb = character()), ref = c(archive, "bbb"))
    },
    pakGetArchive = function(pkg2, packages, whRm, ...) archive)
  out <- pakPkgDepOf("aaa")
  expect_identical(lapply(log$calls, `[[`, "refs"), list("aaa", archive))
  expect_identical(out, list(aaa = c("aaa", "bbb")))
})

test_that("pakPkgDep stops, saying which package, when what pak returned has no dependency list", {
  localFakePkgDeps(function(refs, dependencies, n) "not a table")
  capture.output(type = "message",
                 expect_error(pakPkgDepOf("aaa"), "could not read the dependency list pak returned for package 'aaa'"))
})

# ---------------------------------------------------------------------------
# what pak resolved, and what pak has cached
# ---------------------------------------------------------------------------
test_that("pakVersionMap and pakRefPkgMap read a pak result that has no `ref` column", {
  res <- data.frame(package = c("aaa", "bbb"), version = c("1.0.0", "2.0.0"))
  expect_identical(Require:::pakVersionMap(res, pinRefs = "acct/aaa@0123abc"), c(aaa = "1.0.0", bbb = "2.0.0"))
  expect_identical(Require:::pakRefPkgMap(res), character())
  expect_identical(Require:::pakRefPkgMap(data.frame(ref = "acct/aaa_R")), character())
  ## with one, the row of a pinned commit comes first, and a repo named unlike its package is mapped
  res <- data.frame(ref = c("acct/aaa_R@main", "acct/aaa_R@0123abc"), package = "aaa", version = c("1.0.0", "0.9.0"))
  expect_identical(Require:::pakVersionMap(res, pinRefs = "acct/aaa_R@0123abc")[[1]], "0.9.0")
  expect_identical(Require:::pakRefPkgMap(res), c("acct/aaa_r" = "aaa"))
})

test_that("pakPinnedArchiveRefs leaves a pin that the CRAN archive does not have", {
  local_mocked_bindings(
    available.packagesCached = function(...) data.table::data.table(Package = c("aaa", "bbb", "ccc"), Version = "2.0.0"),
    whIsOfficialCRANrepo = function(...) list("cloud.r-project.org/"),
    dlArchiveVersionsAvailable = function(package, ...) {
      expect_identical(package, c("bbb", "ccc"))
      list(bbb = NULL,
           ccc = data.frame(PackageUrl = "ccc/ccc_1.0.0.tar.gz", repo = "https://cloud.r-project.org/"))
    },
    .package = "Require")
  out <- Require:::pakPinnedArchiveRefs(c("aaa@2.0.0", "bbb@1.0.0", "ccc@1.0.0"),
                                        repos = c(CRAN = "https://cloud.r-project.org"), verbose = -2)
  expect_identical(out, c("aaa@2.0.0", "bbb@1.0.0",
                          "url::https://cloud.r-project.org/src/contrib/Archive/ccc/ccc_1.0.0.tar.gz"))
})

test_that("pakPinnedArchiveRefs looks in the archive of the user's own CRAN mirror, not of a binary repository", {
  asked <- NULL
  mirror <- "https://mirror.rcg.sfu.ca/mirror/CRAN"
  local_mocked_bindings(
    available.packagesCached = function(...) data.table::data.table(Package = "aaa", Version = "2.0.0"),
    ## as the real one: for each repository, the official mirrors it matches
    whIsOfficialCRANrepo = function(currentRepos, ...)
      lapply(currentRepos, function(r) if (identical(unname(r), mirror)) "mirror.rcg.sfu.ca/mirror/CRAN/" else character()),
    dlArchiveVersionsAvailable = function(package, repos, ...) {
      asked <<- repos
      list(aaa = data.frame(PackageUrl = "aaa/aaa_1.0.0.tar.gz", repo = mirror))
    },
    .package = "Require")
  out <- Require:::pakPinnedArchiveRefs(
    "aaa@1.0.0", repos = c(PPM = "https://packagemanager.posit.co/cran/__linux__/noble/latest", CRAN = mirror),
    verbose = -2)
  ## the mirror was never used: only the default one was asked
  expect_identical(unname(asked), c(mirror, Require:::srcPackageURLOnCRAN))
  expect_identical(out, paste0("url::", mirror, "/src/contrib/Archive/aaa/aaa_1.0.0.tar.gz"))
})

test_that("pakCachedTarball returns nothing without pak, without a version that can be compared, or without the file", {
  skip_if_not_installed("pak")
  d <- withr::local_tempdir()
  cl <- data.frame(package = c("aaa", "bbb", "ccc"), version = c(NA, "1.0.0", "1.0.0"),
                   platform = c("source", "sparc-sun-solaris", "source"),
                   fullpath = file.path(d, c("aaa_1.0.0.tar.gz", "bbb_1.0.0.tar.gz", "ccc_1.0.0.tar.gz")),
                   stringsAsFactors = FALSE)
  file.create(cl$fullpath[1:2])
  local_mocked_bindings(cache_list = function(...) cl, .package = "pak")

  ## the cached row has no version, so it cannot be said to meet the requirement
  expect_null(Require:::pakCachedTarball("aaa", versionSpec = "0.5.0", inequality = ">="))
  expect_identical(Require:::pakCachedTarball("aaa")$path, cl$fullpath[1])
  ## built for a platform that is not this one, and no source: offered, as source
  expect_identical(Require:::pakCachedTarball("bbb"),
                   list(path = cl$fullpath[2], is_binary = FALSE, version = "1.0.0"))
  ## listed in the cache, but the file is gone
  expect_null(Require:::pakCachedTarball("ccc"))

  localNotInstalled("pak")
  expect_null(Require:::pakCachedTarball("bbb"))
})

test_that("dedupInstallRefs keeps the strictest requirement when the table has no packageFullName", {
  dt <- data.table::data.table(Package = c("aaa", "aaa", "bbb"), inequality = c(">=", "==", NA),
                               versionSpec = c("1.0.0", "2.0.0", NA))
  out <- Require:::dedupInstallRefs(dt)
  expect_identical(out, data.table::data.table(Package = c("aaa", "bbb"), inequality = c("==", NA),
                                               versionSpec = c("2.0.0", NA)))
  expect_identical(NROW(dt), 3L) # the table given is not changed
})

# ---------------------------------------------------------------------------
# pakOfflineInstall
# ---------------------------------------------------------------------------
## The table pakInstallFiltered() and pakOfflineInstall() get from Require(): all still to install.
installPlanPak <- function(refs) {
  dt <- Require:::checkHEAD(toPkgDTFull(refs))
  dt[, `:=`(needInstall = Require:::.txtInstall, installed = FALSE, installedVersionOK = FALSE,
            Version = NA_character_, LibPath = NA_character_, installResult = NA_character_)]
  dt[]
}

test_that("pakOfflineInstall stops without pak, and returns the table as it is when nothing is to be installed", {
  plan <- installPlanPak("aaa")
  plan[, needInstall := Require:::.txtDontInstall]
  expect_identical(Require:::pakOfflineInstall(data.table::copy(plan), libPaths = tempdir(), verbose = -2), plan)
  localNotInstalled("pak")
  expect_error(Require:::pakOfflineInstall(plan, libPaths = tempdir(), verbose = -2), "Please install pak")
})

test_that("pakOfflineInstall keeps pak off the network while it installs, and puts the environment back", {
  lib <- withr::local_tempdir()
  tarball <- file.path(withr::local_tempdir(), "aaa_1.0.0.tar.gz")
  file.create(tarball)
  withr::local_envvar(R_BIOC_VERSION = "3.19", R_BIOC_CONFIG_URL = NA, PKG_METADATA_UPDATE_AFTER = NA)
  withr::local_options(pak.no_extra_messages = NULL)
  during <- NULL
  mocks <- function(biocVersion) local_mocked_bindings(
    pakCachedTarball = function(pkg, ...) list(path = tarball, is_binary = FALSE, version = "1.0.0"),
    ## pak's bundled Bioconductor config was not found
    pakBiocFixture = function() list(version = biocVersion, path = ""),
    pakCall = function(expr, verbose) {
      during <<- c(Sys.getenv(c("R_BIOC_VERSION", "R_BIOC_CONFIG_URL", "PKG_METADATA_UPDATE_AFTER")),
                   refs = eval(substitute(expr)[[2L]], envir = parent.frame()))
      writeInstalledPak(lib, c(aaa = "1.0.0"))
    },
    .package = "Require", .env = parent.frame())
  mocks(NA_character_)
  out <- Require:::pakOfflineInstall(installPlanPak("aaa"), libPaths = lib, verbose = -2)
  ## the user's Bioconductor version is the one pak sees
  expect_identical(during, c(R_BIOC_VERSION = "3.19", R_BIOC_CONFIG_URL = "", PKG_METADATA_UPDATE_AFTER = "365d",
                             refs = "aaa@1.0.0"))
  expect_identical(Sys.getenv(c("R_BIOC_VERSION", "R_BIOC_CONFIG_URL", "PKG_METADATA_UPDATE_AFTER"), unset = NA),
                   c(R_BIOC_VERSION = "3.19", R_BIOC_CONFIG_URL = NA, PKG_METADATA_UPDATE_AFTER = NA))
  expect_null(getOption("pak.no_extra_messages"))
  expect_identical(out$installResult, "OK")
  expect_identical(out$Version, "1.0.0")

  ## none set, and no bundled config to take one from: a version is still given, so that pak does not ask
  withr::local_envvar(R_BIOC_VERSION = NA)
  out <- Require:::pakOfflineInstall(installPlanPak("aaa"), libPaths = lib, verbose = -2)
  expect_identical(during[["R_BIOC_VERSION"]], "3.22")
  expect_identical(Sys.getenv("R_BIOC_VERSION", unset = NA), NA_character_)
  mocks("3.21")
  out <- Require:::pakOfflineInstall(installPlanPak("aaa"), libPaths = lib, verbose = -2)
  expect_identical(during[["R_BIOC_VERSION"]], "3.21")
})

# ---------------------------------------------------------------------------
# the CRAN archive
# ---------------------------------------------------------------------------
test_that("pkgHistoryVersions returns pak's version history, or NULL when pak cannot give one", {
  his <- data.frame(Package = "aaa", Version = c("1.0.0", "2.0.0"))
  local_mocked_bindings(pakCall = function(expr, verbose) his, .package = "Require")
  expect_identical(Require:::pkgHistoryVersions("aaa", verbose = -2), his)
  local_mocked_bindings(pakCall = function(expr, verbose) stop("Can't find package called aaa."), .package = "Require")
  expect_null(Require:::pkgHistoryVersions("aaa", verbose = -2))
})

test_that("pakGetArchive gives the archive ref of the version asked for, and drops a version that never existed", {
  his <- data.frame(Package = "aaa", Version = c("1.0.0", "1.5.0", "2.0.0"), stringsAsFactors = FALSE)
  asked <- NULL
  local_mocked_bindings(
    whIsOfficialCRANrepo = function(...) list("cloud.r-project.org/"),
    pakCall = function(expr, verbose) {
      asked <<- eval(substitute(expr)[[2L]], envir = parent.frame())
      his
    },
    .package = "Require")
  archiveOf <- function(v) paste0("url::https://cloud.r-project.org/src/contrib/Archive/aaa/aaa_", v, ".tar.gz")

  ## nothing to look up: the refs come back as they were, and pak is not asked
  expect_identical(Require:::pakGetArchive(character(), packages = c("aaa", "bbb")), c("aaa", "bbb"))
  expect_identical(Require:::pakGetArchive("", packages = c("aaa", "bbb")), c("aaa", "bbb"))
  expect_null(asked)

  ## the version pinned, not the latest
  out <- Require:::pakGetArchive("aaa@1.5.0", packages = c("aaa@1.5.0", "bbb"), whRm = 1L, verbose = -2)
  expect_identical(asked, "aaa")
  expect_identical(out, c(archiveOf("1.5.0"), "bbb"))
  ## no pin: the latest
  expect_identical(Require:::pakGetArchive("aaa", packages = c("aaa", "bbb"), whRm = 1L, verbose = -2),
                   c(archiveOf("2.0.0"), "bbb"))
  ## a version that was never on CRAN: dropped, with the version there is
  expect_warning(
    out <- Require:::pakGetArchive("aaa@1.7.0", packages = c("aaa@1.7.0", "bbb"), whRm = 1L, verbose = -2),
    Require:::msgPleaseChangeRqdVersion("aaa", ">=", "2.0.0"), fixed = TRUE)
  expect_identical(out, "bbb")
})

# ---------------------------------------------------------------------------
# pakConditionLog
# ---------------------------------------------------------------------------
test_that("pakConditionLog reads a condition as it reads a try-error, and returns nothing for anything else", {
  cond <- simpleError("! error in pak subprocess")
  cond$parent <- simpleError("Can't find reference @nobranch in GitHub repo acct/aaa.")
  expected <- c("X Failed to build aaa", "! error in pak subprocess",
                "Can't find reference @nobranch in GitHub repo acct/aaa.")
  expect_identical(Require:::pakConditionLog(cond), expected)
  expect_identical(Require:::pakConditionLog(try(stop(cond), silent = TRUE)), expected)
  expect_identical(Require:::pakConditionLog("Error : ! error in pak subprocess"), character())
  expect_identical(Require:::pakConditionLog(NULL), character())
})

test_that("pakConditionLog reads a build error that carries only the build output", {
  bare <- structure(class = c("package_build_error", "error", "condition"),
                    list(call = NULL, stdout = c("* installing *source* package", "ERROR: compilation failed")))
  ## no package named, so no line that would name one
  expect_identical(Require:::pakConditionLog(bare),
                   c("* installing *source* package", "ERROR: compilation failed"))
  ## nothing at all on it
  expect_identical(Require:::pakConditionLog(structure(class = c("package_build_error", "error", "condition"),
                                                       list(call = NULL))), character())
})

# ---------------------------------------------------------------------------
# pakDepsResolve
# ---------------------------------------------------------------------------
## pakDepsResolve() with pak::pkg_deps() replaced by `handler(refs, n)`, and its two caches empty
## and temporary. Returns the result, the refs of each pak call, and the messages.
resolveWith <- function(pkgs, handler, verbose = 2, envir = parent.frame()) {
  log <- localFakePkgDeps(function(refs, dependencies, n) handler(refs, n), envir = envir)
  mess <- capture_messages(
    out <- Require:::pakDepsResolve(pkgs, wh = NA, repos = c(CRAN = "https://cloud.r-project.org"),
                                    verbose = verbose, purge = FALSE))
  list(out = out, calls = lapply(log$calls, `[[`, "refs"), mess = paste(mess, collapse = ""))
}
solved <- function(refs) data.frame(ref = refs, package = sub("@.*$", "", basename(refs)), version = "1.0.0",
                                    stringsAsFactors = FALSE)

test_that("pakDepsResolve drops the CRAN ref of each conflict pak reports, says so, and asks again", {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  err <- paste(sep = "\n", "Could not solve package dependencies:",
               "* aaa: Conflicts with acct/aaa@main",
               "* acct/aaa@main: Conflicts with aaa",
               "* bbb: dependency conflict",
               "* bbb: Conflicts with bbb@1.0.0",
               "* ccc: dependency conflict",
               "* ccc@1.0.0: Conflicts with ccc",
               "* ddd: dependency conflict")
  res <- resolveWith(c("aaa", "acct/aaa@main", "bbb", "ccc", "ddd", "eee"), function(refs, n) {
    if (n == 1) stop(err)
    solved(refs)
  })
  expect_identical(res$calls, list(c("aaa", "acct/aaa@main", "bbb", "ccc", "ddd", "eee"), c("acct/aaa@main", "eee")))
  expect_identical(res$out$ref, c("acct/aaa@main", "eee"))
  expect_match(res$mess, "pak detected conflicts/archived packages (attempt 1); adjusting and retrying", fixed = TRUE)
  expect_match(res$mess, "aaa +aaa  vs  acct/aaa@main +keep acct/aaa@main")
  expect_match(res$mess, "bbb +bbb  vs  bbb@1.0.0 +drop CRAN ref; resolve via GitHub Remotes")
  expect_match(res$mess, "ccc +ccc  vs  ccc@1.0.0 +drop CRAN ref")
  ## nothing is known about what ddd conflicts with: dropped without a row
  expect_no_match(res$mess, "ddd +ddd")
})

test_that("pakDepsResolve asks package by package when pak cannot solve them together", {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  archive <- "url::https://cloud.r-project.org/src/contrib/Archive/zzz/zzz_1.0.0.tar.gz"
  handler <- function(refs, n) {
    ## not together, and aaa not with the archive ref either
    if (length(refs) > 1 && !identical(refs, c("bbb", archive))) stop("! error in pak subprocess")
    solved(refs)
  }
  res <- resolveWith(c("aaa", "bbb", archive), handler, verbose = 1)
  expect_identical(res$calls, list(c("aaa", "bbb", archive), c("aaa", archive), "aaa", c("bbb", archive)))
  expect_match(res$mess, "pak's batch dependency resolution failed; switching to per-package resolution")
  expect_no_match(res$mess, "served from cache")
  expect_s3_class(res$out, "data.table")
  expect_identical(res$out$package, c("aaa", "bbb", "zzz_1.0.0.tar.gz"))

  ## a package that was asked about before is not asked about again
  res <- resolveWith(c("ccc", "bbb", archive), handler, verbose = 1)
  expect_identical(res$calls, list(c("ccc", "bbb", archive), c("ccc", archive), "ccc"))
  expect_match(res$mess, "per-package resolution: 1 of 2 refs served from cache")
  expect_identical(res$out$ref, c("ccc", "bbb", archive))
})

test_that("pakDepsCacheInvalidate removes what pakDepsResolve cached, and does nothing when it cannot work out the key", {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  repos <- c(CRAN = "https://cloud.r-project.org")
  res <- resolveWith("aaa", function(refs, n) solved(refs))
  key <- Require:::pakDepsCacheKey("aaa", NA, repos)
  cacheFile <- file.path(Require:::pakDepsCacheDir(), paste0(key, ".rds"))
  inMemory <- function() exists(paste0("pakDeps_", key), envir = Require:::pakEnv(), inherits = FALSE)
  expect_true(file.exists(cacheFile))
  expect_true(inMemory())

  ## the temporary directory cannot be written to
  local({
    local_mocked_bindings(pakDepsCacheKey = function(...) stop("cannot open file"), .package = "Require")
    expect_null(Require:::pakDepsCacheInvalidate("aaa", NA, repos))
  })
  expect_true(file.exists(cacheFile))
  expect_true(inMemory())

  out <- withVisible(Require:::pakDepsCacheInvalidate("aaa", NA, repos))
  expect_null(out$value)
  expect_false(out$visible)
  expect_false(file.exists(cacheFile))
  expect_false(inMemory())
})

# ---------------------------------------------------------------------------
# pakDepsToPkgDT
# ---------------------------------------------------------------------------
test_that("pakDepsToPkgDT stops, with R's reason, when pak cannot be loaded", {
  real <- base::loadNamespace
  local_mocked_bindings(
    loadNamespace = function(package, ...) {
      if (identical(package, "pak")) stop("there is no package called 'pak'")
      real(package, ...)
    }, .package = "base")
  expect_error(
    Require:::pakDepsToPkgDT("aaa", which = "Imports", libPaths = .libPaths(), standAlone = FALSE, verbose = -2),
    "Please install pak (loadNamespace('pak') failed: there is no package called 'pak')", fixed = TRUE)
})

test_that("pakDepsToPkgDT asks pak for Suggests only when asked to, and for no GitHub ref under Require.noRemotes", {
  skip_if_not_installed("pak")
  lib <- withr::local_tempdir()
  withr::local_options(Require.noRemotes = FALSE)
  asked <- NULL
  ## pak resolves nothing: the packages asked for are what comes back
  local_mocked_bindings(pakDepsResolve = function(pkgsForPak, wh, ...) {
    asked <<- list(pkgs = pkgsForPak, wh = wh)
    NULL
  }, .package = "Require")
  deps <- function(pkgs, which = c("Depends", "Imports", "LinkingTo"))
    Require:::pakDepsToPkgDT(pkgs, which = which, libPaths = lib, standAlone = TRUE, verbose = -2)
  libPathsBefore <- .libPaths()

  out <- deps(c("acct/aaa@main", "bbb"))
  expect_identical(asked, list(pkgs = c("acct/aaa@main", "bbb"), wh = NA))
  expect_identical(out$packageFullName, c("acct/aaa@main", "bbb"))
  deps("bbb", which = c("Imports", "Suggests"))
  expect_identical(asked, list(pkgs = "bbb", wh = TRUE))

  withr::local_options(Require.noRemotes = TRUE)
  out <- deps(c("acct/aaa@main", "bbb"))
  expect_identical(asked$pkgs, c("aaa", "bbb"))
  expect_identical(out$packageFullName, c("aaa", "bbb"))

  ## only base packages: pak is not asked at all
  asked <- NULL
  out <- deps(c("stats", "utils"))
  expect_null(asked)
  expect_identical(NROW(out), 0L)
  expect_identical(.libPaths(), libPathsBefore)
})

# ---------------------------------------------------------------------------
# cloning
# ---------------------------------------------------------------------------
test_that("pakClonePackages leaves a package to be installed when its copy did not arrive", {
  from <- writeInstalledPak(withr::local_tempdir(), c(aaaR7 = "1.0.0", bbbR7 = "1.0.0"))
  to <- withr::local_tempdir()
  withr::local_options(Require.cloneFrom = from)
  env <- Require:::pakEnv()
  assign("pakResolvedVersionMap", c(aaaR7 = "1.0.0", bbbR7 = "1.0.0"), envir = env)
  assign("pakResolvedShaMap", character(), envir = env)
  withr::defer({
    suppressWarnings(rm(list = c("pakResolvedVersionMap", "pakResolvedShaMap"), envir = env))
    suppressWarnings(rm(list = "cloneCheckPending", envir = Require:::pkgEnv()))
  })
  copied <- NULL
  local_mocked_bindings(cloneCopies = function(cp, toLib) {
    copied <<- cp[["Package"]]
    file.copy(file.path(from, "aaaR7"), toLib, recursive = TRUE) # bbbR7's copy failed
  }, .package = "Require")
  plan <- data.table::data.table(Package = c("aaaR7", "bbbR7"), packageFullName = c("aaaR7", "bbbR7"),
                                 needInstall = Require:::.txtInstall, versionSpec = NA_character_,
                                 inequality = NA_character_)
  out <- Require:::pakClonePackages(plan, libPaths = to, verbose = -2)
  expect_identical(copied, c("aaaR7", "bbbR7"))
  expect_identical(out$needInstall, c(Require:::.txtDontInstall, Require:::.txtInstall))
  expect_identical(out$installResult, c("OK", NA))
  expect_identical(out$Version, c("1.0.0", NA))
})

# ---------------------------------------------------------------------------
# reading pak's output after a failure
# ---------------------------------------------------------------------------
test_that("extractBuildFailures finds no failed package in no output", {
  expect_identical(Require:::extractBuildFailures(character()), character())
  expect_identical(Require:::extractBuildFailures(c("", "")), character())
  expect_identical(Require:::extractBuildFailures("\033[31mx\033[39m Failed to build aaa 1.0.0 (1.2s)"), "aaa")
})

test_that("orderRefsByMissingDepEdges keeps the order given when the packages need one another", {
  msgs <- c("ERROR: dependency 'bbb' is not available for package 'aaa'",
            "ERROR: dependency 'aaa' is not available for package 'bbb'")
  expect_identical(Require:::orderRefsByMissingDepEdges(c("aaa", "bbb", "ccc"), msgs), c("ccc", "aaa", "bbb"))
  ## without the circle: the dependency first
  expect_identical(Require:::orderRefsByMissingDepEdges(c("aaa", "bbb", "ccc"), msgs[1]), c("bbb", "ccc", "aaa"))
})

test_that("extractInstallFailures gives the error before a failed lazy load as the reason, when there is one", {
  fails <- function(...) as.data.frame(Require:::extractInstallFailures(c(...)))
  out <- fails("x Failed to build aaa 1.0.0", "** byte-compile and prepare package for lazy loading",
               "Error in library(notThere) : there is no pkg called notThere",
               "ERROR: lazy loading failed for package 'aaa'")
  expect_identical(out$reason_type, "build-error")
  expect_identical(out$reason_brief,
                   "lazy loading failed: Error in library(notThere) : there is no pkg called notThere")
  expect_identical(out$reason_detail,
                   paste("Error in library(notThere) : there is no pkg called notThere",
                         "ERROR: lazy loading failed for package 'aaa'", sep = " | "))

  ## nothing before it says why
  out <- fails("x Failed to build aaa 1.0.0", "** byte-compile and prepare package for lazy loading",
               "ERROR: lazy loading failed for package 'aaa'")
  expect_identical(out$reason_brief, "lazy loading failed for package 'aaa'")
  expect_identical(out$reason_detail, "ERROR: lazy loading failed for package 'aaa'")
  ## all that pak printed is one line
  out <- fails("x Failed to build aaa 1.0.0: lazy loading failed for package 'aaa'")
  expect_identical(out$reason_brief, "x Failed to build aaa 1.0.0: lazy loading failed for package 'aaa'")
})

test_that("extractInstallFailures gives any other ERROR line as the reason, and skips a conflict that names no package", {
  out <- as.data.frame(Require:::extractInstallFailures(
    c("x Failed to build aaa 1.0.0", "* installing *source* package 'aaa' ...",
      "ERROR: configuration failed for package 'aaa'",
      "Error: Cannot install packages:", "* Conflicts: the lock file is out of date")))
  expect_identical(out, data.frame(package = "aaa", reason_type = "build-error",
                                   reason_brief = "configuration failed for package 'aaa'",
                                   reason_detail = "ERROR: configuration failed for package 'aaa'"))
})

test_that("reportInstallFailures prints each package not installed with its reason, from a data.frame too", {
  failures <- data.frame(package = "aaa", reason_type = "compile-error", reason_brief = "compilation failed",
                         reason_detail = "ERROR: compilation failed for package 'aaa'")
  printed <- capture.output(out <- withVisible(Require:::reportInstallFailures(failures, c("aaa", "bbb"), verbose = 0)))
  expect_false(out$visible)
  expect_s3_class(out$value, "data.table")
  expect_identical(out$value$package, c("aaa", "bbb"))
  expect_identical(out$value$reason_type, c("compile-error", "still-missing"))
  expect_match(printed, "=== Install summary: 2 package(s) not installed ===", fixed = TRUE, all = FALSE)
  expect_match(printed, "aaa +\\[compile-error *\\]  compilation failed", all = FALSE)
  expect_match(printed, "bbb +\\[still-missing *\\]  absent from project lib", all = FALSE)
})

# ---------------------------------------------------------------------------
# pak itself: where it is, and its subprocess
# ---------------------------------------------------------------------------
test_that(".pakLinkSource falls back on where the loaded pak came from", {
  skip_if_not_installed("pak")
  pakPath <- normalizePath(getNamespaceInfo(asNamespace("pak"), "path"))
  ## pak is loaded, but is not in any library R now searches
  local_mocked_bindings(find.package = function(...) character(0), .package = "base")
  expect_identical(Require:::.pakLinkSource(), pakPath)
  realInfo <- base::getNamespaceInfo
  local_mocked_bindings(
    getNamespaceInfo = function(ns, which) if (identical(ns, "pak")) stop("no such namespace") else realInfo(ns, which),
    .package = "base")
  expect_null(Require:::.pakLinkSource())
})

test_that("ensurePakInProjectLib does nothing without a library to put pak in", {
  for (out in list(withVisible(Require:::ensurePakInProjectLib()),
                   withVisible(Require:::ensurePakInProjectLib(character())),
                   withVisible(Require:::ensurePakInProjectLib("")))) {
    expect_false(out$value)
    expect_false(out$visible)
  }
})

test_that("ensurePakInProjectLib installs pak on Windows, where a copy does not work, and reports a failed install", {
  projLib <- withr::local_tempdir()
  installedTo <- NULL
  local_mocked_bindings(isWindows = function() TRUE,
                        .pakLinkSource = function() stop("pak is not copied on Windows"),
                        .package = "Require")
  ## pak is in no library, and is not loaded
  local_mocked_bindings(find.package = function(...) character(0), loadedNamespaces = function() character(0),
                        .package = "base")
  local_mocked_bindings(install.packages = function(pkgs, lib, ...) installedTo <<- c(pkgs, lib), .package = "utils")
  mess <- capture_messages(ok <- Require:::ensurePakInProjectLib(projLib, repos = c(CRAN = "https://cloud.r-project.org"),
                                                                 verbose = 1))
  expect_identical(installedTo, c("pak", projLib))
  expect_false(ok) # the install here put nothing in the library
  mess <- paste(mess, collapse = "")
  expect_match(mess, "pak not available on .libPaths()", fixed = TRUE)
  expect_match(mess, "Copying pak from another lib does not work on Windows", fixed = TRUE)
  expect_match(mess, "Installing pak fresh", fixed = TRUE)

  local_mocked_bindings(install.packages = function(...) stop("cannot open URL 'https://cloud.r-project.org/src/contrib/PACKAGES'"),
                        .package = "utils")
  mess <- capture_messages(ok <- Require:::ensurePakInProjectLib(projLib, verbose = 1))
  expect_false(ok)
  expect_match(mess, "ensurePakInProjectLib: install.packages('pak') failed: cannot open URL", fixed = TRUE, all = FALSE)
})

test_that("pakResetSubprocess kills pak's subprocess, and does nothing when pak or its record of one is not there", {
  skip_if_not_installed("pak")
  pkgData <- get("pkg_data", envir = asNamespace("pak"))
  had <- exists("remote", envir = pkgData, inherits = FALSE)
  old <- if (had) get("remote", envir = pkgData)
  withr::defer(if (had) assign("remote", old, envir = pkgData) else suppressWarnings(rm("remote", envir = pkgData)))
  killed <- 0
  assign("remote", envir = pkgData, structure(class = "r_session", list(
    interrupt = function() NULL, wait = function(...) NULL, kill = function() killed <<- killed + 1)))
  stillThere <- function() exists("remote", envir = pkgData, inherits = FALSE)

  local({
    localNotInstalled("pak")
    out <- withVisible(Require:::pakResetSubprocess())
    expect_null(out$value)
    expect_false(out$visible)
  })
  expect_identical(killed, 0)
  expect_true(stillThere())

  ## a pak that keeps no `pkg_data`
  local({
    real <- base::get
    local_mocked_bindings(
      get = function(x, ...) if (identical(x, "pkg_data")) stop("object 'pkg_data' not found") else real(x, ...),
      .package = "base")
    expect_null(Require:::pakResetSubprocess())
  })
  expect_identical(killed, 0)
  expect_true(stillThere())

  Require:::pakResetSubprocess()
  expect_identical(killed, 1)
  expect_false(stillThere())
})

# ---------------------------------------------------------------------------
# installing one at a time
# ---------------------------------------------------------------------------
test_that(".pakDropUnchangedFailures drops the refs that failed with the same packages installed, naming five at most", {
  memo <- Require:::.pakFailMemo()
  refs <- paste0("pkg", 1:7)
  Require:::.pakRecordFailures(memo, refs[1:6], installedNow = c("aaa", "bbb"))
  expect_identical(Require:::.pakDropUnchangedFailures(memo, character(), "aaa"), character())

  mess <- capture_messages(out <- Require:::.pakDropUnchangedFailures(memo, refs, c("bbb", "aaa"), verbose = 1))
  expect_identical(out, "pkg7")
  expect_match(mess, "skipping 6 ref(s) that already failed with no change in what is installed since: pkg1, pkg2, pkg3, pkg4, pkg5, ...",
               fixed = TRUE)
  mess <- capture_messages(out <- Require:::.pakDropUnchangedFailures(memo, refs[6:7], c("bbb", "aaa"), verbose = 1))
  expect_match(mess, "skipping 1 ref\\(s\\) .* since: pkg6\n$")
  ## something has been installed since: all are tried again
  expect_no_message(out <- Require:::.pakDropUnchangedFailures(memo, refs, c("aaa", "bbb", "ccc"), verbose = 1))
  expect_identical(out, refs)
})

test_that("pakSerialInstall returns the refs that failed, and says why when it is asked to", {
  lib <- withr::local_tempdir()
  repos <- c(CRAN = "https://cloud.r-project.org")
  expect_null(Require:::pakSerialInstall(character(), lib, repos, verbose = 0))

  asked <- character()
  local_mocked_bindings(
    pakResetSubprocess = function() invisible(),
    pakCall = function(expr, verbose) {
      ref <- eval(substitute(expr)[[2L]], envir = parent.frame())
      asked <<- c(asked, ref)
      message("i Building ", ref)
      if (ref == "aaa") return(invisible(writeInstalledPak(lib, c(aaa = "1.0.0"))))
      if (ref == "bbb") stop("ERROR: compilation failed for package 'bbb'\n", strrep("-", 5000))
      stop(structure(class = c("rlib_error", "error", "condition"),
                     list(message = "! error in pak subprocess", call = NULL)))
    }, .package = "Require")

  ## quiet: what pak says still goes to whoever is listening, and nothing is added
  res <- collectPak(Require:::pakSerialInstall(c("aaa", "bbb", "ccc"), lib, repos, verbose = 0))
  expect_identical(res$out, c("bbb", "ccc"))
  expect_identical(asked, c("aaa", "bbb", "ccc"))
  expect_identical(res$mess, paste0("i Building ", c("aaa", "bbb", "ccc"), "\n"))

  ## verbose = 3: the reason, when pak gave one, and the error as pak gave it, cut to 4000 characters
  reposBefore <- getOption("repos")
  res <- collectPak(Require:::pakSerialInstall(c("bbb", "ccc"), lib, repos = c(CRAN = "https://example.org"), verbose = 3))
  expect_identical(getOption("repos"), reposBefore)
  mess <- paste(res$mess, collapse = "")
  expect_match(mess, paste0("pakSerialInstall: ", Require:::.txtCouldNotBeInstalled,
                            ": bbb; ERROR: compilation failed for package 'bbb'\n"), fixed = TRUE)
  expect_match(mess, paste0("pakSerialInstall: ", Require:::.txtCouldNotBeInstalled, ": ccc\n"), fixed = TRUE)
  expect_match(mess, "pakSerialInstall raw error for bbb:\nError in .*-{100}\n\\.\\.\\.\\[truncated\\]\n")
  expect_match(mess, "pakSerialInstall raw error for ccc:\nError : ! error in pak subprocess\n", fixed = TRUE)
})

# ---------------------------------------------------------------------------
# pakInstallFiltered
# ---------------------------------------------------------------------------
## pakInstallFiltered() on `refs`, into an empty library, with pak::pak() replaced by
## `handler(refs, n, lib)`: it gets the refs of the n-th call, and stops or writes packages into `lib`.
installWith <- function(refs, handler, verbose = 1, strategy = "identify-and-defer", ..., envir = parent.frame()) {
  lib <- withr::local_tempdir(.local_envir = envir)
  withr::local_options(Require.cloneFrom = FALSE, Require.offlineMode = FALSE,
                       Require.pakInstallStrategy = strategy, .local_envir = envir)
  pe <- Require:::pakEnv()
  before <- ls(pe, all.names = TRUE)
  withr::defer(rm(list = setdiff(ls(pe, all.names = TRUE), before), envir = pe), envir = envir)
  calls <- list()
  local_mocked_bindings(
    pakCall = function(expr, verbose) {
      refs <- eval(substitute(expr)[[2L]], envir = parent.frame())
      calls[[length(calls) + 1L]] <<- refs
      handler(refs, length(calls), lib)
      invisible(NULL)
    },
    pakResetSubprocess = function() invisible(), # the real one kills pak's background R process
    pakGetArchive = function(pkg2, ...) pkg2,    # nothing is in the archive
    ..., .package = "Require", .env = envir)
  res <- collectPak(Require:::pakInstallFiltered(
    installPlanPak(refs), libPaths = lib, repos = c(CRAN = "https://cloud.r-project.org"),
    standAlone = TRUE, verbose = verbose))
  res$calls <- calls
  res$mess <- paste(res$mess, collapse = "")
  res
}
installRefs <- function(refs, n, lib) {
  b <- Require:::pakRefToBareName(refs)
  writeInstalledPak(lib, setNames(rep("1.0.0", length(b)), b))
}
notInstalledPak <- Require:::.txtCouldNotBeInstalled

test_that("pakInstallFiltered stops when pak is not installed", {
  localNotInstalled("pak")
  expect_error(Require:::pakInstallFiltered(installPlanPak("aaa"), libPaths = tempdir(), repos = getOption("repos"),
                                            standAlone = TRUE, verbose = -2), "Please install pak")
})

test_that("GitHub packages that installed are not installed again when the CRAN ones are tried once more", {
  skip_if_not_installed("pak")
  res <- installWith(c("acct/gh1", "cran1", "dropMe"), strategy = "original", verbose = 2,
                     pakErrorHandling = function(err, pkg, packages, ...) packages[!grepl("dropMe", packages)],
                     function(refs, n, lib) {
                       ## an error that says nothing
                       if (any(grepl("dropMe", refs))) stop("")
                       installRefs(refs, n, lib)
                     })
  expect_identical(res$calls[1:3], list("acct/gh1", c("any::cran1", "any::dropMe"), "any::cran1"))
  expect_identical(res$out$installResult, c("OK", "OK", notInstalledPak))
  ## no reason was given, so none is added
  expect_match(res$mess, paste0("pakRetryLoop: ", notInstalledPak, ": dropMe\n"), fixed = TRUE)
})

test_that("when the GitHub packages fail, theirs is the error that is acted on", {
  skip_if_not_installed("pak")
  seen <- NULL
  res <- installWith(c("acct/gh1", "cran1"), strategy = "original", verbose = 2,
                     pakErrorHandling = function(err, pkg, packages, ...) {
                       seen <<- c(seen, err)
                       packages
                     },
                     function(refs, n, lib) {
                       if (n == 1) stop("Can't find reference @main in GitHub repo acct/gh1.")
                       if (n == 2) stop("ERROR: compilation failed for package 'cran1'")
                       installRefs(refs, n, lib)
                     })
  expect_identical(res$calls[1:2], list("acct/gh1", "any::cran1"))
  expect_match(seen[1], "Can't find reference @main in GitHub repo acct/gh1", fixed = TRUE)
  expect_match(res$mess, paste0("pakRetryLoop: ", notInstalledPak,
                                ": gh1, cran1; Can't find reference @main in GitHub repo acct/gh1"), fixed = TRUE)
})

test_that("a pak error that says nothing is reported without a reason", {
  skip_if_not_installed("pak")
  res <- installWith("aaa", strategy = "original", verbose = 2, function(refs, n, lib) stop(""))
  expect_match(res$mess, paste0("pakRetryLoop: ", notInstalledPak, ": aaa\n"), fixed = TRUE)
  expect_identical(res$out$installResult, notInstalledPak)
  expect_match(res$warns, paste0("^", notInstalledPak, ": aaa"), all = FALSE)
})

test_that("a failure to read pak's error shows pak's error, cut short when very long, and no reason when pak gave none", {
  skip_if_not_installed("pak")
  parserFails <- function(...) stop("invalid regular expression")
  res <- installWith("aaa", strategy = "original", verbose = 0, pakErrorHandling = parserFails,
                     function(refs, n, lib) stop(""))
  expect_identical(res$warns[1], paste0(notInstalledPak, "; parser error: invalid regular expression"))

  res <- installWith("aaa", strategy = "original", verbose = 0, pakErrorHandling = parserFails,
                     function(refs, n, lib) stop("ERROR: compilation failed for package 'aaa'\n", strrep("-", 9000)))
  expect_identical(res$warns[1], paste0(notInstalledPak, "; parser error: invalid regular expression; ",
                                        "pak reason: ERROR: compilation failed for package 'aaa'"))
  expect_match(res$mess, "--- pak raw error \\(full\\) ---\nError in .+-{100}\n\\.\\.\\.\\[truncated\\]\n--- end pak raw error ---")
  expect_lt(nchar(res$mess), 9000)
})

test_that("more than five packages that fail to build are named five at most; one that waits for them is 'casualty'", {
  skip_if_not_installed("pak")
  bad <- paste0("bad", 1:6)
  res <- installWith(c(bad, "good"), function(refs, n, lib) {
    isBad <- Require:::pakRefToBareName(refs) %in% bad
    if (any(isBad) && length(refs) > 1)
      stop(paste0("x Failed to build ", Require:::pakRefToBareName(refs)[isBad], " 1.0.0", collapse = "\n"))
    installRefs(refs, n, lib)
  })
  expect_identical(res$calls[1:2], list(paste0("any::", c(bad, "good")), "any::good"))
  expect_match(res$mess, "iter 1: 6 culprit(s) deferred (bad1, bad2, bad3, bad4, bad5, ...); 1 cascade casualty queued",
               fixed = TRUE)
  expect_match(res$mess, "installing 6 deferred culprit(s) one at a time", fixed = TRUE)
  expect_identical(res$out$installResult, rep("OK", 7))
  expect_identical(res$warns, character())
})

test_that("a package that still fails alone, after another was installed, is tried once more and then reported", {
  skip_if_not_installed("pak")
  res <- installWith(c("bad1", "bad2", "good"), function(refs, n, lib) {
    b <- Require:::pakRefToBareName(refs)
    if ("bad2" %in% b) stop("x Failed to build bad2 1.0.0\nERROR: compilation failed for package 'bad2'")
    if ("bad1" %in% b && length(b) > 1) stop("x Failed to build bad1 1.0.0")
    installRefs(refs, n, lib)
  })
  expect_match(res$mess, "retry 1 -- re-attempting 1 still-missing culprit(s)", fixed = TRUE)
  expect_no_match(res$mess, "retry 2 --")
  ## bad2: with the others, alone, and alone again now that bad1 is there
  expect_identical(sum(vapply(res$calls, function(x) identical(x, "any::bad2"), logical(1))), 2L)
  expect_identical(res$out$installResult, c("OK", notInstalledPak, "OK"))
  expect_match(res$warns, paste0("^", notInstalledPak, ": bad2"), all = FALSE)
})

test_that("more than five packages looked for in the CRAN archive are named five at most", {
  skip_if_not_installed("pak")
  gone <- paste0("gone", 1:6)
  lookedUp <- character()
  res <- installWith(c(gone, "good"), verbose = 1,
                     pakGetArchive = function(pkg2, ...) {
                       lookedUp <<- c(lookedUp, pkg2)
                       pkg2
                     },
                     function(refs, n, lib) {
                       b <- Require:::pakRefToBareName(refs)
                       installRefs(refs[!b %in% gone], n, lib)
                       if (any(b %in% gone)) stop("! error in pak subprocess")
                     })
  expect_match(res$mess, "archive fallback: trying CRAN archive for 6 still-missing ref(s): gone1, gone2, gone3, gone4, gone5, ...\n",
               fixed = TRUE)
  expect_identical(sort(unique(lookedUp)), paste0("any::", gone))
  expect_identical(res$out$installResult, c(rep(notInstalledPak, 6), "OK"))

  res <- installWith(c("gone1", "good"), verbose = 1, function(refs, n, lib) {
    b <- Require:::pakRefToBareName(refs)
    installRefs(refs[!b %in% gone], n, lib)
    if (any(b %in% gone)) stop("! error in pak subprocess")
  })
  expect_match(res$mess, "archive fallback: trying CRAN archive for 1 still-missing ref(s): gone1\n", fixed = TRUE)
})

# ---------------------------------------------------------------------------
# follow-ups from round 6
# ---------------------------------------------------------------------------
test_that("doLoads sets require to FALSE in pkgDT for a package require() could not attach", {
  pkgDT <- loadsDT7("notInstalledR7")
  expect_warning(out <- Require:::doLoads(TRUE, pkgDT, libPaths = .Library, verbose = -2),
                 "will not be attached")
  expect_identical(out, c(notInstalledR7 = FALSE))
  ## Require() builds what it returns from pkgDT$require, not from what doLoads() returns:
  ## it was left TRUE, so Require() said TRUE for a package that was not attached
  expect_identical(pkgDT$require, FALSE)
})

test_that("setupOff follows its verbose argument", {
  withr::local_dir(withr::local_tempdir())
  writeLines("x <- 1", ".Rprofile")
  withr::local_options(Require.verbose = 1)
  expect_silent(setupOff(verbose = -1))
  withr::local_options(Require.verbose = -1)
  expect_message(setupOff(verbose = 1), "nothing to do")
})

test_that("clonablePackages deletes nothing from a library that holds a broken package", {
  lib <- withr::local_tempdir()
  dir.create(file.path(lib, "brokenPkg7", "Meta"), recursive = TRUE)
  writeLines(c("Package: brokenPkg7", "Version: 1.0.0"), file.path(lib, "brokenPkg7", "DESCRIPTION"))
  writeLines("not an rds file", file.path(lib, "brokenPkg7", "Meta", "package.rds"))
  ## e.g. another process installing into this library right now
  dir.create(file.path(lib, "00LOCK-otherPkg7"))
  out <- Require:::clonablePackages(lib, c("brokenPkg7", "otherPkg7"))
  expect_identical(nrow(out), 0L)
  expect_true(dir.exists(file.path(lib, "brokenPkg7")))
  expect_true(dir.exists(file.path(lib, "00LOCK-otherPkg7")))
})

test_that("pakPkgDep gives up when the archive refs it added for a dependency fail again", {
  archive <- "url::https://cloud.r-project.org/src/contrib/Archive/zzz/zzz_2.0.0.tar.gz"
  log <- localFakePkgDeps(
    function(refs, dependencies, n) {
      ## it asked again and again, for ever
      if (n > 6) return(pkgDepsResult(list(aaa = character())))
      stop("Can't find package called zzz.")
    },
    pakGetArchive = function(pkg2, packages, whRm, ...) c(packages, archive))
  out <- pakPkgDepOf("aaa")
  expect_identical(lapply(log$calls, `[[`, "refs"), list("aaa", c("aaa", archive)))
  expect_identical(out, list(aaa = character()))
})
