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

# ---------------------------------------------------------------------------
# GitHub downloads, with the network mocked
# ---------------------------------------------------------------------------
## A DESCRIPTION of more than 100 bytes: smaller cached files are treated as failed downloads.
fakeDESCRIPTION <- function(pkg, version) {
  paste0(c(paste0("Package: ", pkg), paste0("Version: ", version), "Title: A Fake Package For Tests",
           "Description: Long enough to be more than one hundred bytes on disk, so it is kept.",
           "License: GPL-3"), collapse = "\n")
}

## Stands in for utils::download.file(). `content` is a list of text (or raw) to write, named by
## a regular expression for the url; any other url fails as a 404 does. `seen$urls` records
## every url asked for.
fakeDownloadFile <- function(content, seen = new.env()) {
  seen$urls <- character()
  function(url, destfile, ...) {
    seen$urls <- c(seen$urls, url)
    hit <- names(content)[vapply(names(content), grepl, logical(1), x = url)]
    if (!length(hit)) stop("cannot open URL '", url, "'")
    if (is.raw(content[[hit[1]]])) {
      writeBin(content[[hit[1]]], destfile)
    } else {
      cat(content[[hit[1]]], file = destfile)
    }
    0L
  }
}

## No token, no GITHUB_PAT, an empty Require cache, and nothing that looks at the internet.
localNoGitHubAccess <- function(envir = parent.frame()) {
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir(.local_envir = envir),
                      GITHUB_PAT = NA, GITHUB_TOKEN = NA, .local_envir = envir)
  withr::local_options(Require.verbose = -2, Require.offlineMode = FALSE, .local_envir = envir)
  local_mocked_bindings(getGitCredsToken = function() NULL, internetExists = function(...) TRUE,
                        urlExists = function(...) TRUE, .package = "Require", .env = envir)
}

test_that("dlGitHubFile downloads each DESCRIPTION once and then uses the cached file", {
  localNoGitHubAccess()
  seen <- new.env()
  local_mocked_bindings(
    download.file = fakeDownloadFile(seen = seen, list(
      "acct/pkgA/dev/DESCRIPTION" = fakeDESCRIPTION("pkgA", "1.2.3"),
      "acct/pkgB/master/DESCRIPTION" = fakeDESCRIPTION("pkgB", "0.5.0"))),
    .package = "Require")

  out <- Require:::dlGitHubFile(c("acct/pkgA@dev", "acct/pkgB@master"))
  expect_identical(out$Package, c("pkgA", "pkgB"))
  expect_identical(basename(out$DESCFile), c("acct_pkgA_dev_DESCRIPTION", "acct_pkgB_HEAD_DESCRIPTION"))
  expect_identical(normPath(dirname(out$DESCFile)), rep(unname(normPath(Require:::RequireGitHubCacheDir())), 2))
  expect_identical(Require:::DESCRIPTIONFileVersionV(out$DESCFile), c("1.2.3", "0.5.0"))
  expect_length(seen$urls, 2)
  expect_match(seen$urls[1], "raw.githubusercontent.com/acct/pkgA/dev/DESCRIPTION", fixed = TRUE)

  ## second call: nothing is downloaded
  seen$urls <- character()
  out2 <- Require:::dlGitHubFile(c("acct/pkgA@dev", "acct/pkgB@master"))
  expect_identical(out2$DESCFile, out$DESCFile)
  expect_identical(seen$urls, character())

  ## nothing asked for, nothing done
  expect_identical(Require:::dlGitHubFile(character()), character())
})

test_that("dlGitHubFile downloads a cached (HEAD) package again when not called from Require", {
  ## regression: this stopped with "use of NULL environment is defunct"
  localNoGitHubAccess()
  seen <- new.env()
  local_mocked_bindings(
    download.file = fakeDownloadFile(seen = seen, list(
      "acct/pkgA/dev/DESCRIPTION" = fakeDESCRIPTION("pkgA", "1.2.3"))),
    .package = "Require")
  dt <- function() Require:::checkHEAD(toPkgDTFull("acct/pkgA@dev (HEAD)"))

  out <- Require:::dlGitHubFile(dt())
  expect_length(seen$urls, 1)
  out <- Require:::dlGitHubFile(dt())
  expect_length(seen$urls, 2)
  expect_true(file.exists(out$DESCFile))
})

test_that("dlGitHubFile, inside Require, downloads a (HEAD) package once per call to Require", {
  localNoGitHubAccess()
  seen <- new.env()
  local_mocked_bindings(
    download.file = fakeDownloadFile(seen = seen, list(
      "acct/pkgA/dev/DESCRIPTION" = fakeDESCRIPTION("pkgA", "1.2.3"))),
    .package = "Require")
  dt <- function() Require:::checkHEAD(toPkgDTFull("acct/pkgA@dev (HEAD)"))
  Require:::dlGitHubFile(dt())
  expect_length(seen$urls, 1)

  ## `stRequire` is the start time of the Require() call that dlGitHubFile is running in
  inRequire <- function(stRequire) Require:::dlGitHubFile(dt())
  ## cached before this Require() started: download again
  inRequire(Sys.time() + 100)
  expect_length(seen$urls, 2)
  ## cached during this Require(): keep
  inRequire(Sys.time() - 100)
  expect_length(seen$urls, 2)
})

test_that("dlGitHubFile refreshes exactly the cached files that are (HEAD) or too old", {
  localNoGitHubAccess()
  seen <- new.env()
  local_mocked_bindings(
    download.file = fakeDownloadFile(seen = seen, list(
      "acct/pkgA/dev/DESCRIPTION" = fakeDESCRIPTION("pkgA", "1.2.3"),
      "acct/pkgB/master/DESCRIPTION" = fakeDESCRIPTION("pkgB", "0.5.0"))),
    .package = "Require")
  asked <- function(pkgs) {
    seen$urls <- character()
    Require:::dlGitHubFile(Require:::checkHEAD(toPkgDTFull(pkgs)))
    basename(dirname(dirname(seen$urls))) # the repository
  }
  expect_identical(asked(c("acct/pkgA@dev", "acct/pkgB@master")), c("pkgA", "pkgB"))

  ## both cached files meet their requirement
  expect_identical(asked(c("acct/pkgA@dev (>= 1.0.0)", "acct/pkgB@master (>= 0.1.0)")), character())
  ## one does not
  expect_identical(asked(c("acct/pkgA@dev (>= 5.0.0)", "acct/pkgB@master (>= 0.1.0)")), "pkgA")
  expect_identical(asked(c("acct/pkgB@master (>= 7.0)", "acct/pkgA@dev")), "pkgB")
  ## (HEAD) next to a requirement that is met: only the (HEAD) one
  expect_identical(asked(c("acct/pkgA@dev (HEAD)", "acct/pkgB@master (>= 0.1.0)")), "pkgA")
  expect_identical(asked(c("acct/pkgA@dev (>= 1.0.0)", "acct/pkgB@master (HEAD)")), "pkgB")
  ## (HEAD) next to a requirement that is not met: both
  expect_identical(asked(c("acct/pkgA@dev (>= 9.0.0)", "acct/pkgB@master (HEAD)")), c("pkgA", "pkgB"))
  expect_identical(asked(c("acct/pkgA@dev (HEAD)", "acct/pkgB@master (HEAD)")), c("pkgA", "pkgB"))

  ## offline: cached files are used as they are
  withr::local_options(Require.offlineMode = TRUE)
  expect_identical(asked(c("acct/pkgA@dev (>= 9.0.0)", "acct/pkgB@master (HEAD)")), character())
})

## The bytes of a zip as GitHub serves a repository: one top folder, here `top`, holding a
## package (in `subFolder`, if given) and a README.
fakeRepoZip <- function(top, pkg, subFolder = NULL) {
  d <- withr::local_tempdir()
  pkgDir <- if (is.null(subFolder)) file.path(d, top) else file.path(d, top, subFolder)
  dir.create(file.path(pkgDir, "R"), recursive = TRUE)
  cat(fakeDESCRIPTION(pkg, "0.0.1"), file = file.path(pkgDir, "DESCRIPTION"))
  writeLines("f <- function() 1", file.path(pkgDir, "R", "f.R"))
  writeLines("readme", file.path(d, top, "README.md"))
  z <- file.path(d, "repo.zip")
  withr::with_dir(d, utils::zip(z, top, flags = "-rq"))
  readBin(z, "raw", file.size(z))
}

test_that("downloadRepo unzips a repository into a folder named after it", {
  skip_if(!nzchar(Sys.which("zip")), "no zip program")
  localNoGitHubAccess()
  seen <- new.env()
  local_mocked_bindings(
    download.file = fakeDownloadFile(seen = seen, list(
      "acct/repoA/archive/main.zip" = fakeRepoZip("repoA-abc123", "repoA"))),
    .package = "Require")
  dest <- file.path(withr::local_tempdir(), "new", "dir")

  ## regression: `subFolder` could not be left out ("argument "subFolder" is missing")
  out <- Require:::downloadRepo("acct/repoA@master", destDir = dest)
  expect_identical(normPath(out), normPath(file.path(dest, "repoA")))
  ## the folder in the zip has the commit in its name; the zip itself is removed
  expect_identical(sort(dir(dest, recursive = TRUE)),
                   c("repoA/DESCRIPTION", "repoA/R/f.R", "repoA/README.md"))
  ## master was asked for, did not exist, so main was used
  expect_match(seen$urls, "github.com/acct/repoA/archive/", fixed = TRUE)
  expect_identical(basename(seen$urls), c("master.zip", "main.zip"))

  ## it is there already
  expect_error(Require:::downloadRepo("acct/repoA@master", destDir = dest), "directory already exists")
  writeLines("stale", file.path(dest, "repoA", "stale.txt"))
  out <- Require:::downloadRepo("acct/repoA@master", destDir = dest, overwrite = TRUE)
  expect_false(file.exists(file.path(dest, "repoA", "stale.txt")))
  expect_true(file.exists(file.path(dest, "repoA", "DESCRIPTION")))

  ## a name on the repository is the folder name to use; main is tried first when asked for
  dest2 <- withr::local_tempdir()
  seen$urls <- character()
  expect_message(out <- Require:::downloadRepo(c(MyPkg = "acct/repoA@main"), subFolder = NA,
                                               destDir = dest2, verbose = 2),
                 "downloaded and placed in")
  expect_identical(basename(seen$urls), "main.zip")
  expect_identical(normPath(out), normPath(file.path(dest2, "MyPkg")))
  expect_identical(sort(dir(dest2, recursive = TRUE)),
                   c("MyPkg/DESCRIPTION", "MyPkg/R/f.R", "MyPkg/README.md"))
})

test_that("downloadRepo keeps only the package when it is in a subfolder of the repository", {
  skip_if(!nzchar(Sys.which("zip")), "no zip program")
  localNoGitHubAccess()
  local_mocked_bindings(
    download.file = fakeDownloadFile(list(
      "acct/repoS/archive/dev.zip" = fakeRepoZip("repoS-abc", "subPkg", subFolder = "pkgs/subPkg"))),
    .package = "Require")

  dest <- withr::local_tempdir()
  out <- Require:::downloadRepo(c(subPkg = "acct/repoS/pkgs/subPkg@dev"), subFolder = "pkgs/subPkg",
                                destDir = dest)
  expect_identical(normPath(out), normPath(file.path(dest, "subPkg")))
  expect_identical(sort(dir(file.path(dest, "subPkg"), recursive = TRUE)), c("DESCRIPTION", "R/f.R"))

  ## without a subfolder the whole repository is kept
  dest2 <- withr::local_tempdir()
  Require:::downloadRepo("acct/repoS@dev", subFolder = NA, destDir = dest2)
  expect_identical(sort(dir(dest2, recursive = TRUE)),
                   c("repoS/README.md", "repoS/pkgs/subPkg/DESCRIPTION", "repoS/pkgs/subPkg/R/f.R"))
})

test_that("downloadRepo warns, and makes no folder, when the repository cannot be downloaded", {
  ## SpaDES.project relies on these two warnings
  localNoGitHubAccess()
  local_mocked_bindings(download.file = fakeDownloadFile(list()), .package = "Require")
  dest <- withr::local_tempdir()
  for (repo in c("acct/gone@dev", "acct/gone@main")) {
    warns <- capture_warnings(out <- Require:::downloadRepo(repo, subFolder = NA, destDir = dest))
    expect_match(warns, "extracting from zip file|No such file or directory")
    expect_false(dir.exists(file.path(dest, "gone")))
  }
})

test_that(".downloadFileMasterMainAuth with a GITHUB_PAT puts it in the url but not in what it returns", {
  localNoGitHubAccess()
  withr::local_envvar(GITHUB_PAT = "ghp_SECRET")
  ## the two "you are using GITHUB_PAT" messages are once per session: put that state back after
  pe <- Require:::pkgEnv()
  hadGHPmessage <- get0(Require:::.txtPkgHasGHP, envir = pe)
  if (!is.null(hadGHPmessage)) rm(list = Require:::.txtPkgHasGHP, envir = pe)
  oldGitHubMessage <- Require:::GitHubMessage
  utils::assignInNamespace("GitHubMessage", 0, ns = "Require")
  withr::defer({
    suppressWarnings(rm(list = Require:::.txtPkgHasGHP, envir = pe))
    if (!is.null(hadGHPmessage)) assign(Require:::.txtPkgHasGHP, hadGHPmessage, envir = pe)
    utils::assignInNamespace("GitHubMessage", oldGitHubMessage, ns = "Require")
  })
  seen <- new.env()
  local_mocked_bindings(
    download.file = fakeDownloadFile(seen = seen, list("/dev/DESCRIPTION" = "dev file", "/main/" = "main file")),
    .package = "Require")
  d <- withr::local_tempdir()

  mess <- capture_messages(
    out <- Require:::.downloadFileMasterMainAuth("https://raw.githubusercontent.com/acct/repo/dev/DESCRIPTION",
                                                 file.path(d, "sub", "f1"), verbose = 2))
  expect_match(mess, "Using GITHUB_PAT to access files on GitHub", all = FALSE)
  expect_match(mess, "newer way to store git credentials", all = FALSE)
  expect_identical(readLines(file.path(d, "sub", "f1"), warn = FALSE), "dev file")
  expect_identical(seen$urls, "https://ghp_SECRET:@raw.githubusercontent.com/acct/repo/dev/DESCRIPTION")
  ## regression: the result was named by the url with the token in it
  expect_identical(names(out), "https://raw.githubusercontent.com/acct/repo/dev/DESCRIPTION")

  ## both messages are once per session
  seen$urls <- character()
  expect_no_message(
    out <- Require:::.downloadFileMasterMainAuth("https://raw.githubusercontent.com/acct/repo/master/DESCRIPTION",
                                                 file.path(d, "f2"), need = "master", verbose = 2))
  ## master does not exist, so main is tried
  expect_length(seen$urls, 2)
  expect_match(seen$urls[1], "ghp_SECRET:@raw.githubusercontent.com/acct/repo/master/DESCRIPTION", fixed = TRUE)
  expect_match(seen$urls[2], "ghp_SECRET:@raw.githubusercontent.com/acct/repo/+main/DESCRIPTION")
  expect_identical(readLines(file.path(d, "f2"), warn = FALSE), "main file")
  expect_no_match(names(out), "ghp_SECRET")

  ## a file that is not there: tried with the token, then without; the token is not in the message
  seen$urls <- character()
  mess <- capture_messages(
    out <- Require:::.downloadFileMasterMainAuth("https://raw.githubusercontent.com/acct/repo/gone/DESCRIPTION",
                                                 file.path(d, "f3"), verbose = 2))
  expect_identical(seen$urls, c("https://ghp_SECRET:@raw.githubusercontent.com/acct/repo/gone/DESCRIPTION",
                                "https://raw.githubusercontent.com/acct/repo/gone/DESCRIPTION"))
  expect_false(file.exists(file.path(d, "f3")))
  expect_no_match(c(mess, names(out)), "ghp_SECRET")
})
