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

  ## a one-part version is a version: it stopped in package_version()
  expect_identical(tr(c("a (>=3)", "a (>=2)")), "a (>=3)")
  expect_identical(tr(c("a (>=2)", "a (>=3.1)")), "a (>=3.1)")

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
      ## @master is asked for as HEAD, which GitHub serves as the default branch
      "acct/pkgB/HEAD/DESCRIPTION" = fakeDESCRIPTION("pkgB", "0.5.0"))),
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
      ## @master is asked for as HEAD, which GitHub serves as the default branch
      "acct/pkgB/HEAD/DESCRIPTION" = fakeDESCRIPTION("pkgB", "0.5.0"))),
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

test_that("downloadRepo returns the download error, and makes no folder, when the repository cannot be downloaded", {
  localNoGitHubAccess()
  seen <- new.env()
  local_mocked_bindings(download.file = fakeDownloadFile(seen = seen, list()), .package = "Require")
  dest <- withr::local_tempdir()
  for (repo in c("acct/gone@dev", "acct/gone@main")) {
    ## it no longer goes on to unzip a file that is not there (two warnings SpaDES.project filtered out)
    expect_no_warning(out <- Require:::downloadRepo(repo, subFolder = NA, destDir = dest))
    expect_s3_class(out, "try-error")
    expect_match(out, "cannot open URL")
    expect_false(dir.exists(file.path(dest, "gone")))
  }
  ## main and master were each tried twice (the retry now runs)
  expect_identical(sum(grepl("archive/main.zip", seen$urls)), 2L)
  expect_identical(sum(grepl("archive/master.zip", seen$urls)), 2L)
})

test_that("masterMainHEAD tries the other of main and master, and leaves HEAD and other names alone", {
  u <- function(br, repo = "repo") paste0("https://raw.githubusercontent.com/acct/", repo, "/", br, "/DESCRIPTION")
  ## no `//main/`: the slash before master was not part of the match
  expect_identical(Require:::masterMainHEAD(u("master"), "master"), c(u("master"), u("main")))
  expect_identical(Require:::masterMainHEAD(u("main"), "master"), c(u("main"), u("master")))
  expect_identical(Require:::masterMainHEAD("https://github.com/acct/repo/archive/main.zip", "master"),
                   c("https://github.com/acct/repo/archive/main.zip", "https://github.com/acct/repo/archive/master.zip"))
  ## a repository whose name starts with "main" is not a main branch
  expect_identical(Require:::masterMainHEAD(u("dev", "mainstream"), "master"), u("dev", "mainstream"))
  expect_false(grepl(Require:::masterMainGrep, u("dev", "mainstream")))
  ## HEAD is the default branch, whatever it is called: it was turned into master, and main never tried
  expect_identical(Require:::masterMainHEAD(u("HEAD"), "master"), u("HEAD"))
})

test_that(".downloadFileMasterMainAuth keeps the error when neither main nor master can be downloaded", {
  localNoGitHubAccess()
  seen <- new.env()
  local_mocked_bindings(download.file = fakeDownloadFile(seen = seen, list()), .package = "Require")
  out <- Require:::.downloadFileMasterMainAuth("https://raw.githubusercontent.com/acct/repo/main/DESCRIPTION",
                                               destfile = withr::local_tempfile(), need = "master")
  ## SpaDES.project's getModule() looks for a try-error in out[[1]]
  expect_s3_class(out[[1]], "try-error")
  expect_length(seen$urls, 4) # main, master, and both again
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
  ## and the whole thing once more: a failed download is now a try-error, so the retry runs
  expect_identical(seen$urls, rep(c("https://ghp_SECRET:@raw.githubusercontent.com/acct/repo/gone/DESCRIPTION",
                                    "https://raw.githubusercontent.com/acct/repo/gone/DESCRIPTION"), 2))
  expect_false(file.exists(file.path(d, "f3")))
  expect_s3_class(out[[1]], "try-error")
  expect_no_match(c(mess, names(out), unlist(out)), "ghp_SECRET")
})

## A curl::curl_fetch_memory() response, as much of one as Require reads.
fakeResponse <- function(url, body, status = 200L) {
  list(url = url, status_code = status, content = charToRaw(body))
}

test_that(".downloadFileMasterMainAuth with a token goes through curlGETauth", {
  skip_if_not_installed("curl")
  skip_if_not_installed("gitcreds")
  localNoGitHubAccess()
  asked <- character()
  local_mocked_bindings(
    getGitCredsToken = function() "token abc",
    curlGETauth = function(url, token, ...) {
      asked <<- c(asked, url)
      expect_identical(token, "token abc")
      if (grepl("/main/|/dev/", url)) fakeResponse(url, "the file") else fakeResponse(url, "404: Not Found", 404L)
    },
    download.file = function(...) stop("download.file should not be used with a token"),
    .package = "Require")
  d <- withr::local_tempdir()

  ## master is a 404, so main is used
  out <- Require:::.downloadFileMasterMainAuth("https://raw.githubusercontent.com/acct/repo/master/DESCRIPTION",
                                               file.path(d, "new", "f1"), need = "master")
  expect_length(asked, 2)
  expect_match(asked[2], "acct/repo/+main/DESCRIPTION")
  expect_identical(names(out), asked[2])
  expect_identical(readLines(file.path(d, "new", "f1"), warn = FALSE), "the file")

  ## any other branch: one request
  asked <- character()
  out <- Require:::.downloadFileMasterMainAuth("https://raw.githubusercontent.com/acct/repo/dev/DESCRIPTION",
                                               file.path(d, "f2"), need = "master")
  expect_identical(asked, "https://raw.githubusercontent.com/acct/repo/dev/DESCRIPTION")
  expect_identical(readLines(file.path(d, "f2"), warn = FALSE), "the file")

  ## a 404 on another branch is written as GitHub sent it; the callers look for it
  out <- Require:::.downloadFileMasterMainAuth("https://raw.githubusercontent.com/acct/repo/gone/DESCRIPTION",
                                               file.path(d, "f3"), need = "master")
  expect_identical(readLines(file.path(d, "f3"), warn = FALSE), "404: Not Found")

  ## one url at a time, unless they are the master and main of one file
  expect_error(Require:::.downloadFileMasterMainAuth(c("https://x/a/b/dev/D", "https://x/a/c/dev/D"),
                                                     file.path(d, "f4")), "not vectorized")

  ## no connection: nothing written, no error
  local_mocked_bindings(curlGETauth = function(...) stop("Could not resolve host: github.com"),
                        .package = "Require")
  capture.output(type = "message",
    out <- Require:::.downloadFileMasterMainAuth("https://raw.githubusercontent.com/acct/repo/dev/DESCRIPTION",
                                          file.path(d, "f5"), need = "master"))
  expect_false(file.exists(file.path(d, "f5")))
})

test_that("curlGETauth sends the token, and tries without it on bad credentials or a 404", {
  skip_if_not_installed("curl")
  calls <- list() # the headers each request was given
  answers <- list()
  local_mocked_bindings(
    handle_setheaders = function(handle, ...) {
      headers <<- list(...)
      invisible(TRUE)
    },
    curl_fetch_memory = function(url, handle = NULL) {
      calls[[length(calls) + 1]] <<- headers
      headers <<- list() # each request has its own handle
      answers[[length(calls)]]
    },
    .package = "curl")
  headers <- list()
  hasAuth <- function() vapply(calls, function(x) "Authorization" %in% names(x), logical(1))
  u <- "https://api.github.com/repos/acct/repo"

  answers <- list(fakeResponse(u, "ok"))
  out <- Require:::curlGETauth(u, "token abc", verbose = -2)
  expect_identical(rawToChar(out$content), "ok")
  expect_identical(hasAuth(), TRUE)
  expect_identical(calls[[1]][["Authorization"]], "token abc")

  ## no token: one plain request
  calls <- list(); headers <- list()
  out <- Require:::curlGETauth(u, NULL, verbose = -2)
  expect_identical(hasAuth(), FALSE)

  ## a 404 with the token: again without
  calls <- list()
  answers <- list(fakeResponse(u, "Not Found", 404L), fakeResponse(u, "public"))
  out <- Require:::curlGETauth(u, "token abc", verbose = -2)
  expect_identical(hasAuth(), c(TRUE, FALSE))
  expect_identical(rawToChar(out$content), "public")

  ## an expired token: says so, and tries without
  calls <- list()
  answers <- list(fakeResponse(u, '{"message":"Bad credentials"}', 401L), fakeResponse(u, "public"))
  expect_message(out <- Require:::curlGETauth(u, "token abc", verbose = 1),
                 "Git credentials do not work for this url")
  expect_identical(hasAuth(), c(TRUE, FALSE))
  expect_identical(rawToChar(out$content), "public")
})

## An httr response, as much of one as Require reads.
fakeHttrResponse <- function(url, body, status = 200L) {
  structure(list(url = url, status_code = status,
                 headers = structure(list(`content-type` = "text/plain; charset=utf-8"),
                                     class = c("insensitive", "list")),
                 content = charToRaw(body)), class = "response")
}

test_that("GETWauthThenNonAuth sends the token, and tries without it on bad credentials or a 404", {
  skip_if_not_installed("httr")
  calls <- list()
  answers <- list()
  local_mocked_bindings(
    GET = function(url, config = list(), ...) {
      calls[[length(calls) + 1]] <<- config
      answers[[length(calls)]]
    },
    .package = "httr")
  hasAuth <- function() vapply(calls, function(x) "Authorization" %in% names(x$headers), logical(1))
  u <- "https://api.github.com/repos/acct/repo"

  answers <- list(fakeHttrResponse(u, "ok"))
  out <- Require:::GETWauthThenNonAuth(u, "token abc", verbose = -2)
  expect_identical(rawToChar(out$content), "ok")
  expect_identical(hasAuth(), TRUE)
  expect_identical(calls[[1]]$headers[["Authorization"]], "token abc")

  ## no token: one plain request
  calls <- list()
  out <- Require:::GETWauthThenNonAuth(u, NULL, verbose = -2)
  expect_identical(hasAuth(), FALSE)

  ## a 404 with the token: again without
  calls <- list()
  answers <- list(fakeHttrResponse(u, "Not Found", 404L), fakeHttrResponse(u, "public"))
  out <- Require:::GETWauthThenNonAuth(u, "token abc", verbose = -2)
  expect_identical(hasAuth(), c(TRUE, FALSE))
  expect_identical(rawToChar(out$content), "public")

  ## an expired token: says so, and tries without
  calls <- list()
  answers <- list(fakeHttrResponse(u, '{"message":"Bad credentials"}', 401L), fakeHttrResponse(u, "public"))
  expect_message(out <- Require:::GETWauthThenNonAuth(u, "token abc", verbose = 1),
                 "Git credentials do not work for this url")
  expect_identical(hasAuth(), c(TRUE, FALSE))
  expect_identical(rawToChar(out$content), "public")
})

## What api.github.com/repos/<acct>/<repo>/git/refs sends, for branches given as c(name = sha).
fakeGitRefs <- function(branches) {
  paste0("[", paste0(
    '{"ref":"refs/heads/', names(branches), '","node_id":"x",',
    '"url":"https://api.github.com/repos/acct/repo/git/refs/heads/', names(branches), '",',
    '"object":{"sha":"', branches, '","type":"commit",',
    '"url":"https://api.github.com/repos/acct/repo/git/commits/', branches, '"}}', collapse = ","), "]")
}

test_that(".downloadFileMasterMainAuth with a token writes what curl fetched, and falls back on bad credentials, a 404 or no host", {
  skip_if_not_installed("curl")
  skip_if_not_installed("gitcreds")
  localNoGitHubAccess()
  sent <- list() # url and whether it carried the token, per request
  headers <- list()
  answer <- function(url) fakeResponse(url, "the file")
  local_mocked_bindings(
    handle_setheaders = function(handle, ...) {
      headers <<- list(...)
      invisible(TRUE)
    },
    curl_fetch_memory = function(url, handle = NULL) {
      sent[[length(sent) + 1]] <<- list(url = url, auth = "Authorization" %in% names(headers))
      headers <<- list()
      answer(url)
    },
    .package = "curl")
  local_mocked_bindings(getGitCredsToken = function() "token abc",
                        download.file = function(...) stop("download.file should not be used with a token"),
                        .package = "Require")
  d <- withr::local_tempdir()
  authSeq <- function() vapply(sent, `[[`, logical(1), "auth")
  dev <- "https://raw.githubusercontent.com/acct/repo/dev/DESCRIPTION"

  ## a success writes the file, bytes as sent
  Require:::.downloadFileMasterMainAuth(dev, file.path(d, "f1"), need = "master", verbose = -2)
  expect_identical(authSeq(), TRUE)
  expect_identical(readLines(file.path(d, "f1"), warn = FALSE), "the file")

  ## bad credentials: the request is repeated without the header, and that answer is written
  sent <- list()
  answer <- function(url) if (length(sent) == 1) fakeResponse(url, '{"message":"Bad credentials"}', 401L) else
    fakeResponse(url, "public file")
  Require:::.downloadFileMasterMainAuth(dev, file.path(d, "f2"), need = "master", verbose = -2)
  expect_identical(authSeq(), c(TRUE, FALSE))
  expect_identical(readLines(file.path(d, "f2"), warn = FALSE), "public file")

  ## a 404 on master: retried without the token, then main is tried
  sent <- list()
  master <- "https://raw.githubusercontent.com/acct/repo/master/DESCRIPTION"
  answer <- function(url) if (grepl("/master/", url)) fakeResponse(url, "Not Found", 404L) else
    fakeResponse(url, "from main")
  out <- Require:::.downloadFileMasterMainAuth(master, file.path(d, "f3"), need = "master", verbose = -2)
  expect_identical(authSeq(), c(TRUE, FALSE, TRUE))
  expect_match(sent[[3]]$url, "/main/")
  expect_identical(readLines(file.path(d, "f3"), warn = FALSE), "from main")

  ## a host that cannot be resolved: no file, an error to the caller (the second round finds offline mode on), and offline mode
  sent <- list()
  answer <- function(url) stop("Could not resolve host: raw.githubusercontent.com")
  local_mocked_bindings(internetExists = function(...) FALSE, .package = "Require")
  capture.output(type = "message",
    out <- Require:::.downloadFileMasterMainAuth(dev, file.path(d, "f4"), need = "master", verbose = -2))
  expect_false(file.exists(file.path(d, "f4")))
  expect_s3_class(out[[1]], "try-error")
  expect_true(getOption("Require.offlineMode"))
})

## What api.github.com/repos/<acct>/<repo>/git/refs sends, for branches given as c(name = sha).
fakeGitRefs <- function(branches) {
  paste0("[", paste0(
    '{"ref":"refs/heads/', names(branches), '","node_id":"x",',
    '"url":"https://api.github.com/repos/acct/repo/git/refs/heads/', names(branches), '",',
    '"object":{"sha":"', branches, '","type":"commit",',
    '"url":"https://api.github.com/repos/acct/repo/git/commits/', branches, '"}}', collapse = ","), "]")
}

test_that("getSHAfromGitHub reads the commit of a branch from the repository's git refs", {
  localNoGitHubAccess()
  shaMain <- strrep("a", 40)
  shaDev <- strrep("b", 40)
  seen <- new.env()
  local_mocked_bindings(
    download.file = fakeDownloadFile(seen = seen, list(
      "repos/acct/repo/git/refs" = fakeGitRefs(c(main = shaMain, development = shaDev)),
      "repos/acct/old/git/refs" = fakeGitRefs(c(master = shaDev)),
      "repos/acct/private/git/refs" = '{"message":"Not Found","documentation_url":"x"}')),
    .package = "Require")
  f <- Require:::getSHAfromGitHub

  expect_identical(f("acct", "repo", "development"), shaDev)
  expect_identical(seen$urls, "https://api.github.com/repos/acct/repo/git/refs?per_page=100&page=1")
  ## the list of refs is kept for a minute: no second download
  expect_identical(f("acct", "repo", "main"), shaMain)
  expect_length(seen$urls, 1)
  ## master, main and HEAD all mean whichever of master and main the repository has
  expect_identical(f("acct", "repo", "master"), shaMain)
  expect_identical(f("acct", "repo", "HEAD"), shaMain)
  expect_identical(f("acct", "old", "main"), shaDev)
  ## a commit is its own answer
  expect_identical(f("acct", "repo", shaDev), shaDev)
  expect_length(seen$urls, 2)

  ## a branch that is not in the cached list: the list is fetched again before giving up
  seen$urls <- character()
  expect_error(f("acct", "repo", "nobranch"), "Can't find acct/repo@nobranch")
  expect_length(seen$urls, 1)

  ## a repository that is private or does not exist; the "Not Found" answer is not kept
  expect_error(f("acct", "private", "dev"), "does it need authentication")
  expect_false(file.exists(file.path(Require:::RequireGitHubCacheDir(), "listOfRepos_acct@private")))
  local_mocked_bindings(getGitCredsToken = function() "token abc",
                        curlGETauth = function(url, ...) fakeResponse(url, '{"message":"Not Found"}', 404L),
                        .package = "Require")
  skip_if_not_installed("curl")
  expect_error(f("acct", "private", "dev"), "Did you spell.+acct/private@dev")
})

test_that("getSHAfromGitHub takes the asked-for one of master and main first, and can say which it used", {
  localNoGitHubAccess()
  shaMain <- strrep("a", 40)
  shaMaster <- strrep("b", 40)
  shaMaint <- strrep("c", 40)
  local_mocked_bindings(
    download.file = fakeDownloadFile(list(
      "repos/acct/both/git/refs" = fakeGitRefs(c(main = shaMain, master = shaMaster)),
      "repos/acct/old/git/refs" = fakeGitRefs(c(master = shaMaster)),
      "repos/acct/mt/git/refs" = fakeGitRefs(c(main = shaMain, maintenance = shaMaint)))),
    .package = "Require")
  f <- Require:::getSHAfromGitHub

  ## both exist: each name gets its own commit (master got main's)
  expect_identical(f("acct", "both", "master"), shaMaster)
  expect_identical(f("acct", "both", "main"), shaMain)
  ## a branch whose name starts with "main" is not main (it got main's commit)
  expect_identical(f("acct", "mt", "maintenance"), shaMaint)
  ## returnBranch: the branch the commit came from
  expect_identical(f("acct", "old", "main", returnBranch = TRUE), "master")
  expect_identical(f("acct", "both", "master", returnBranch = TRUE), "master")
  expect_identical(f("acct", "mt", "master", returnBranch = TRUE), "main")
})

test_that("masterMainToExisting gives pak the one of master and main the repository has", {
  asked <- character()
  local_mocked_bindings(
    getSHAfromGitHubMemoise = function(acct, repo, br, verbose, returnBranch) {
      asked <<- c(asked, paste0(acct, "/", repo, "@", br))
      expect_true(returnBranch)
      switch(repo, renamed = "main", oldname = "master", kept = br, offline = stop("no internet"))
    },
    .package = "Require")
  f <- function(x) Require:::masterMainToExisting(x, verbose = -2)

  ## the one pak failed on: "Can't find reference @master" (LandR.CS, 2026-12)
  expect_identical(f("acct/renamed@master (>= 0.0.2.0002)"), "acct/renamed@main (>= 0.0.2.0002)")
  expect_identical(f("acct/oldname@main"), "acct/oldname@master")
  ## the branch exists, or GitHub cannot be asked: as it was
  expect_identical(f("acct/kept@master"), "acct/kept@master")
  expect_identical(f("acct/offline@master"), "acct/offline@master")
  expect_length(asked, 4)
  ## nothing to ask about: another branch, no branch, CRAN
  asked <- character()
  expect_identical(f(c("acct/renamed@maintenance", "acct/renamed@development", "acct/renamed", "data.table (>= 1.0)")),
                   c("acct/renamed@maintenance", "acct/renamed@development", "acct/renamed", "data.table (>= 1.0)"))
  expect_length(asked, 0)
})

test_that("getSHAfromGitHubMemoise asks GitHub once, and reads its saved answers when offline", {
  localNoGitHubAccess()
  shaDev <- strrep("b", 40)
  n <- 0
  local_mocked_bindings(getSHAfromGitHub = function(acct, repo, br, verbose) {
    n <<- n + 1
    paste0(substr(shaDev, 1, 39), n)
  }, .package = "Require")
  Require:::envPkgDepGitHubSHACreate()
  withr::defer(Require:::envPkgDepGitHubSHACreate())
  f <- Require:::getSHAfromGitHubMemoise

  withr::local_options(Require.useMemoise = TRUE)
  first <- f(repo = "repo", acct = "acct", br = "development", verbose = -2)
  expect_identical(f(repo = "repo", acct = "acct", br = "development", verbose = -2), first)
  expect_identical(n, 1)
  ## another branch is another question
  other <- f(repo = "repo", acct = "acct", br = "main", verbose = -2)
  expect_false(identical(other, first))
  expect_identical(n, 2)

  ## the answers are also on disk ...
  fn <- Require:::getSHAFromGitHubDBFilename()
  expect_true(file.exists(fn))
  expect_length(readRDS(fn), 2)
  ## ... and are read from there in a new session that is offline
  Require:::envPkgDepGitHubSHACreate()
  withr::local_options(Require.offlineMode = TRUE)
  expect_identical(f(repo = "repo", acct = "acct", br = "development", verbose = -2), first)
  expect_identical(n, 2)

  ## without memoising, every call asks
  withr::local_options(Require.useMemoise = FALSE, Require.offlineMode = FALSE)
  f(repo = "repo", acct = "acct", br = "development", verbose = -2)
  f(repo = "repo", acct = "acct", br = "development", verbose = -2)
  expect_identical(n, 4)
})

test_that(".downloadFileMasterMainAuthWithHandlers stops, with suggestions, when the repository is not there", {
  localNoGitHubAccess()
  seen <- new.env()
  local_mocked_bindings(
    download.file = fakeDownloadFile(seen = seen, list(
      "acct/ok/dev/DESCRIPTION" = fakeDESCRIPTION("ok", "1.0"),
      "acct/typo/dev/DESCRIPTION" = "404: Not Found",
      "users/acct/repos" = paste0('  "git_url": "git://github.com/acct/typoo.git",\n',
                                  '  "git_url": "git://github.com/acct/other.git",\n'))),
    .package = "Require")
  f <- Require:::.downloadFileMasterMainAuthWithHandlers
  d <- withr::local_tempdir()
  rawUrl <- function(repo) paste0("https://raw.githubusercontent.com/acct/", repo, "/dev/DESCRIPTION")

  dest <- file.path(d, "ok")
  expect_identical(f("acct", "ok", "dev", "acct/ok@dev", "DESCRIPTION", rawUrl("ok"), dest, verbose = -2), dest)
  expect_true(file.exists(dest))

  ## GitHub answered 404: repositories of that account with a similar name are offered
  expect_warning(
    expect_error(f("acct", "typo", "dev", "acct/typo@dev", "DESCRIPTION", rawUrl("typo"),
                   file.path(d, "typo"), verbose = -2),
                 "does not seem to exist: \nacct/typo@dev\n.+Did you mean one of:\nacct/typoo$"),
    "There is no github token")
  expect_identical(Require:::offerGitHubSuggestions("acct", "typo"), "acct/typoo")
  ## no suggestions for a commit
  sha <- strrep("c", 40)
  err <- tryCatch(suppressWarnings(f("acct", "typo", sha, "acct/typo@sha", "DESCRIPTION", rawUrl("typo"),
                                     file.path(d, "typo2"), verbose = -2)),
                  error = function(e) conditionMessage(e))
  expect_match(err, "does not seem to exist")
  expect_no_match(err, "Did you mean")

  ## nothing came back at all
  expect_error(f("acct", "gone", "dev", "acct/gone@dev", "DESCRIPTION", rawUrl("gone"),
                 file.path(d, "gone"), verbose = -2),
               "does not seem to exist: \nacct/gone@dev")
})

# ---------------------------------------------------------------------------
# Small helpers
# ---------------------------------------------------------------------------
test_that("stopOnGitRefsFails stops on a GitHub answer that is not a list of refs", {
  f <- Require:::stopOnGitRefsFails
  tf <- withr::local_tempfile()

  ## a normal answer passes
  expect_null(f(c('{"ref":"refs/heads/main"}', "more"), TRUE, tf, "acct", "repo", "main"))

  ## no token: the repository may be private; the cached answer is removed
  local_mocked_bindings(getGitCredsToken = function() NULL, .package = "Require")
  writeLines("404: Not Found", tf)
  expect_error(f("404: Not Found", TRUE, tf, "acct", "repo", "main"),
               paste0(Require:::.txtGitHubMissingToken, "\n", Require:::.txtDidYouSpell), fixed = TRUE)
  expect_false(file.exists(tf))

  ## with a token it is more likely a spelling mistake
  local_mocked_bindings(getGitCredsToken = function() "token abc", .package = "Require")
  expect_error(f("cannot open URL 'x'", FALSE, tf, "acct", "repo", "main"),
               paste0(Require:::.txtDidYouSpell, " (acct/repo@main)"), fixed = TRUE)
  expect_error(f("", FALSE, tf, "acct", "repo", NULL), "correctly? (acct/repo)", fixed = TRUE)
  expect_error(f("HTTP status was '403 Forbidden'", FALSE, tf, "acct", "repo", NULL),
               "correctly? (acct/repo)", fixed = TRUE)
  ## anything else is passed on as it came
  expect_error(f('{"message":"Bad credentials"}', FALSE, tf, "acct", "repo", NULL), "Bad credentials")
})

test_that("readLinesWithHandlers reads a file quietly and treats a 404 page as empty", {
  f <- Require:::readLinesWithHandlers
  d <- withr::local_tempdir()

  noEOL <- file.path(d, "noEOL")
  cat("a\nb", file = noEOL)
  expect_no_warning(out <- f(noEOL))
  expect_identical(out, c("a", "b"))

  notFound <- file.path(d, "notFound")
  writeLines("404: Not Found", notFound)
  expect_identical(f(notFound), character())

  ## more than one string is taken to be the lines themselves
  expect_identical(f(c("x", "y")), c("x", "y"))

  ## a file that is not there: a warning, and no lines
  expect_warning(out <- f(file.path(d, "missing")), "cannot open the connection")
  expect_identical(out, character())
})

test_that("stripGitHubToRepos turns GitHub refs into package names, keeping version requirements", {
  f <- Require:::stripGitHubToRepos
  pkgs <- c("acct/pkgA@main (>= 1.0)", "b", "acct/pkgC")
  expect_message(out <- f(pkgs, verbose = 1),
                 "resolving from repos instead of GitHub:\n  acct/pkgA@main \\(>= 1.0\\) -> pkgA \\(>= 1.0\\)\n  acct/pkgC -> pkgC")
  expect_identical(out, c("pkgA (>= 1.0)", "b", "pkgC"))
  expect_no_message(expect_identical(f(pkgs, verbose = 0), out))
  ## nothing to do
  expect_identical(f(c("a", "b (>= 1.0)"), verbose = 1), c("a", "b (>= 1.0)"))
  expect_identical(f(character(), verbose = 1), character())
})

test_that("setNcpus sets Ncpus only when it is not set", {
  withr::local_options(Ncpus = NULL)
  old <- Require:::setNcpus()
  expect_identical(old, list(Ncpus = NULL))
  expect_true(getOption("Ncpus") >= 1 && getOption("Ncpus") <= 8)

  options(Ncpus = 3)
  expect_null(Require:::setNcpus())
  expect_identical(getOption("Ncpus"), 3)
})

test_that("checkPath(create = FALSE) stops on a path that does not exist", {
  d <- withr::local_tempdir()
  expect_error(checkPath(file.path(d, "nope"), create = FALSE), "does not exist")
  expect_false(dir.exists(file.path(d, "nope")))
  expect_error(checkPath(NA_character_, create = FALSE), "cannot be NA")

  ## an existing folder comes back normalized; an existing file is said to be one
  expect_identical(checkPath(d, create = FALSE), normPath(d))
  f <- file.path(d, "aFile")
  writeLines("x", f)
  withr::local_options(Require.verbose = 0)
  expect_message(out <- checkPath(f, create = FALSE), "existing file")
  expect_identical(out, normPath(f))

  ## create = TRUE makes the missing ones
  out <- checkPath(c(d, file.path(d, "new1", "new2")), create = TRUE)
  expect_true(dir.exists(file.path(d, "new1", "new2")))
  ## an existing folder, an existing file and a missing folder: only the missing one is made
  g <- file.path(d, "new3")
  checkPath(c(d, f, g), create = TRUE)
  expect_true(dir.exists(g))
  expect_true(file.exists(f) && !dir.exists(f))
  expect_identical(out, normPath(c(d, file.path(d, "new1", "new2"))))
})

test_that("pkgDep passes `dependencies` on as `which`, and has nothing to ask pak for base packages", {
  got <- NULL
  local_mocked_bindings(pakPkgDep = function(packages, which, ...) {
    message("a message from pak")
    got <<- list(packages = packages, which = which)
    list(aaa = "bbb")
  }, .package = "Require")

  ## verbose < 1 silences pak
  expect_no_message(out <- pkgDep("aaa", dependencies = NA, verbose = 0))
  expect_identical(out, list(aaa = "bbb"))
  expect_identical(got$packages, "aaa")
  expect_false("Suggests" %in% unlist(got$which))

  expect_message(pkgDep(c("aaa", "stats"), dependencies = TRUE, verbose = 2), "a message from pak")
  expect_identical(got$packages, "aaa")
  expect_true("Suggests" %in% got$which[[1]])

  ## only base packages: pak is not called (it hung on them)
  got <- NULL
  out <- pkgDep(c("stats", "utils"), verbose = -2)
  expect_null(got)
  expect_identical(out, list(stats = character(), utils = character()))
})

test_that("pkgDep(recursive = FALSE) gives only the direct dependencies", {
  ## pak's answer for `fakeTopRec`: a row per package in the tree, each with its own direct dependencies
  dep1 <- function(pkg, ...) data.frame(ref = c(...), type = "Imports", package = c(...), op = "", version = "")
  tree <- data.frame(ref = c("fakeTopRec", "fakeMidRec", "fakeLeafRec"),
                     package = c("fakeTopRec", "fakeMidRec", "fakeLeafRec"), version = "1.0")
  tree$deps <- list(dep1("fakeTopRec", "fakeMidRec"), dep1("fakeMidRec", "fakeLeafRec"),
                    data.frame(ref = character(), type = character(), package = character(),
                               op = character(), version = character()))
  local_mocked_bindings(pakCall = function(expr, ...) tree, .package = "Require")
  withr::local_options(Require.verbose = -2)
  expect_identical(pkgDep("fakeTopRec"), list(fakeTopRec = c("fakeLeafRec", "fakeMidRec", "fakeTopRec")))
  ## the argument was ignored: pak always answers recursively
  expect_identical(pkgDep("fakeTopRec", recursive = FALSE), list(fakeTopRec = c("fakeMidRec", "fakeTopRec")))
})

test_that("pkgDep gives a base package an entry like any other package's, in the order asked for", {
  local_mocked_bindings(pakPkgDep = function(packages, ...) setNames(as.list(packages), packages), .package = "Require")
  withr::local_options(Require.verbose = -2)
  ## like pakPkgDep(): itself and its dependencies, then base packages dropped unless includeBase
  expect_identical(pkgDep("stats"), list(stats = character()))
  expect_identical(pkgDep(c("stats", "aaa", "utils")), list(stats = character(), aaa = "aaa", utils = character()))
  expect_identical(pkgDep("stats", includeBase = TRUE), list(stats = c("grDevices", "graphics", "stats", "utils")))
  expect_identical(pkgDep("stats", includeBase = TRUE, includeSelf = FALSE),
                   list(stats = c("grDevices", "graphics", "utils")))
  expect_identical(pkgDep("utils", includeBase = TRUE), list(utils = "utils"))
  ## a version requirement is kept on the package itself
  expect_identical(pkgDep("stats (>= 4.0)", includeBase = TRUE)[[1]][3], "stats (>= 4.0)")
  ## not simplified: a table, as pak's entries are
  out <- pkgDep("stats", includeBase = TRUE, simplify = FALSE)$stats
  expect_true(is.data.frame(out))
  expect_identical(out$package, c("grDevices", "graphics", "stats", "utils"))
})

test_that("getCRANrepos resolves the @CRAN@ placeholder and keeps the other repositories", {
  withr::local_envvar(CRAN_REPO = NA)
  withr::local_options(repos = c(CRAN = "@CRAN@", PE = "https://pe.r-universe.dev"))

  ## interactive: the user picks a mirror
  local_mocked_bindings(
    isInteractive = function() TRUE,
    chooseCRANmirror2 = function(...) {
      r <- getOption("repos")
      r[["CRAN"]] <- "https://chosen.example"
      options(repos = r)
    }, .package = "Require")
  out <- getCRANrepos()
  ## what it returns keeps the other repositories too; it returned the CRAN entry alone
  expect_identical(out, c(CRAN = "https://chosen.example", PE = "https://pe.r-universe.dev"))
  expect_identical(getOption("repos"), c(CRAN = "https://chosen.example", PE = "https://pe.r-universe.dev"))

  ## the same with CRAN_REPO set (RStudio's default state), as Require() calls it
  withr::with_envvar(c(CRAN_REPO = "https://cran.rstudio.example"), {
    options(repos = c(CRAN = "@CRAN@", PE = "https://pe.r-universe.dev"))
    expect_identical(getCRANrepos(getOption("repos"), ind = 1),
                     c(CRAN = "https://cran.rstudio.example", PE = "https://pe.r-universe.dev"))
  })

  ## not interactive: there must be a mirror number
  local_mocked_bindings(
    isInteractive = function() FALSE,
    chooseCRANmirror = function(ind, ...) options(repos = c(CRAN = paste0("https://mirror", ind, ".example"))),
    .package = "Require")
  options(repos = c(CRAN = "@CRAN@"))
  expect_error(getCRANrepos(), "Please set a CRAN mirror")
  expect_identical(getCRANrepos(ind = 2)[["CRAN"]], "https://mirror2.example")
  expect_identical(getOption("repos"), c(CRAN = "https://mirror2.example"))

  ## an empty choice: warn and take the first mirror
  n <- 0
  local_mocked_bindings(chooseCRANmirror = function(ind, ...) {
    n <<- n + 1
    options(repos = c(CRAN = if (n == 1) "" else "https://first.example"))
  }, .package = "Require")
  options(repos = c(CRAN = "@CRAN@"))
  expect_warning(out <- getCRANrepos(ind = 2), "Please choose a valid CRAN repo")
  expect_identical(out[["CRAN"]], "https://first.example")

  ## a repository listed twice is kept once in the option, under its first name
  options(repos = c(CRAN = "https://a.example", A2 = "https://a.example", B = "https://b.example"))
  getCRANrepos()
  expect_identical(getOption("repos"), c(CRAN = "https://a.example", B = "https://b.example"))
})

test_that("chooseCRANmirror2 passes its arguments to chooseCRANmirror", {
  withr::local_options(repos = c(CRAN = "@CRAN@"))
  local_mocked_bindings(
    chooseCRANmirror = function(ind, ...) options(repos = c(CRAN = paste0("https://mirror", ind, ".example"))),
    .package = "Require")
  Require:::chooseCRANmirror2(ind = 3)
  expect_identical(getOption("repos"), c(CRAN = "https://mirror3.example"))
})

# ---------------------------------------------------------------------------
# Installed packages: fake libraries
# ---------------------------------------------------------------------------
## A library that installed.packages() reads as holding `pkgs`, given as c(name = "version").
fakeLibrary <- function(pkgs, envir = parent.frame()) {
  lib <- withr::local_tempdir(.local_envir = envir)
  for (p in names(pkgs)) {
    dir.create(file.path(lib, p, "Meta"), recursive = TRUE)
    desc <- c(Package = p, Version = pkgs[[p]], Built = paste0("R ", getRversion(), "; ; 2026-01-01 00:00:00 UTC; unix"))
    write.dcf(as.list(desc), file.path(lib, p, "DESCRIPTION"))
    ## R < 4.4's installed.packages() also needs Built$R here, else "metadata ... is corrupt"
    saveRDS(list(DESCRIPTION = desc, Built = list(R = getRversion())), file.path(lib, p, "Meta", "package.rds"))
  }
  lib
}

test_that("dealWithStandAlone treats packages installed outside libPaths as not installed", {
  dt <- toPkgDTFull(c("a", "b", "c", "stats"))
  dt[, `:=`(LibPath = c("/lib/one", "/lib/two", NA, "/lib/base"), Version = c("1.0", "2.0", NA, "4.0"),
            installed = c(TRUE, TRUE, FALSE, TRUE))]

  out <- Require:::dealWithStandAlone(data.table::copy(dt), libPaths = "/lib/one", standAlone = TRUE)
  data.table::setkeyv(out, "Package")
  expect_identical(out$Package, c("a", "b", "c", "stats"))
  ## b is in a library that is not in use; a base package may be anywhere
  expect_identical(out$installed, c(TRUE, FALSE, FALSE, TRUE))
  expect_identical(out$LibPath, c("/lib/one", NA, NA, "/lib/base"))
  expect_identical(out$Version, c("1.0", NA, NA, "4.0"))
  expect_null(out[["notInLibPaths1"]])

  ## all in libPaths, or not standAlone: nothing changes
  out <- Require:::dealWithStandAlone(data.table::copy(dt), c("/lib/one", "/lib/two"), TRUE)
  expect_identical(out[order(Package)]$installed, dt$installed)
  expect_identical(Require:::dealWithStandAlone(data.table::copy(dt), "/lib/one", FALSE), dt)
})

test_that("getVersionOnRepos keeps one row for a GitHub package that two repositories also have", {
  ap <- data.table::data.table(
    Package = c("ghPkg", "ghPkg", "a"),
    Repository = c("https://cloud.r-project.org/src/contrib", "https://other.r-universe.dev/src/contrib",
                   "https://cloud.r-project.org/src/contrib"),
    Version = c("1.0.0", "3.0.0", "0.1"), Archs = NA, Depends = NA, Imports = NA, Suggests = NA,
    LinkingTo = NA)
  local_mocked_bindings(
    available.packagesCached = function(...) data.table::copy(ap),
    getGitHubVersionOnRepos = function(pkgGitHub) pkgGitHub[, VersionOnRepos := "9.0.0"],
    .package = "Require")
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  repos <- c("https://cloud.r-project.org", "https://other.r-universe.dev")
  f <- function(pkgs) {
    out <- Require:::getVersionOnRepos(Require:::checkHEAD(toPkgDTFull(pkgs)), repos = repos, purge = FALSE)
    data.table::setkeyv(out, "Package")
    out
  }

  ## the version comes from GitHub, whatever the repositories have
  for (pkgs in list("acct/ghPkg@dev (>= 2.0.0)", "acct/ghPkg@dev (HEAD)", "acct/ghPkg@dev")) {
    out <- f(pkgs)
    expect_identical(out$Package, "ghPkg")
    expect_identical(out$VersionOnRepos, "9.0.0")
    expect_null(out[["VersionOK"]])
  }
  out <- f(c("acct/ghPkg@dev (>= 5.0.0)", "a"))
  expect_identical(out$Package, c("a", "ghPkg"))
  expect_identical(out$VersionOnRepos, c("0.1", "9.0.0"))
})

test_that("updatePackages leaves packages installed from a GitHub commit alone when it cannot ask", {
  skip_if(interactive())
  sha <- strrep("a1b2c3d4e5", 4)
  ip <- data.table::data.table(
    Package = c("cranPkg", "ghBranch", "ghSha", "ghSub"),
    GithubRepo = c(NA, "ghBranch", "ghSha", "ghSub"), GithubUsername = c(NA, "acct", "acct", "acct"),
    GithubRef = c(NA, "development", sha, sha), GithubSubFolder = c(NA, NA, "", "sub"))
  installed <- NULL
  local_mocked_bindings(
    doInstalledPackages = function(...) data.table::copy(ip),
    Install = function(packages, ...) {
      installed <<- packages
      invisible(NULL)
    }, .package = "Require")

  mess <- capture_messages(updatePackages(libPaths = withr::local_tempdir(), verbose = -2))
  expect_match(mess[1], "installed with an exact hash from github")
  expect_match(mess[2], paste0("acct/ghSha@", sha), fixed = TRUE)
  expect_match(mess[2], paste0("acct/ghSub/sub@", sha), fixed = TRUE)
  expect_match(mess[3], "Not updating these packages")
  expect_identical(installed, c("cranPkg (HEAD)", "acct/ghBranch@development (HEAD)"))
})

test_that("Require loads a requested package that pak left out but that is installed and good enough", {
  lib <- fakeLibrary(c(aaa = "1.0.0", fakeDevPkg = "1.1.5.9064", fakeLow = "0.1.0", fakeAny = "0.0.1"))
  local_mocked_bindings(
    ## pak's answer has only `aaa`
    pakDepsToPkgDT = function(packages, ...) toPkgDTFull("aaa"),
    pakInstallFiltered = function(...) stop("nothing should be installed"),
    .package = "Require")
  withr::local_options(Require.cloneFrom = FALSE, Require.offlineMode = FALSE)
  pkgs <- c("aaa", "fakeDevPkg (>= 1.1.5.9000)", "fakeGone (>= 1.0)", "fakeLow (>= 5.0)", "fakeAny")

  mess <- capture_messages(
    out <- Require(pkgs, require = FALSE, libPaths = lib, standAlone = TRUE, verbose = 1,
                   returnDetails = TRUE))
  expect_match(mess, "recovering 2 package\\(s\\) absent from dep tree.+: fakeDevPkg, fakeAny", all = FALSE)
  ## not installed, or installed but too old
  expect_match(mess, "absent from dep tree and not loadable.+: fakeGone, fakeLow", all = FALSE)

  expect_named(out, pkgs)
  details <- attr(out, "Require")
  expect_identical(details$Package, c("aaa", "fakeDevPkg", "fakeAny"))
  expect_identical(details$Version, c("1.0.0", "1.1.5.9064", "0.0.1"))
  expect_identical(details$needInstall, rep(Require:::.txtDontInstall, 3))
  ## in the order asked for, after what pak returned
  expect_identical(details$loadOrder, 1:3)

  ## quiet about it at verbose = 0
  expect_no_message(Require(pkgs, require = FALSE, libPaths = lib, standAlone = TRUE, verbose = 0))
})

test_that("pakDepsToPkgDT keeps a package whose installed version meets a requirement pak's version does not", {
  skip_if_not_installed("pak")
  lib <- fakeLibrary(c(fakeDevPkg = "1.1.5.9064"))
  ## pak resolves everything at 1.0.0
  local_mocked_bindings(
    pakDepsResolve = function(pkgs, ...) {
      data.table::data.table(ref = pkgs, package = pkgs, version = "1.0.0", type = "standard",
                             deps = list(NULL))
    },
    pinInstalledForPak = function(pkgsForPak, ...) pkgsForPak,
    .package = "Require")
  withr::local_options(Require.cloneFrom = FALSE, Require.offlineMode = FALSE)
  ## pakDepsToPkgDT records its solve in pakEnv(): put back what was there
  pe <- Require:::pakEnv()
  saved <- mget(c("pakResolvedVersionMap", "pakResolvedRepoVersionMap", "pakDepGraph", "pakRefPkgMap"), envir = pe,
                ifnotfound = list(NULL))
  withr::defer(for (nm in names(saved)) {
    if (is.null(saved[[nm]])) suppressWarnings(rm(list = nm, envir = pe)) else assign(nm, saved[[nm]], envir = pe)
  })
  f <- function(pkgs) {
    Require:::pakDepsToPkgDT(pkgs, which = c("Depends", "Imports", "LinkingTo"), libPaths = lib,
                             standAlone = TRUE, verbose = -2)
  }

  ## the development version that is installed is newer than what pak found
  expect_no_warning(out <- f(c("fakeDevPkg (>= 1.1.5.9000)", "fakeOther")))
  expect_identical(out$packageFullName, c("fakeDevPkg (>= 1.1.5.9000)", "fakeOther"))

  ## neither pak's version nor the installed one (or none installed) is enough: warn and drop
  expect_warning(out <- f(c("fakeDevPkg (>= 2.0.0)", "fakeOther (> 3.0)", "fakeThird (>= 0.5)")),
                 "fakeDevPkg \\(>= 2.0.0\\), fakeOther \\(> 3.0\\) could not be installed")
  expect_identical(out$packageFullName, "fakeThird (>= 0.5)")
})
