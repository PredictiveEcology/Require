## Unit tests for what pakInstallFiltered() and pakOfflineInstall() do when pak fails.
## Nothing is installed and nothing is downloaded: every install goes through pakCall(), and
## pakCall() is replaced here by a function that either stops, as pak does, or "installs" by
## writing a minimal package into the library.

## Writes packages, given as c(name = "version"), into `lib` as installed.packages() reads them.
writeInstalled <- function(lib, pkgs, imports = NULL) {
  for (p in names(pkgs)) {
    dir.create(file.path(lib, p, "Meta"), recursive = TRUE, showWarnings = FALSE)
    desc <- c(Package = p, Version = pkgs[[p]], Built = paste0("R ", getRversion(), "; ; 2026-01-01 00:00:00 UTC; unix"))
    if (!is.null(imports)) desc <- c(desc, Imports = imports)
    write.dcf(as.list(desc), file.path(lib, p, "DESCRIPTION"))
    ## R < 4.4's installed.packages() also needs Built$R here, else "metadata ... is corrupt"
    saveRDS(list(DESCRIPTION = desc, Built = list(R = getRversion())), file.path(lib, p, "Meta", "package.rds"))
  }
  invisible(lib)
}

## The table pakInstallFiltered() gets from Require(): every package still to install.
installPlan <- function(refs) {
  dt <- Require:::checkHEAD(toPkgDTFull(refs))
  dt[, `:=`(needInstall = Require:::.txtInstall, installed = FALSE, installedVersionOK = FALSE,
            Version = NA_character_, LibPath = NA_character_, installResult = NA_character_)]
  dt[]
}

## The error pak throws when a package fails to build: the R CMD INSTALL output is on a
## `package_build_error` condition under the generic "error in pak subprocess".
pakBuildError <- function(pkg, stdout = character(), version = "1.0.0") {
  inner <- structure(class = c("package_build_error", "rlib_error", "error", "condition"),
                     list(message = paste0("Failed to build source package ", pkg, "."), call = NULL,
                          package = pkg, version = version, stdout = stdout))
  structure(class = c("rlib_error", "error", "condition"),
            list(message = "! error in pak subprocess", call = NULL, parent = inner))
}
pakSubprocessError <- "! error in pak subprocess"

bareNames <- function(refs) Require:::pakRefToBareName(refs)

## Replaces pakCall(). `handler(refs, n, lib)` gets the refs of the n-th pak call and stops,
## or writes packages into `lib`. Returns the environment that records the calls.
localFakePak <- function(handler, lib, ..., envir = parent.frame()) {
  log <- new.env()
  log$calls <- list()
  local_mocked_bindings(
    pakCall = function(expr, verbose) {
      refs <- eval(substitute(expr)[[2L]], envir = parent.frame())
      log$calls[[length(log$calls) + 1L]] <- refs
      handler(refs, length(log$calls), lib)
      invisible(NULL)
    },
    ## the real one kills pak's background R process
    pakResetSubprocess = function() invisible(),
    ...,
    .package = "Require", .env = envir)
  log
}

## Runs `expr`, collecting its warnings and messages and hiding what it prints.
collect <- function(expr) {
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

## pakInstallFiltered() on `refs`, into an empty library unless `lib` is given.
runInstall <- function(refs, handler, lib = withr::local_tempdir(.local_envir = parent.frame()),
                       verbose = 1, standAlone = TRUE, ..., envir = parent.frame()) {
  withr::local_options(Require.cloneFrom = FALSE, Require.offlineMode = FALSE, .local_envir = envir)
  ## no archive is looked up unless the test gives one. (Only one pakGetArchive is passed on: given
  ## twice, the first mock was what was "restored", and it stayed for the rest of the test run.)
  mocks <- utils::modifyList(list(pakGetArchive = function(pkg2, ...) pkg2), list(...))
  log <- do.call(localFakePak, c(list(handler, lib), mocks, list(envir = envir)))
  res <- collect(Require:::pakInstallFiltered(
    installPlan(refs), libPaths = lib, repos = c(CRAN = "https://cloud.r-project.org"),
    standAlone = standAlone, verbose = verbose))
  res$calls <- log$calls
  res$lib <- lib
  res
}
installAll <- function(refs, n, lib) {
  b <- bareNames(refs)
  writeInstalled(lib, setNames(rep("1.0.0", length(b)), b))
}
notInstalled <- Require:::.txtCouldNotBeInstalled

# ---------------------------------------------------------------------------
# pakInstallFiltered
# ---------------------------------------------------------------------------
test_that("a package that fails to build is set aside, the rest installed, then it is tried alone", {
  skip_if_not_installed("pak")
  res <- runInstall(c("good1", "bad", "good2"), function(refs, n, lib) {
    if (n == 1) stop(pakBuildError("bad", "ERROR: compilation failed for package 'bad'"))
    installAll(refs, n, lib)
  })
  expect_identical(res$calls, list(c("any::good1", "any::bad", "any::good2"),
                                   c("any::good1", "any::good2"), "any::bad"))
  expect_identical(res$out$installResult, rep("OK", 3))
  expect_identical(res$out$installed, rep(TRUE, 3))
  expect_identical(res$out$Version, rep("1.0.0", 3))
  expect_identical(normPath(res$out$LibPath), rep(normPath(res$lib), 3))
  expect_identical(res$warns, character())
  expect_match(res$mess, "iter 1: 1 culprit\\(s\\) deferred \\(bad\\); 2 cascade casualties queued", all = FALSE)
  expect_match(res$mess, "resolved after 1 deferral pass\\(es\\); 1 culprit\\(s\\) pending", all = FALSE)
  expect_match(res$mess, "installing 1 deferred culprit\\(s\\) one at a time", all = FALSE)
  expect_match(res$mess, "strategy 'identify-and-defer' took .+ for 3 requested ref", all = FALSE)
})

test_that("a package that never builds is tried twice, then reported with pak's reason", {
  skip_if_not_installed("pak")
  res <- runInstall("bad", verbose = 0, function(refs, n, lib) {
    stop(pakBuildError("bad", "ERROR: compilation failed for package 'bad'"))
  })
  ## the batch, then alone; not a third time, as nothing changed in between
  expect_identical(res$calls, list("any::bad", "any::bad"))
  expect_identical(res$out$installResult, notInstalled)
  expect_false(res$out$installed)
  expect_match(res$warns, paste0("^", notInstalled, ": bad"))
  expect_length(res$warns, 1)
  expect_match(res$printed, "Install summary: 1 package\\(s\\) not installed", all = FALSE)
  expect_match(res$printed, "bad +\\[compile-error", all = FALSE)
  failures <- get(".lastInstallFailures", envir = Require:::pakEnv())
  expect_identical(failures$package, "bad")
  expect_identical(failures$reason_type, "compile-error")
})

test_that("when pak does not say which package failed, each is installed on its own", {
  skip_if_not_installed("pak")
  res <- runInstall(c("a", "b", "c"), function(refs, n, lib) {
    if (length(refs) > 1 || identical(bareNames(refs), "b")) stop(pakSubprocessError)
    installAll(refs, n, lib)
  })
  ## b again: a and c were installed after it failed, and either could have been what it lacked
  expect_identical(res$calls, list(c("any::a", "any::b", "any::c"), "any::a", "any::b", "any::c", "any::b"))
  expect_identical(res$out$installResult, c("OK", notInstalled, "OK"))
  expect_match(res$mess, "3 ref\\(s\\) still missing after iter 1, no parseable culprits; falling back to serial",
               all = FALSE)
  expect_match(res$mess, "archive fallback: trying CRAN archive for 1 still-missing ref\\(s\\): b", all = FALSE)
  expect_match(res$warns, paste0("^", notInstalled, ": b"))
  expect_match(res$printed, "b +\\[still-missing", all = FALSE)
})

test_that("when pak does not say which package failed, a dependent tried before its dependency is tried again", {
  skip_if_not_installed("pak")
  ## the one-at-a-time fallback goes in the order given, so BioSIM came before J4R and LandR before
  ## pemisc, and each failed for want of the other (mpbRedTopSpread CI, 2026-12-03)
  res <- runInstall(c("adependent", "zdependency"), function(refs, n, lib) {
    if (length(refs) > 1) stop(pakSubprocessError)
    if (identical(bareNames(refs), "adependent") && !dir.exists(file.path(lib, "zdependency")))
      stop(pakSubprocessError)
    installAll(refs, n, lib)
  })
  expect_identical(res$calls, list(c("any::adependent", "any::zdependency"),
                                   "any::adependent", "any::zdependency", "any::adependent"))
  expect_identical(res$out$installResult, c("OK", "OK"))
  expect_identical(res$warns, character())
})

test_that("packages set aside are installed dependency first", {
  skip_if_not_installed("pak")
  ## verbose = 0: pak's own messages are read for "Failed to build" and for the missing dependency
  res <- runInstall(c("dependent", "dependency", "ok"), verbose = 0, function(refs, n, lib) {
    if (n == 1) {
      message("x Failed to build dependent 1.0.0 (1s)\n",
              "ERROR: dependency 'dependency' is not available for package 'dependent'\n",
              "x Failed to build dependency 1.0.0 (1s)\n",
              "ERROR: compilation failed for package 'dependency'")
      stop(pakSubprocessError)
    }
    if (identical(bareNames(refs), "dependent") && !dir.exists(file.path(lib, "dependency")))
      stop(pakSubprocessError)
    installAll(refs, n, lib)
  })
  expect_identical(res$calls, list(c("any::dependent", "any::dependency", "any::ok"),
                                   "any::ok", "any::dependency", "any::dependent"))
  expect_identical(res$out$installResult, rep("OK", 3))
  expect_identical(res$warns, character())
})

test_that("a package set aside that failed for want of another one set aside is tried again", {
  skip_if_not_installed("pak")
  ## pak names both as failed but not why, so the order is as given: the dependent first
  res <- runInstall(c("adependent", "zdependency"), function(refs, n, lib) {
    if (n == 1) {
      stop(pakBuildError("adependent", "x Failed to build zdependency 1.0.0 (1s)"))
    }
    if (identical(bareNames(refs), "adependent") && !dir.exists(file.path(lib, "zdependency")))
      stop(pakSubprocessError)
    installAll(refs, n, lib)
  })
  expect_identical(res$calls, list(c("any::adependent", "any::zdependency"),
                                   "any::adependent", "any::zdependency", "any::adependent"))
  expect_identical(res$out$installResult, c("OK", "OK"))
  expect_match(res$mess, "retry 1 -- re-attempting 1 still-missing culprit", all = FALSE)
})

test_that("missing system packages are reported once, with the packages that need them", {
  skip_if_not_installed("pak")
  res <- runInstall(c("needsGdal", "needsBoth"), verbose = 0, function(refs, n, lib) {
    message("x Missing 2 system packages. You'll probably need to install them manually:\n",
            "+ libgdal-dev  - needsGdal, needsBoth\n",
            "+ libproj-dev  - needsBoth\n")
    stop(pakSubprocessError)
  })
  ## no retries
  expect_length(res$calls, 1)
  expect_match(res$warns[1], paste0(notInstalled, ": needsGdal, needsBoth; missing system packages"))
  expect_match(res$warns[1], "needsGdal needs: libgdal-dev", fixed = TRUE)
  expect_match(res$warns[1], "needsBoth needs: libgdal-dev, libproj-dev", fixed = TRUE)
  expect_identical(res$out$installResult, rep(notInstalled, 2))
})

test_that("a package pak cannot find is installed from the CRAN archive", {
  skip_if_not_installed("pak")
  archiveRef <- function(pkg2, ...) {
    p <- bareNames(pkg2)
    paste0("url::https://cloud.r-project.org/src/contrib/Archive/", p, "/", p, "_0.9.tar.gz")
  }
  fromArchive <- function(refs) sub("_.*", "", basename(refs))

  ## both archive refs go to pak together
  res <- runInstall(c("archA", "archB", "ok"), pakGetArchive = archiveRef, function(refs, n, lib) {
    if (all(startsWith(refs, "url::")))
      return(writeInstalled(lib, setNames(rep("0.9", length(refs)), fromArchive(refs))))
    if (any(grepl("arch", refs))) stop(pakSubprocessError)
    installAll(refs, n, lib)
  })
  ## each tried again after `ok` was installed, then from the archive
  expect_identical(res$calls[[7]], archiveRef(c("archA", "archB")))
  expect_length(res$calls, 7)
  expect_identical(res$out$installResult, rep("OK", 3))
  expect_identical(res$out$Version, c("0.9", "0.9", "1.0.0"))
  expect_match(res$mess, "archive fallback: trying CRAN archive for 2 still-missing ref\\(s\\): archA, archB",
               all = FALSE)
  expect_identical(res$warns, character())

  ## together fails: one at a time. `noArchive` has no archive, so it is not asked for.
  res <- runInstall(c("archA", "archB", "noArchive"),
                    pakGetArchive = function(pkg2, ...) if (grepl("noArchive", pkg2)) pkg2 else archiveRef(pkg2),
                    function(refs, n, lib) {
                      if (identical(refs, archiveRef("archA"))) return(writeInstalled(lib, c(archA = "0.9")))
                      stop(pakSubprocessError)
                    })
  expect_identical(res$calls[5:7], list(archiveRef(c("archA", "archB")), archiveRef("archA"), archiveRef("archB")))
  expect_match(res$mess, "archive fallback: batch call failed; retrying serially", all = FALSE)
  expect_identical(res$out$installResult, c("OK", notInstalled, notInstalled))
  expect_match(res$warns, paste0("^", notInstalled, ": archB, noArchive"))
})

test_that("a package that is not in the library but is good enough in another one counts as installed", {
  skip_if_not_installed("pak")
  other <- writeInstalled(withr::local_tempdir(), c(elseOK = "2.0.0", elseAny = "0.0.1", elseOld = "0.1.0"))
  lib <- withr::local_tempdir()
  withr::local_libpaths(c(lib, other), action = "prefix")
  refs <- c("elseOK (>= 1.0.0)", "elseAny", "elseOld (>= 1.0.0)", "nowhere")
  ## pak installs nothing: it takes what is on the library paths as installed
  doNothing <- function(refs, n, lib) invisible()

  res <- runInstall(refs, doNothing, lib = lib, standAlone = FALSE, verbose = 0)
  ## found in another library, so pak installed nothing: "kept", which still starts with "OK" (#240)
  expect_identical(res$out$installResult, c(rep(Require:::.txtOKKept, 2), notInstalled, notInstalled))
  expect_identical(res$out$installed, c(TRUE, TRUE, FALSE, FALSE))
  expect_identical(res$out$Version, c("2.0.0", "0.0.1", NA, NA))
  expect_identical(normPath(res$out$LibPath[1:2]), rep(normPath(other), 2))
  expect_match(res$warns, paste0("^", notInstalled, ": elseOld, nowhere"))

  ## standAlone: only the library itself counts
  res <- runInstall(refs, doNothing, lib = lib, standAlone = TRUE, verbose = 0)
  expect_identical(res$out$installResult, rep(notInstalled, 4))
})

test_that("standAlone: a copy in the library that pak is in does not count as installed", {
  skip_if_not_installed("pak")
  ## pak's own library is put on the library paths for pak's subprocess; `pak` itself is the
  ## one package sure to be in it
  lib <- withr::local_tempdir()
  skip_if(normPath(dirname(find.package("pak"))) == normPath(lib))
  res <- runInstall("pak", function(refs, n, lib) stop(pakSubprocessError), lib = lib,
                    standAlone = TRUE, verbose = 0)
  expect_identical(res$out$installResult, notInstalled)
  expect_false(res$out$installed)
  expect_match(res$warns, paste0("^", notInstalled, ": pak"))
})

test_that("an installed package that needs a package neither installed nor planned is not reinstalled", {
  skip_if_not_installed("pak")
  lib <- withr::local_tempdir()
  writeInstalled(lib, c(hasMissingDep = "1.0.0"), imports = "notThere, stats, alsoPlanned (>= 1.0)")
  writeInstalled(lib, c(fine = "1.0.0"))
  withr::local_libpaths(lib, action = "prefix")
  upgrade <- function(refs, n, lib) {
    b <- bareNames(refs)
    writeInstalled(lib, setNames(rep("2.0.0", length(b)), b))
  }

  res <- runInstall(c("hasMissingDep (>= 2.0.0)", "alsoPlanned", "fine (>= 2.0.0)"), upgrade, lib = lib,
                    verbose = 0)
  expect_match(res$warns[1], "skipping install: hard dependencies are unresolved:\n  - hasMissingDep depends on \\(not installed, not in plan\\): notThere$")
  expect_identical(res$calls, list(c("any::alsoPlanned", "any::fine")))
  expect_identical(res$out$installResult, c(notInstalled, "OK", "OK"))
  expect_identical(res$out$installed, c(FALSE, TRUE, TRUE))

  ## nothing else to install: pak is not called
  res <- runInstall("hasMissingDep (>= 2.0.0)", upgrade, lib = lib, verbose = 0)
  expect_identical(res$calls, list())
  expect_identical(res$out$installResult, notInstalled)
})

test_that("an install that leaves a version below the one required says so", {
  skip_if_not_installed("pak")
  lib <- writeInstalled(withr::local_tempdir(), c(old = "1.0.0"))
  res <- runInstall(c("old (>= 3.0.0)", "new (>= 3.0.0)", "exact (== 1.0.0)"), lib = lib, verbose = 0,
                    function(refs, n, lib) writeInstalled(lib, c(old = "2.0.0", new = "2.0.0", exact = "1.0.0")))
  expect_identical(res$calls[[1]], c("any::old", "any::new", "exact@1.0.0"))
  expect_identical(res$out$installResult, c(notInstalled, notInstalled, "OK"))
  expect_identical(res$out$Version, c("2.0.0", "2.0.0", "1.0.0"))
  expect_match(res$warns, "Please change required version e.g., old \\(>=2.0.0\\)", all = FALSE)
  expect_match(res$warns, "Please change required version e.g., new \\(>=2.0.0\\)", all = FALSE)
  expect_length(res$warns, 2)
})

test_that("a failure to read pak's error is reported with pak's own reason", {
  skip_if_not_installed("pak")
  res <- runInstall(c("a", "b"), verbose = 0,
                    pakErrorHandling = function(...) stop("invalid regular expression"),
                    function(refs, n, lib) {
                      stop("! error in pak subprocess\nCaused by error:\n! Could not solve package dependencies")
                    })
  expect_match(res$warns[1], paste0(notInstalled, "; parser error: invalid regular expression; ",
                                    "pak reason: ! Could not solve package dependencies"), fixed = TRUE)
  expect_match(res$mess, "--- pak raw error \\(full\\) ---\n.+Could not solve package dependencies", all = FALSE)
  expect_match(res$warns[length(res$warns)], paste0("^", notInstalled, ": a, b"))
  expect_identical(res$out$installResult, rep(notInstalled, 2))
})

test_that("a package that pak's error handling drops is left out of the next attempt", {
  skip_if_not_installed("pak")
  res <- runInstall(c("a", "dropMe"), verbose = 2,
                    pakErrorHandling = function(err, pkg, packages, ...) packages[!grepl("dropMe", packages)],
                    function(refs, n, lib) {
                      if (any(grepl("dropMe", refs))) stop("! error in pak subprocess\nERROR: something about dropMe")
                      installAll(refs, n, lib)
                    })
  expect_identical(res$calls[1:2], list(c("any::a", "any::dropMe"), "any::a"))
  expect_match(res$mess, paste0("pakRetryLoop: ", notInstalled, ": dropMe; ERROR: something about dropMe"),
               all = FALSE)
  expect_identical(res$out$installResult, c("OK", notInstalled))
})

test_that("a build that failed for want of a build-time package clears the saved dependency resolution", {
  skip_if_not_installed("pak")
  withr::local_envvar(R_REQUIRE_CACHE = withr::local_tempdir())
  pe <- Require:::pakEnv()
  assign(".lastPakDepsKey", "abc123", envir = pe)
  assign("pakDeps_abc123", "a saved resolution", envir = pe)
  withr::defer(suppressWarnings(rm(list = c(".lastPakDepsKey", "pakDeps_abc123"), envir = pe)))

  res <- runInstall("bad", function(refs, n, lib) {
    stop(pakBuildError("bad", "ERROR: dependencies 'notYetThere' are not available for package 'bad'"))
  })
  expect_match(res$mess, "missing-build-deps; invalidated the dep-resolution cache", all = FALSE)
  expect_false(exists("pakDeps_abc123", envir = pe, inherits = FALSE))
  expect_false(exists(".lastPakDepsKey", envir = pe, inherits = FALSE))
  expect_identical(get(".lastInstallFailures", envir = pe)$reason_type, "missing-build-deps")
})

test_that("a version that pak resolved but did not install is reported as such", {
  skip_if_not_installed("pak")
  pe <- Require:::pakEnv()
  saved <- mget(c("pakResolvedVersionMap", "pakResolvedRepoVersionMap"), envir = pe,
                ifnotfound = list(NULL))
  withr::defer(for (nm in names(saved)) {
    if (is.null(saved[[nm]])) suppressWarnings(rm(list = nm, envir = pe)) else assign(nm, saved[[nm]], envir = pe)
  })
  assign("pakResolvedVersionMap", c(binaryLag = "3.0.0", asResolved = "2.0.0"), envir = pe)
  assign("pakResolvedRepoVersionMap", c(binaryLag = "3.0.0", asResolved = "2.0.0"), envir = pe)

  res <- runInstall(c("binaryLag (>= 3.0.0)", "asResolved (>= 3.0.0)"), verbose = 0,
                    function(refs, n, lib) writeInstalled(lib, c(binaryLag = "2.0.0", asResolved = "2.0.0")))
  ## the requirement became a pin to the version pak resolved
  expect_identical(res$calls[[1]], c("binaryLag@3.0.0", "asResolved@2.0.0"))
  expect_match(res$warns, paste0(notInstalled, ": binaryLag >= 3.0.0; pak resolved 3.0.0 but only 2.0.0 ",
                                 "is available as a binary"), fixed = TRUE, all = FALSE)
  ## pak installed what it resolved; that is just not enough
  expect_match(res$warns, "Please change required version e.g., asResolved \\(>=2.0.0\\)", all = FALSE)
  expect_identical(res$out$installResult, rep(notInstalled, 2))
  expect_identical(res$out$Version, c("2.0.0", "2.0.0"))
})

test_that("a package pak took from GitHub is pinned to a repository version that meets the requirement", {
  skip_if_not_installed("pak")
  pe <- Require:::pakEnv()
  saved <- mget(c("pakResolvedVersionMap", "pakResolvedRepoVersionMap"), envir = pe,
                ifnotfound = list(NULL))
  withr::defer(for (nm in names(saved)) {
    if (is.null(saved[[nm]])) suppressWarnings(rm(list = nm, envir = pe)) else assign(nm, saved[[nm]], envir = pe)
  })
  ## pak's solve took SpaDES.tools 2.3.0 from GitHub (a dependency's Remotes);
  ## the repository has 2.2.0, which meets >= 2.1.1
  assign("pakResolvedVersionMap", c(SpaDES.tools = "2.3.0"), envir = pe)
  assign("pakResolvedRepoVersionMap", c(other = "1.0.0"), envir = pe)
  lib <- withr::local_tempdir()
  writeInstalled(lib, c(SpaDES.tools = "2.0.0"))  # an older copy is already there
  res <- runInstall("SpaDES.tools (>= 2.1.1)", verbose = 0, lib = lib,
                    function(refs, n, lib) if (identical(refs, "SpaDES.tools@2.2.0"))
                      writeInstalled(lib, c(SpaDES.tools = "2.2.0")),
                    available.packagesCached = function(...)
                      data.table::data.table(Package = "SpaDES.tools", Version = "2.2.0"))
  expect_identical(res$calls[[1]], "SpaDES.tools@2.2.0")
  expect_identical(res$out$Version, "2.2.0")
  expect_length(res$warns, 0)
})

test_that("a GitHub repository whose package has another name is found under the package's name", {
  skip_if_not_installed("pak")
  pe <- Require:::pakEnv()
  assign("pakRefPkgMap", c("acct/reponame_r" = "RealName"), envir = pe)
  withr::defer(suppressWarnings(rm(list = "pakRefPkgMap", envir = pe)))

  res <- runInstall("acct/repoName_R@main", verbose = 0,
                    function(refs, n, lib) writeInstalled(lib, c(RealName = "1.2.3")))
  expect_identical(res$calls, list("acct/repoName_R@main"))
  expect_identical(res$out$installResult, "OK")
  expect_identical(res$out$Version, "1.2.3")
  ## the map is this install's only
  expect_false(exists("pakRefPkgMap", envir = pe, inherits = FALSE))
})

test_that("Require.pakInstallStrategy = 'original' makes one pass; an unknown value warns", {
  skip_if_not_installed("pak")
  withr::local_options(Require.pakInstallStrategy = "original")
  res <- runInstall(c("good", "bad"), verbose = 0, function(refs, n, lib) {
    stop(pakBuildError("bad", "ERROR: compilation failed for package 'bad'"))
  })
  expect_identical(res$calls, list(c("any::good", "any::bad")))
  expect_identical(res$out$installResult, rep(notInstalled, 2))

  ## GitHub packages are a call of their own, before the others
  res <- runInstall(c("a", "acct/ghPkg@main"), installAll, verbose = 0)
  expect_identical(res$calls, list("acct/ghPkg@main", "any::a"))
  expect_identical(res$out$installResult, c("OK", "OK"))

  withr::local_options(Require.pakInstallStrategy = "bogus")
  res <- runInstall("a", installAll, verbose = 0)
  expect_match(res$warns, "Unknown Require.pakInstallStrategy 'bogus'; falling back to 'identify-and-defer'")
  expect_identical(res$out$installResult, "OK")
})

# ---------------------------------------------------------------------------
# pakOfflineInstall
# ---------------------------------------------------------------------------
## pakOfflineInstall() on `refs`. `cached` is what pak's cache has: a list, named by package,
## of list(path, is_binary, version). `cacheList` is what pak::cache_list() returns.
runOffline <- function(refs, handler, cached, cacheList = NULL, verbose = 1, envir = parent.frame()) {
  lib <- withr::local_tempdir(.local_envir = envir)
  log <- localFakePak(handler, lib, pakCachedTarball = function(pkg, ...) cached[[pkg]], envir = envir)
  local_mocked_bindings(cache_list = function(...) cacheList, .package = "pak", .env = envir)
  res <- collect(Require:::pakOfflineInstall(installPlan(refs), libPaths = lib, verbose = verbose))
  res$calls <- log$calls
  res
}
cachedTarballs <- function(dir, pkgs) {
  out <- lapply(names(pkgs), function(p) {
    f <- file.path(dir, paste0(p, "_", pkgs[[p]], ".tar.gz"))
    file.create(f)
    list(path = f, is_binary = FALSE, version = pkgs[[p]])
  })
  setNames(out, names(pkgs))
}

test_that("pakOfflineInstall says what pak's cache has for a package it cannot find there", {
  skip_if_not_installed("pak")
  d <- withr::local_tempdir()
  cached <- cachedTarballs(d, c(a = "1.0"))
  install <- function(refs, n, lib) writeInstalled(lib, c(a = "1.0"))
  emptyCache <- data.frame(package = character(), version = character(), platform = character(),
                           fullpath = character())
  cacheRows <- data.frame(package = c("notCached", NA), version = "9.0", platform = "source",
                          fullpath = c(cached$a$path, file.path(d, "gone")))

  for (cl in list(NULL, emptyCache)) {
    res <- runOffline(c("a", "notCached"), install, cached, cacheList = cl)
    expect_match(res$mess, "pakCachedTarball(notCached) returned NULL; no rows in pak::cache_list()",
                 fixed = TRUE, all = FALSE)
    expect_identical(res$calls, list("a@1.0"))
    expect_identical(res$out$installResult, c("OK", notInstalled))
    expect_match(res$warns, paste0(notInstalled, ": notCached; offline mode and not in pak cache"))
  }
  ## the cache has it, but not at a version or for a platform that can be used
  res <- runOffline(c("a", "notCached"), install, cached, cacheList = cacheRows)
  expect_match(res$mess, "pakCachedTarball(notCached) returned NULL despite 1 cache row(s); fullpath exists? TRUE",
               fixed = TRUE, all = FALSE)
  ## quiet at verbose = 0
  res <- runOffline(c("a", "notCached"), install, cached, cacheList = cacheRows, verbose = 0)
  expect_identical(res$mess, character())
})

test_that("pakOfflineInstall installs one at a time when installing together fails", {
  skip_if_not_installed("pak")
  d <- withr::local_tempdir()
  cached <- cachedTarballs(d, c(a = "1.0", b = "2.0", c = "3.0"))
  unlink(cached$c$path) # c's file has gone from the cache since

  res <- runOffline(c("a", "b", "c"), cached = cached, verbose = 2, function(refs, n, lib) {
    if (identical(refs, "a@1.0")) return(writeInstalled(lib, c(a = "1.0")))
    stop(if (n == 1) "Conflicts with a@1.0" else pakSubprocessError)
  })
  bLocal <- paste0("local::", cached$b$path)
  expect_identical(res$calls, list(c("a@1.0", "b@2.0", "c@3.0"), "a@1.0", "b@2.0",
                                   ## b failed alone too: all again, with b as its cached file
                                   c("a@1.0", bLocal, "c@3.0"),
                                   "c@3.0"))
  expect_match(res$mess, "batch resolver reported 'Conflicts with'", all = FALSE)
  expect_match(res$mess, "per-ref retry for b@2.0 still failing; swapping that ref to `local::", all = FALSE)
  expect_match(res$mess, "per-ref retry failed for b@2.0", all = FALSE)
  expect_match(res$mess, "per-ref retry failed for c@3.0", all = FALSE)
  expect_identical(res$out$installResult, c("OK", notInstalled, notInstalled))
  expect_match(res$warns, paste0(notInstalled, ": b, c; tarball was in pak cache but offline install failed"))
})

test_that("pakOfflineInstall stops retrying once the batch with a cached file in it installs", {
  skip_if_not_installed("pak")
  d <- withr::local_tempdir()
  cached <- cachedTarballs(d, c(a = "1.0", b = "2.0"))
  res <- runOffline(c("a", "b"), cached = cached, function(refs, n, lib) {
    if (any(startsWith(refs, "local::"))) return(writeInstalled(lib, c(a = "1.0", b = "2.0")))
    stop(pakSubprocessError)
  })
  expect_identical(res$calls, list(c("a@1.0", "b@2.0"), "a@1.0",
                                   c(paste0("local::", cached$a$path), "b@2.0")))
  expect_match(res$mess, "batch install failed; retrying each ref one-at-a-time", all = FALSE)
  expect_match(res$mess, "whole-batch retry with `local::.+` succeeded; skipping remaining", all = FALSE)
  expect_identical(res$out$installResult, c("OK", "OK"))
  expect_identical(res$out$Version, c("1.0", "2.0"))
  expect_identical(res$warns, character())
})
