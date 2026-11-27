#' Take a snapshot of all the packages and version numbers
#'
#' This can be used later by `Require` to install or re-install the correct versions. See examples.
#'
#' @details
#' A file is written with the package names and versions of all packages within `libPaths`.
#' This can later be passed to `Require`.
#'
#' `pkgSnapshot2` returns a vector of package names and versions, with no file output. See
#' examples.
#'
#' @section Installing from a snapshot file:
#' Pass the snapshot file to `Require()` via `packageVersionFile = "snapshot.txt"`.
#' By default this routes through a multi-stage installer (gated by
#' `options(Require.snapshotInstaller = "install.packages")`) that:
#'
#' 1. **Skips already-installed-at-target-version refs.**
#' 2. **Cache pre-filter** via `pkgcache::pkg_cache_list()`. Source tarballs feed
#'    `pak::pkg_install(local::...)`; binaries are reserved for step (4). Rotten
#'    cache rows (missing fullpath, gzip-corrupt, DESCRIPTION mismatch) are
#'    auto-evicted via `pkgcache::pkg_cache_delete_files()` so future runs
#'    don't keep tripping on them.
#' 3. **Parallel libcurl-multi download** for refs not in cache, chunked at 50
#'    URLs per call (macOS file-descriptor limit). Walks priority URLs: row's
#'    `Repository` -> PPM -> CRAN -> CRAN/Archive. Up to 4 retries with
#'    exponential backoff (`Require.snapshotDownloadAttempts`).
#' 4. **Hybrid binary-first install** via `install.packages(type = "binary")`
#'    for any ref that has a cache binary matching this R session
#'    (`R.version$platform`, `<major>.<minor>`). Skips compilation, reduces
#'    pak's parallel-build workload. Disable via
#'    `options(Require.snapshotInstallerHybrid = FALSE)`.
#' 5. **`pak::pkg_install(local::...)` for the rest** with `dependencies = NA`,
#'    `upgrade = FALSE`. Refs already-installed-at-target-version are excluded
#'    upfront so pak doesn't reinstall-to-self.
#' 6. **`install.packages(repos = file://...)` fallback** if pak refuses (its
#'    solver is strict; `install.packages` is best-effort and tolerates
#'    per-package compile failures).
#' 7. **Bump-and-retry**: for any ref still missing, walks newer-than-pin
#'    versions from CRAN/PPM/Archive ascending and tries each until one
#'    installs (capped at 20 candidates). Disable via
#'    `options(Require.snapshotInstallerBumpOnFail = FALSE)` for strict
#'    reproducibility (no drift, fail loudly).
#' 8. **Diagnostic report** classifying each gap with a concrete `fix:` line.
#'
#' Built binaries from this run are added back to `pkgcache` via
#' `cacheBuiltBinaries()` (registered on `on.exit`), so a subsequent run hits
#' step (4) instead of recompiling.
#'
#' @section Common snapshot pitfalls:
#'
#' \describe{
#'   \item{Version-coherence (the snapshot's own pins disagree)}{
#'     A ref's `DESCRIPTION` declares `Imports: X (>= V)` but the snapshot
#'     pins `X` at a version that doesn't satisfy it. `pak`'s strict solver
#'     refuses to install. The installer runs a coherence pre-check before
#'     handing off to pak and prints any unsatisfied constraint with a fix
#'     suggestion (e.g., `servr 0.30 requires xfun (>= 0.42); snapshot pins
#'     xfun = 0.40 -> bump xfun`).
#'   }
#'   \item{`R` pseudo-package}{
#'     `pkgSnapshot()` writes a row recording the running R version
#'     (e.g., `R,4.4,...`). The installer skips this row alongside base
#'     packages.
#'   }
#'   \item{System library mismatches (compile failures)}{
#'     Source builds need the host's system libs to match what the package
#'     expects. The installer's `classifyCompileFailure()` recognises
#'     missing-header errors (jpeglib.h, gdal.h, geos_c.h, glpk.h,
#'     ft2build.h, sodium.h, ...) and prints the corresponding
#'     `brew install ...` (or apt) suggestion. R 4.5's removal of
#'     `Calloc/Free`, GDAL >= 3.10's `const OGRSpatialReference*` ABI
#'     change, and Rcpp's `class_::constructor<>` template-arity limit are
#'     each pattern-matched and reported with a "bump `<pkg>`" suggestion.
#'   }
#'   \item{Mac toolchain -- `~/.R/Makevars`}{
#'     R's default compile flags only search `/opt/R/arm64/include`. To pick
#'     up Homebrew headers (libjpeg, glpk, freetype, etc.), add to
#'     `~/.R/Makevars`:
#'     \preformatted{
#'       CPPFLAGS += -I/opt/homebrew/include
#'       LDFLAGS  += -L/opt/homebrew/lib
#'     }
#'   }
#'   \item{Stale `pkgcache` index}{
#'     `pkgcache` shares state across R versions and architectures. Cache
#'     rows tagged with platform/rversion that don't match this session
#'     are filtered out (e.g., R-4.5 binaries when running R-4.4); validation
#'     also catches index rows whose file content disagrees with the index
#'     (a known historical bug-class). Both kinds get auto-evicted, so
#'     `pak::cache_clean()` is rarely needed.
#'   }
#'   \item{Pak's `local::` is source-only}{
#'     Confirmed empirically that pak's `pkg_install("local::<file>")`
#'     rejects binary tarballs (`.tgz` / `.zip` content) with
#'     "Platform mismatch" -- even when the binary is for the current
#'     platform. The hybrid stage installs binaries via
#'     `install.packages(type = "binary")` BEFORE pak runs, so pak only
#'     sees source refs.
#'   }
#'   \item{Pak strict-aborts on first build failure}{
#'     `install.packages` continues past per-package compile failures;
#'     `pak::pkg_install` does not. The fallback to `install.packages` and
#'     the bump-and-retry stage together provide a best-effort completion
#'     guarantee even when individual refs are environment-fragile.
#'   }
#' }
#'
#' @section Snapshot-installer options:
#' \describe{
#'   \item{`Require.snapshotInstaller`}{`"install.packages"` to use the
#'     pipeline above; `"pak"` for the legacy direct-pak path.}
#'   \item{`Require.snapshotInstallerUsePPM`}{TRUE (default) to prepend a PPM
#'     binary repo. PPM serves Mac binaries by content-negotiating the
#'     `R/<version>` User-Agent.}
#'   \item{`Require.snapshotInstallerHybrid`}{TRUE (default) -- pre-install
#'     cache binaries via `install.packages(type = "binary")` before pak.}
#'   \item{`Require.snapshotInstallerBumpOnFail`}{TRUE (default) -- walk newer
#'     versions for refs that fail at the pin. FALSE for strict
#'     reproducibility.}
#'   \item{`Require.snapshotInstallerKnownFails`}{character vector of pkg
#'     names to skip in bump-retry (e.g. environment-dependent refs whose
#'     newer versions also won't help).}
#'   \item{`Require.snapshotInstallerPakSilent`}{FALSE (default) -- pak's
#'     resolver output reaches the user.}
#'   \item{`Require.snapshotDownloadAttempts`}{Retry count for libcurl-multi
#'     downloads. Default 4.}
#'   \item{`Require.snapshotDownloadChunk`}{URLs per `download.file()` call.
#'     Default 50 (stays under macOS's ~256 file-descriptor ulimit).}
#' }
#'
#' @return
#' Will both write a file, and (invisibly) return a vector of packages with the
#' version numbers. This vector can be used directly in `Require`, though it should likely
#' be used with `require = FALSE` to prevent attaching all the packages.
#'
#' @param packageVersionFile A filename to save the packages and their currently
#'        installed version numbers. Defaults to `"packageVersions.txt"`.
#'        If this is specified to be `NULL`, the function will return the exact
#'        `Require` call needed to install all the packages at their current
#'        versions. This can be useful to add to a script to allow for reproducibility of
#'        a script.
#' @param libPaths The path to the local library where packages are installed.
#'        Defaults to the `.libPaths()[1]`.
#' @param exact Logical. If `TRUE`, the default, then for GitHub packages, it
#'        will install the exact SHA, rather than the head of the `account/repo@branch`. For
#'        CRAN packages, it will install the exact version. If `FALSE`, then GitHub
#'        packages will identify their branch if that had been specified upon installation,
#'        not a SHA. If the package had been installed with reference to a SHA, then it
#'        will return the SHA as it does not know what branch it came from.
#'        Similarly, CRAN packages will report their version and specify with a `>=`,
#'        allowing a subsequent user
#'        to install with a minimum version number, as opposed to an exact version number.
#'
#' @export
#' @inheritParams Require
#' @inheritParams pkgDep
#' @importFrom data.table fwrite
#' @importFrom utils write.table
#' @examplesIf Require:::.runLongExamples()
#' opts <- Require:::.setupExample()
#'
#' # install one archived version so that below does something interesting
#' libForThisEx <- tempdir2("Example")
#' Require("crayon (==1.5.1)", libPaths = libForThisEx, require = FALSE)
#' # Normal use -- using the libForThisEx for example;
#' #    normally libPaths would be omitted to get all
#' #    packages in user or project library
#' tf <- tempfile()
#'
#' # writes to getOption("Require.packageVersionFile")
#' # within project; also returns a vector
#' # of packages with version
#' pkgs <- pkgSnapshot(
#'   packageVersionFile = tf,
#'   libPaths = libForThisEx, standAlone = TRUE # only this library
#' )
#'
#' # Now move this file to another computer e.g. by committing in git,
#' #   emailing, googledrive
#' #   on next computer/project
#' Require(packageVersionFile = tf, libPaths = libForThisEx)
#'
#' # Using pkgSnapshot2 to get the vector of packages and versions
#' pkgs <- pkgSnapshot2(
#'   libPaths = libForThisEx, standAlone = TRUE
#' )
#' Install(pkgs) # will install packages from previous line
#'
#' Require:::.cleanup(opts)
#' unlink(getOption("Require.packageVersionFile"))
#'
#' @rdname pkgSnapshot
pkgSnapshot <- function(packageVersionFile = getOption("Require.packageVersionFile"),
                        libPaths = .libPaths(),
                        standAlone = FALSE,
                        purge = getOption("Require.purge", FALSE),
                        exact = TRUE,
                        includeBase = FALSE,
                        verbose = getOption("Require.verbose")) {
  libPaths <- checkLibPaths(libPaths = libPaths, exact = TRUE)
  libPaths <- doLibPaths(libPaths, standAlone)

  ip <- doInstalledPackages(libPaths, purge, includeBase)
  rv <- versionMajorMinor()
  rv <- cbind(Package = "R", Version = rv)
  ip <- rbind(rv, ip, fill = TRUE)

  fwrite(ip,
    file = packageVersionFile,
    row.names = FALSE,
    na = NA
  )
  messageVerbose(
    "package version file saved in ",
    packageVersionFile,
    verbose = verbose,
    verboseLevel = 1
  )

  return(invisible(ip))
}

#' @rdname pkgSnapshot
#' @export
pkgSnapshot2 <-
  function(packageVersionFile = getOption("Require.packageVersionFile"),
           libPaths,
           standAlone = FALSE,
           purge = getOption("Require.purge", FALSE),
           exact = TRUE,
           includeBase = FALSE,
           verbose = getOption("Require.verbose")) {
    libPaths <- doLibPaths(libPaths, standAlone)

    ip <- doInstalledPackages(libPaths, purge, includeBase)

    if (isTRUE(exact)) {
      ref <- ip$GithubSHA1
      ineq <- "=="
    } else {
      ref <- ip$GithubRef
      ineq <- ">="
    }
    thePkgAndVers <- installedPkgSpecs(ip, ref, cranSuffix = paste0(" (", ineq, ip$Version, ")"))
    thePkgAndVers
  }


#' Only checks for deprecated libPath argument (singular)
#' @inheritParams Require
#' @param ... Checks for the incorrect argument `libPath` (no s)
dealWithMissingLibPaths <- function(libPaths, standAlone = getOption("Require.standAlone", FALSE),
                                    ...) {
  missingLP <- missing(libPaths)
  if (missingLP) {
    if (!is.null(list(...)[["libPath"]])) {
      libPaths <- list(...)[["libPath"]]
    }
  }
  libPaths <- doLibPaths(libPaths, standAlone)
  libPaths
}

#' Creates the directories, and adds version number
#' @inheritParams Require
#' @param ifMissing An alternative path if `libPaths` argument is missing.
#' @param exact Logical. If `FALSE`, the default, then `checkLibPaths` will
#'   append the R version number on the `libPaths` supplied. If `TRUE`, `checkLibPaths`
#'   will return exactly the `libPaths` supplied.
#' @param ... Not used, but allows other functions to pass through arguments.
checkLibPaths <- function(libPaths, ifMissing, exact = FALSE, ...) {
  missLP <- missing(libPaths)
  if (missLP) {
    if (missing(ifMissing)) {
      return(.libPaths())
    } else {
      pathsToCheck <- ifMissing
    }
  } else {
    pathsToCheck <- libPaths
  }
  unlist(lapply(pathsToCheck, function(lp) {
    checkPath(rpackageFolder(lp, exact = exact), create = TRUE)
  }))
}

#' Deals with missing libPaths arg, and takes first
#' @inheritParams Require
#' @importFrom utils head tail
doLibPaths <- function(libPaths, standAlone = FALSE) {
  if (missing(libPaths)) {
    libPaths <- .libPaths()
  }
  if (standAlone) {
    libPaths <- head(libPaths, 1)
    # libPaths <- c(head(libPaths, 1), tail(.libPaths(), 1))
  } else {
    libPaths <- unique(c(head(libPaths, 1), .libPaths()))
  }

  # if (isTRUE(standAlone)) {
  #   libPaths <- libPaths[1]
  # }
  libPaths
}

doInstalledPackages <- function(libPaths, purge, includeBase) {
  ip <-
    as.data.table(
      .installed.pkgs(lib.loc = libPaths, which = c("Depends", "Imports", "LinkingTo", "Remotes"),
        other = c("GitHubSha", "Repository", "GitSubFolder"), purge = purge
      )
    )
  if (isFALSE(includeBase)) {
    ip <- ip[!Package %in% .basePkgs]
  }

  ip
}

