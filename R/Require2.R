utils::globalVariables(c(
  ".", "..apCachedCols", "..cols", "..cols3", "..colsHere", "..colsToKeep", "..keepCols1",
  ".GRP", "Account", "Additional_repositories", "availableVersionOKthisOne",
  "binOrSrc", "bothDepAndOrig", "Branch", "comp", "depOrOrig",
  "DESCFile", "EqualsDoesntViolate", "forceInstall", "getOptions",
  "GitSubFolder", "GTDoesntViolate", "hasEqualsAndInequals", "hasGTAndInequals",
  "hasHEAD", "hasInequality", "hasSubFolder", "hasVers", "hasVersionsToCompare",
  "haveLocal", "i.localFile", "i.VersionOnRepos", "ineq", "installed",
  "installedVersionOK", "installSafeGroups", "isBinaryInstall",
  "isEquals", "isGT", "keep44", "keep55", "keepBasedOnRedundantInequalities",
  "keepCols3", "keepCols4", "keepCols5", "keepForUpdate", "LibPath", "loadOrder",
  "localFile", "mayNeedSwitchToSrc", "needInstall", "needKeep", "newLocalFile",
  "oppositeInequals", "ord", "ordB", "PackageUrl", "parentPackage", "parentVersionQueried",
  "repo", "Repo", "Repository", "SHAonGH", "SHAonLocal", "verbose",
  "Version", "VersionOK", "VersionOnRepos", "versionSpec", "versionToKeep",
  "violation", "violation2", "violationsDoubleInequals", "whArchive"
))

#' Rerun-safe (idempotent) install and load packages, optionally with specific versions
#'
#' This is an "all in one" function that will run `install.packages` for CRAN
#' and [GitHub](https://github.com/) packages and will install specific versions
#' of each package if versions are specified either via an (in)equality
#' (e.g., `"glue (>=1.6.2)"` or `"glue (==1.6.2)"` for an exact version) or with a
#' `packageVersionFile`. If `require = TRUE`, the default, the function will
#' then run `require` on all named packages that satisfy their version requirements.
#' If packages are already installed (`packages` supplied), and their optional
#' version numbers are satisfied, then the "install" component will be skipped.
#'
#' @return `Require` is intended to replace `base::require`, thus it returns a
#' logical, named vector indicating whether the named packages have been loaded.
#' Because `Require` also has the ability to install packages, a return value of
#' `FALSE` does not mean that it did not install correctly; rather, it means it
#' did not attach with `require`, which could be because it did not install
#' correctly, or also because e.g., `require = FALSE`.
#'
#' `standAlone` will either put the `Require`d packages and their dependencies
#' *all* within the `libPaths` (if `TRUE`) or if `FALSE` will only install
#' packages and their dependencies that are otherwise not installed in
#' `.libPaths()[1]`, i.e., the current active R package directory. Any packages
#' or dependencies that are not yet installed will be installed in `libPaths`.
#'
#'
#' @section GitHub Package: Follows `remotes::install_github` standard. As with
#'   `remotes::install_github`, it is not possible to specify a past version of
#'   a GitHub package unless that version is a tag or the user passes the SHA
#'   that had that package version. Similarly, if a developer does a local
#'   install e.g., via `pkgload::install`, of an active project, this package
#'   will not be able know of the GitHub state, and thus `pkgSnapshot` will not
#'   be able to recover this state as there is no SHA associated with a local
#'   installation. Use `Require` (or `remotes::install_github`) to create a
#'   record of the GitHub state.
#'
#' @section Package Snapshots: To build a snapshot of the desired packages and
#'   their versions, first run `Require` with all packages, then `pkgSnapshot`.
#'   If a `libPaths` is used, it must be used in both functions.
#'
#' @section Mutual Dependencies: This function works best if all required
#'   packages are called within one `Require` call, as all dependencies can be
#'   identified together, and all package versions will be addressed (if there
#'   are no conflicts), allowing a call to `pkgSnapshot()` to take a snapshot or
#'   "record" of the current collection of packages and versions.
#'
#' @section Local Cache of Packages: When installing new packages, `Require`
#'   will put all source and binary files in an R-version specific subfolder of
#'   `getOption("Require.cachePkgDir")` whose default is `RPackageCache()`,
#'   meaning *cache packages locally in a project-independent location*, and
#'   will reuse them if needed. To turn off this feature, set
#'   `options("Require.cachePkgDir" = FALSE)`.
#'
#' @note For advanced use and diagnosis, the user can set `verbose = TRUE` or
#' `1` or `2` (or via `options("Require.verbose")`). This will attach an
#' attribute `attr(obj, "Require")` to the output of this function.
#'
#' @param install Logical, `"force"` or `"HEAD"`. If `FALSE`, this will not try to install
#'   anything. If `"force"`, then it will force installation of requested
#'   packages, mimicking a call to e.g., `install.packages`. If `"HEAD"`, every
#'   requested package, GitHub or CRAN, is installed if missing and updated if
#'   not current: GitHub packages are checked against the latest commit of their
#'   branch, CRAN packages against the newest release, as if each were written
#'   `"pkg (HEAD)"` (`"account/repo@branch (HEAD)"` for GitHub). A minimum version
#'   (`>=`, `>`) is replaced by the HEAD check, and other requests for the same
#'   package are dropped; a package with an exact or maximum version (`==`, `<=`,
#'   `<`) is kept as requested. Dependencies follow the usual rules: one is updated
#'   only when its installed version fails a version floor, including a floor in
#'   the HEAD version of a requested package (like `pak::pak(upgrade = FALSE)`).
#'   A package already loaded is installed too, and Require warns to restart R.
#'   `UpdateOrInstall()` is the synonym of `Install(..., install = "HEAD")`. If
#'   `TRUE`, the
#'   default, then this function will try to install any missing packages or
#'   dependencies. Defaults to `getOption("Require.install")`; `Install()`
#'   takes only `"force"` or `"HEAD"` from the option.
#' @param require Logical or character string. If `TRUE`, the default, then the
#'   function will attempt to call `require` on all requested `packages`,
#'   possibly after they are installed. If a character string, then it will only
#'   call `require` on those specific packages (i.e., it will install the ones
#'   listed in `packages`, but load the packages listed in `require`)
#' @param packages Either a character vector of packages to install via
#'   `install.packages`, then load (i.e., with `library`), or, for convenience,
#'   a vector or list (using `c` or `list`) of unquoted package names to install
#'   and/or load (as in `require`, but vectorized). Passing vectors of names may
#'   not work in all cases, so user should confirm before relying on this behaviour
#'   in operational code.
#'   In the case of a GitHub package, it
#'   will be assumed that the name of the repository is the name of the package.
#'   If this is not the case, then pass a *named* character vector here, where the
#'   names are the package names that could be different than the GitHub
#'   repository name.
#'   As a convenience for copy-pasting long lists, any character element that
#'   contains newlines is split into one package per line, with whitespace
#'   trimmed and blank or `#`-prefixed lines dropped. For example,
#'   `Require("\n  dplyr\n  # ggplot2\n  PredictiveEcology/LandR@development\n")`
#'   is equivalent to
#'   `Require(c("dplyr", "PredictiveEcology/LandR@development"))`.
#'   Alternatively, an unquoted `{...}` block is accepted, with each line
#'   treated as one package spec, e.g.
#'   `Require({ dplyr; lme4; PredictiveEcology/LandR@development })`.
#'   Note that R's parser strips comments inside `{...}` before this function
#'   runs, so to omit a package delete the line (or comment it out -- both
#'   have the same effect). Version constraints such as `pkg (>= 1.0)` do
#'   not parse inside `{...}` and must use the quoted string form.
#' @param packageVersionFile  Character string of a file name or logical. If
#'   `TRUE`, then this function will load the default file,
#'   `getOption("Require.packageVersionFile")`. If this argument is provided,
#'   then this will override any packages passed to `packages`. By default,
#'   `Require` will attempt to resolve dependency violations (i.e., if this
#'   `packageVersionFile` specifies a version of a package that violates
#'   the dependency specification of another package). With pak, the snapshot is
#'   installed as a closed set: exactly the packages and versions or commits it
#'   lists, without following any package's `Remotes` or adding dependencies
#'   (which would request a package at another ref, e.g. a branch, beside its
#'   snapshot pin). To also resolve and install each package's dependencies
#'   (pak), set `dependencies = TRUE`.
#' @param libPaths The library path (or libraries) where all packages should be
#'   installed, and looked for to load (i.e., call `library`). This can be used
#'   to create isolated, stand alone package installations, if used with
#'   `standAlone = TRUE`. Currently, the path supplied here will be prepended to
#'   `.libPaths()` (temporarily during this call) to `Require` if
#'   `standAlone = FALSE` or will set (temporarily) `.libPaths()` to
#'   `c(libPaths, tail(libPaths(), 1)` to keep base packages.
#' @param repos The remote repository (e.g., a CRAN mirror). `repos` is added to
#'   pak's repository list via `options(repos)`. However, pak always includes CRAN
#'   and Bioconductor as built-in defaults regardless of this setting -- `repos`
#'   can only *add* sources, it cannot prevent pak from also searching CRAN.
#'   Use `pak::cache_clean()` to clear pak's download cache if needed.
#' @param install_githubArgs Deprecated and ignored. Installs go through pak.
#' @param install.packagesArgs Deprecated and ignored: installs go through
#'   pak, which does not take `install.packages()` arguments. Must still be a
#'   list with named elements if supplied.
#' @param standAlone Logical. If `TRUE`, all packages will be installed to and
#'   loaded from the `libPaths` only. NOTE: If `TRUE`, THIS WILL CHANGE THE
#'   USER'S `.libPaths()`, similar to e.g., the `checkpoint` package. If
#'   `FALSE`, then `libPath` will be prepended to `.libPaths()` during the
#'   `Require` call, resulting in shared packages, i.e., it will include the
#'   user's default package folder(s). This can be create dramatically faster
#'   installs if the user has a substantial number of the packages already in
#'   their personal library. Default `FALSE` to minimize package installing.
#' @param purge Logical. Should all caches be purged? Default is
#'   `getOption("Require.purge", FALSE)`. There is a lot of internal caching of
#'   results throughout the `Require` package. These help with speed and reduce
#'   calls to internet sources. However, sometimes these caches must be purged.
#'   The cached values are renewed when found to be too old, with the age limit.
#'   This maximum age can be set in seconds with the environment variable
#'   `R_AVAILABLE_PACKAGES_CACHE_CONTROL_MAX_AGE`, or if unset, defaults to 3600
#'   (one hour -- see [`utils::available.packages`]).
#'
#'   Internally, there are calls to `available.packages`.
#' @param verbose Numeric or logical indicating how verbose should the function
#'   be. If -1 or -2, then as little verbosity as possible. If 0 or FALSE,
#'   then minimal outputs; if `1` or TRUE, more outputs; `2` even more. NOTE: in
#'   `Require` function, when `verbose >= 2`, also returns details as if
#'   `returnDetails = TRUE` (for backwards compatibility).
#' @param returnDetails Logical. If `TRUE` the return object will have an
#'   attribute: `attr(.., "Require")` which has lots of information about the
#'   processes of the installs.
#' @param type See `utils::install.packages`
#' @param typeExplicit Logical. Whether `type` was supplied by the caller
#'   rather than defaulted from `getOption("pkgType")`. Defaults to
#'   `!missing(type)` and should not normally be set by hand. It exists because
#'   `getOption("pkgType")` is `"source"` on Linux, so the value of `type`
#'   alone cannot say whether source-only builds were actually asked for; only
#'   an explicit request pins pak to source.
#' @param upgrade When `FALSE`, the default, will only upgrade a package when the
#'   version on in the local library is not adequate for the version requirements
#'   of the `packages`. Note: for convenience, `update`
#'   can be used for this argument.
#' @param ... Passed to `install.packages`. Good candidates are e.g., `type` or
#'   `dependencies`. This can be used with `install_githubArgs` or
#'   `install.packageArgs` which give individual options for those 2 internal
#'   function calls.
#'
#' @export
#' @importFrom data.table as.data.table data.table is.data.table rbindlist set setDT
#' @importFrom data.table  :=  .I .SD setnames setorderv
#' @importFrom utils available.packages capture.output compareVersion
#' @importFrom utils install.packages packageVersion
#' @importFrom utils contrib.url
#' @importFrom data.table copy
#' @importFrom stats na.omit setNames
#'
#' @examplesIf Require:::.runLongExamples()
#' opts <- Require:::.setupExample()
#'
#' library(Require)
#' getCRANrepos(ind = 1)
#' Require("utils") # analogous to require(stats), but it checks for
#' #   pkg dependencies, and installs them, if missing
#'
#' # unquoted version
#' Require(c(tools, utils))
#'
#' # Install in a new local library (libPaths)
#' tempPkgFolder <- file.path(tempdir(), "Require/Packages")
#' # use standAlone, means it will put it in libPaths, even if it already exists
#' #   in another local library (e.g., personal library)
#' Install("crayon", libPaths = tempPkgFolder, standAlone = TRUE)
#'
#' # Mutual dependencies, only installs once -- e.g., cli
#' tempPkgFolder <- file.path(tempdir(), "Require/Packages")
#' Install(c("cli", "R6"), libPaths = tempPkgFolder, standAlone = TRUE)
#'
#' # Mutual dependencies, only installs once -- e.g., rlang
#' tempPkgFolder <- file.path(tempdir(), "Require/Packages")
#' Install(c("rlang", "ellipsis"), libPaths = tempPkgFolder, standAlone = TRUE)
#'
#' #####################################################################################
#' # Isolated projects -- Use a project folder and pass to libPaths or set .libPaths() #
#' #####################################################################################
#' # GitHub packages
#' if (requireNamespace("gitcreds", quietly = TRUE)) {
#'   # if (is(try(gitcreds::gitcreds_get(), silent = TRUE), "gitcreds")) {
#'   ProjectPackageFolder <- file.path(tempdir(), "Require/ProjectA")
#'   if (requireNamespace("curl")) {
#'     Require("PredictiveEcology/fpCompare@development",
#'       libPaths = ProjectPackageFolder,
#'     )
#'   }
#'
#'   # No install because it is there already
#'   Install("PredictiveEcology/fpCompare@development",
#'     libPaths = ProjectPackageFolder,
#'   ) # the latest version on GitHub
#'
#'   ############################################################################
#'   # Mixing and matching GitHub, CRAN, with and without version numbering
#'   ############################################################################
#'   pkgs <- c(
#'     "remotes (<=2.4.1)", # old version
#'     "digest (>= 0.6.28)", # recent version
#'     "PredictiveEcology/fpCompare@a0260b8476b06628bba0ae73af3430cce9620ca0" # exact version
#'   )
#'   Require::Require(pkgs, libPaths = ProjectPackageFolder)
#'   # }
#' }
#' Require:::.cleanup(opts)
#'
Require <- function(packages,
                    packageVersionFile,
                    libPaths, # nolint
                    install_githubArgs = list(),
                    install.packagesArgs = list(INSTALL_opts = "--no-multiarch"),
                    standAlone = getOption("Require.standAlone", FALSE),
                    install = getOption("Require.install", TRUE),
                    require = getOption("Require.require", TRUE),
                    repos = getOption("repos"),
                    purge = getOption("Require.purge", FALSE),
                    verbose = getOption("Require.verbose", FALSE),
                    type = getOption("pkgType"),
                    typeExplicit = !missing(type),
                    upgrade = FALSE,
                    returnDetails = FALSE,
                    ...) {

  stRequire <- Sys.time()
  warnUsePakFalse()
  if (is.null(require)) require <- FALSE
  assign("hasGHP", NULL, envir = pkgEnv()) # clear GITHUB_PAT message; only once per Require session
  opts <- setNcpus()
  on.exit(
    {
      options(opts)
      checkAutomaticOfflineMode() # This will turn off offlineMode if it had been turned on automatically
    },
    add = TRUE
  )

  dots <- list(...)
  if (!is.null(dots$update)) {
    upgrade <- dots$update
  }
  dealWithCache(purge)
  purge <- FALSE

  if (length(install.packagesArgs))
    if (is.null(names(install.packagesArgs)))
      stop("install.packagesArgs must be a list with *named* elements, e.g., INSTALL_opts")

  verboseSpecial <- verbose < 5
  install.packagesArgs <- modifyList2(list(quiet = !(verbose >= 1 && verboseSpecial)), install.packagesArgs,
                                      dots,
                                      keep.null = TRUE
  )
  install_githubArgs <- modifyList2(list(quiet = !(verbose >= 0)  && verboseSpecial), install_githubArgs,
                                    dots,
                                    keep.null = TRUE
  )
  install.packagesArgs <- modifyList2(
    install.packagesArgs,
    list(destdir = ".", repos = repos, type = types())
  )

  libPaths <- doLibPaths(libPaths, standAlone = standAlone)
  libPaths <- checkLibPaths(libPaths = libPaths, exact = TRUE, ...)
  # Clones that failed an earlier load check: delete them so they are installed
  cloneCheckRepair(libPaths[1], verbose = verbose)

  # Make sure pak is reachable on .libPaths() BEFORE any downstream code path
  # calls pak; if it is not, install it fresh into the project lib. pak runs
  # its work in a callr subprocess that does its own loadNamespace("pak")
  # against the inherited .libPaths(), so any entry will serve -- but a pak
  # loaded only in this session will not. Never file-copy pak into place:
  # its embedded callr/processx helper executables do not survive a
  # file-by-file copy on Windows and the next pak call dies with
  #   `Native call to processx_exec failed: Command '' not found`.
  #
  # Gate on libPaths[1] being part of the session-wide .libPaths() so this
  # only fires for *real* project libs. Ephemeral install-target tempdirs
  # passed via Require::Install(pkg, libPaths = some_tempdir, standAlone =
  # TRUE) -- common in tests and one-off installs -- are NOT project libs;
  # treating them as such (a) wastes install time per call and (b) triggers
  # an unloadNamespace("pak") cascade that interacts badly with packages
  # the caller is in the middle of installing/unloading.
  if (.isSessionLibPath(libPaths[1]))
    ensurePakInProjectLib(libPaths[1], repos = repos, verbose = verbose)

  doDeps <- if (!is.null(list(...)$dependencies)) list(...)$dependencies else NA
  which <- whichToDILES(doDeps)

  if (!missing(packageVersionFile)) {
    if (isFALSE(packageVersionFile)) {
      messageVerbose(NoPkgsSupplied, verbose = verbose, verboseLevel = 1)
    }
    pkgSnapshotOut <- doPkgSnapshot(packageVersionFile, purge, libPaths = libPaths,
                                    install_githubArgs, install.packagesArgs, standAlone,
                                    type = type, verbose = verbose, returnDetails = returnDetails, ...
    )
    return(invisible(pkgSnapshotOut))
  }
  if (missing(packages)) {
    messageVerbose(NoPkgsSupplied, verbose = verbose, verboseLevel = 1)
    return(invisible(NULL))
  }

  packagesSubstituted <- substitute(packages) # can be c(xx), list(xx), "hi", a$b is a call, but it is likely already evaluated
  packages <- substitutePackages(packagesSubstituted, envir = parent.frame())
  packages <- parseMultiLinePackages(packages)

  hasInitSlash <- grepl("^\\\"", packages)
  if (any(hasInitSlash))
    packages[hasInitSlash] <- gsub("\\\"", "", packages[hasInitSlash])

  # noRemotes: rewrite GitHub specs (account/repo@branch) to bare names so they
  # resolve from `repos` (e.g., r-universe binaries) rather than being cloned
  # and built from GitHub source. Avoids git auth + Rtools for end users (e.g.,
  # workshops). Version constraints are preserved, so `repos` must carry a
  # version satisfying them. See ?RequireOptions.
  if (isTRUE(getOption("Require.noRemotes", FALSE)))
    packages <- stripGitHubToRepos(packages, verbose = verbose)

  # install = "HEAD": check every requested package against the latest commit of
  # its branch (GitHub) or the newest release (CRAN), as if written "pkg (HEAD)".
  # A package already loaded is checked too: it is installed, and the usual
  # "Please restart R" warning follows (flagRestartForLoadedInsufficient).
  if (identical(install, "HEAD")) {
    packages <- addHEAD(packages)
    install <- TRUE
  }

  # Proceed to evaluate install and load need if there are any packages
  packagesOrig <- packages
  if (NROW(packages)) {
    repos <- getCRANrepos(repos, ind = 1)

    basePkgsToLoad <- packages[packages %in% .basePkgs]

    # `install = FALSE` means: don't reach CRAN/GitHub to install or update --
    # just load whatever is already installed. Dependency resolution (via pak
    # or pkgDep) hits CRAN, which on Windows + RStudio triggers an SSL warning
    # via .rs.downloadFile(CRAN_mirrors.csv), and on a multi-package mix the
    # pak path emits a noisy "switching to per-package resolution" Note even
    # when there's nothing to do. Short-circuit to the no-deps pkgDT here so
    # the downstream installed/require pipeline runs without any network call.
    skipDepResolution <- isFALSE(install)

    if (skipDepResolution) {
      pkgDT <- toPkgDTFull(packages)
    } else {
      # Pass repos to pak via options(repos): pak's remote() subprocess copies
      # getOption("repos") into the subprocess environment. IMPORTANT LIMITATION:
      # pak::repo_get() always includes CRAN + Bioconductor as built-in defaults
      # regardless of options(repos). options(repos) only *adds* repos to pak's list;
      # it cannot prevent pak from using CRAN. This differs from install.packages().
      opts <- options(repos = repos)
      on.exit(options(opts), add = TRUE)

      ## Only install a message-condition handler when we actually need to
       ## suppress output. Installing a calling handler that doesn't muffle
       ## (the previous "tee to log file at verbose>1" path) sat in cli's
       ## condition chain and broke cli's progress redraw heuristic — every
       ## tick rendered as a fresh line instead of overwriting in place. cli
       ## decides between dynamic redraw and static emission partly based on
       ## whether an upstream handler will consume cliMessage; a no-op
       ## handler that just teed to a file flipped that decision. Skipping
       ## the wrap entirely at verbose >= 1 lets cli see the unobstructed
       ## chain and use its own redraw handler.
       if (verbose < 1) {
         withCallingHandlers(
           pkgDT <- pakDepsToPkgDT(packages, which = which, libPaths = libPaths,
                                    standAlone = standAlone, verbose = verbose,
                                    purge = purge, install = install, type = type,
                                    typeExplicit = typeExplicit),
           message = function(m) invokeRestart("muffleMessage")
         )
       } else {
         pkgDT <- pakDepsToPkgDT(packages, which = which, libPaths = libPaths,
                                  standAlone = standAlone, verbose = verbose,
                                  purge = purge, install = install, type = type,
                                  typeExplicit = typeExplicit)
       }
    }

    # Version-priority pipeline
    if (NROW(pkgDT)) {
      pkgDT <- checkHEAD(pkgDT)
      pkgDT$packageFullName <- cleanPkgs(pkgDT$packageFullName) # this should do e.g., pemisc (== 0.0.3.9004) and pemisc (==0.0.3.9004)

      pkgDT <- confirmEqualsDontViolateInequalitiesThenTrim(pkgDT)
      pkgDT <- trimRedundancies(pkgDT)

      pkgDT <- updatePackagesWithNames(pkgDT, packages)
      ## Always record loadOrder, even when require = FALSE. loadOrder is the
      ## marker for "user explicitly asked for this package" -- whichToInstall
      ## relies on it (R/Require2.R: askedByUser logic) to mark force-install
      ## rows as needInstall = .txtInstall. Gating this on `require` meant
      ## Install(pkg, install = "force") -- which calls Require(require=FALSE)
      ## -- silently skipped pak install entirely. doLoads at L1093 already
      ## handles both "loadOrder set" and "loadOrder NULL" cases.
      pkgDT <- recordLoadOrder(packages, pkgDT)
      if (!is.null(pkgDT[["Version"]]))
        setnames(pkgDT, old = "Version", new = "VersionOnRepos")
      pkgDT <- installedVers(pkgDT, libPaths = libPaths, standAlone = standAlone)
      if (isTRUE(upgrade)) {
        pkgDT <- getVersionOnRepos(pkgDT, repos = repos, purge = purge, libPaths = libPaths)
        if (any(pkgDT[["VersionOnRepos"]] != pkgDT[["Version"]], na.rm = TRUE)) {
          sameVersion <- compareVersion2(pkgDT[["VersionOnRepos"]], pkgDT[["Version"]], "==")
          pkgDT[!sameVersion, comp := compareVersion2(VersionOnRepos, Version, ">=")]
          pkgDT[!sameVersion & comp %in% TRUE,
                `:=`(Version = NA, installed = FALSE, versionSpec = VersionOnRepos)]
          set(pkgDT, NULL, "comp", NULL)
        }
      }
      pkgDT <- dealWithStandAlone(pkgDT, libPaths, standAlone)
      pkgDT <- whichToInstall(pkgDT, install, verbose, libPaths = libPaths)

      # If a candidate is already loaded in this session with a version that
      # satisfies the constraint, skip reinstall -- both to avoid pak's
      # "namespace 'X' is imported by 'Y' so cannot be unloaded" failure mode
      # and because there is no work to do.  Honoured even for HEAD-checked
      # GitHub refs: the user's intent in pinning a `(>= X.Y.Z)` constraint
      # is the version, not whichever commit happens to be at HEAD right now.
      if (!identical(install, "force"))
        pkgDT <- useLoadedIfSufficient(pkgDT, libPaths = libPaths,
                                       standAlone = standAlone, verbose = verbose)

      # Deal with "force" installs
      set(pkgDT, NULL, "forceInstall", FALSE)
      if (install %in% "force") {
        wh <- which(pkgDT$Package %in% extractPkgName(packages))
        set(pkgDT, wh, "installedVersionOK", FALSE)
        set(pkgDT, wh, "forceInstall", TRUE)
        ## whichToInstall's force-branch identifies user-requested packages
        ## via loadOrder, but recordLoadOrder is gated on `require != FALSE`,
        ## so Install(pkg, install = "force") (which calls Require with
        ## require = FALSE) left needInstall = .txtDontInstall and
        ## pakInstallFiltered returned silently without calling pak::pak().
        ## Set needInstall directly here, where `packages` is in scope, so
        ## the install fires regardless of the require/loadOrder state.
        set(pkgDT, wh, "needInstall", .txtInstall)
      }

      needInstalls <- (any(pkgDT$needInstall %in% .txtInstall) && (isTRUE(install))) || install %in% "force"
      if (needInstalls) {
        if (!identical(install, "force") && !isTRUE(purge))
          pkgDT <- pakClonePackages(pkgDT, libPaths = libPaths, verbose = verbose)
        ## Cache shortcut: if every package we'd install is already in
        ## pak's download cache, skip pak's online resolver and install
        ## from the cache directly. Avoids pak's metadata refresh (which
        ## can stall on TCP timeouts when the network is down) and is
        ## consistent with Require's "don't unnecessarily check for
        ## updates" philosophy -- the same rule already applied to
        ## installed packages. Skip the shortcut when the user
        ## explicitly asked for `install = "force"` or set
        ## `purge = TRUE`; those signal "ignore the cache".
        # Use the bespoke offline cache-install shortcut (pakOfflineInstall) ONLY
        # in genuine offline mode. It used to ALSO fire whenever every package was
        # already in pak's download cache (allInPakCache) -- a "skip the metadata
        # refresh" optimization -- but that routes a perfectly ONLINE install into
        # the bespoke exact-pin batch, which hands pak every dep-tree node as a
        # `pkg@version` ref and self-conflicts in pak's resolver
        # ("openssl@2.4.2: Conflicts with openssl@2.4.2"), collapsing to the slow
        # per-ref one-at-a-time fallback. When online, prefer pak's own
        # resolve+install (pakInstallFiltered): it uses pak's download cache
        # anyway, orders builds natively, and carries the retry/error-handling
        # catches (pakRetryLoop, pakErrorHandling). pakOfflineInstall remains for
        # true offlineMode, and pakInstallFiltered's recovery block below still
        # falls back to it if the network turns out to be down.
        useCacheShortcut <- isTRUE(getOption("Require.offlineMode"))
        if (useCacheShortcut) {
          if (!isTRUE(getOption("Require.offlineMode"))) {
            messageVerbose("All requested packages are in the pak ",
                           "download cache; installing from cache ",
                           "(no metadata refresh, no network)",
                           verbose = verbose, verboseLevel = 1)
          }
          pkgDT <- pakOfflineInstall(pkgDT, libPaths = libPaths, verbose = verbose)
        } else {
          pkgDT <- pakInstallFiltered(pkgDT, libPaths = libPaths, repos = repos,
                                      standAlone = standAlone, verbose = verbose,
                                      forceUpgrade = identical(install, "force"),
                                      type = type, typeExplicit = typeExplicit)
          # Invalidate the dep-tree cache: installed state changed, so the next
          # call should re-resolve rather than use a stale cached result.
          pakDepsCacheInvalidate(pkgsForPak = trimVersionNumber(HEADtoNone(pkgDT$packageFullName)),
                                 wh   = whichToDILES(doDeps),
                                 repos = repos,
                                 type = type)
          ## Recovery: if pakInstallFiltered left any rows flagged
          ## .txtCouldNotBeInstalled, probe internet once. If missing,
          ## switch to offlineMode and retry those rows via the pak
          ## download cache. This pays the 2-second probe only on the
          ## sad path (install failed); the happy path stays untouched.
          ## The auto-set offlineMode flag is cleared by
          ## checkAutomaticOfflineMode() on Require()'s on.exit so the
          ## user's explicit setting is preserved.
          failedRows <- which(pkgDT$installResult %in% .txtCouldNotBeInstalled)
          if (length(failedRows)) {
            setOfflineModeTRUE(verbose = verbose, force = TRUE)
            if (isTRUE(getOption("Require.offlineMode"))) {
              messageVerbose("Install failed and no internet detected; ",
                             "retrying via local pak download cache",
                             verbose = verbose, verboseLevel = 1)
              set(pkgDT, failedRows, "needInstall", .txtInstall)
              set(pkgDT, failedRows, "installResult", NA_character_)
              pkgDT <- pakOfflineInstall(pkgDT, libPaths = libPaths,
                                          verbose = verbose)
            }
          }
        }
      } else {
        messageVerbose("No packages to install/update", verbose = verbose)
      }
      # Load-check this call's clones. Interactive: in the background, acted on
      # by the next call. Otherwise: wait, and install any that failed now.
      if (!is.null(cloneCheckStart(libPaths, verbose = verbose)) && !interactive()) {
        failed <- cloneCheckRepair(libPaths[1], verbose = verbose)
        if (length(failed)) {
          refs <- unique(pkgDT[["packageFullName"]][pkgDT[["Package"]] %in% failed])
          refs <- c(refs, setdiff(failed, extractPkgName(refs)))
          Require(refs, libPaths = libPaths, standAlone = standAlone, install = TRUE,
                  require = FALSE, repos = repos, type = type, verbose = verbose)
        }
      }
    }
    if (length(basePkgsToLoad) && !isFALSE(require)) {
      pkgDTBase <- toPkgDT(basePkgsToLoad)
      set(pkgDTBase, NULL, c("loadOrder", "installedVersionOK"), list(1L, TRUE))
      if (exists("pkgDT", inherits = FALSE)) {
        pkgDTBase <- rbindlist(list(pkgDT, pkgDTBase), use.names = TRUE, fill = TRUE)
      }
      pkgDT <- pkgDTBase
    }

    pkgDT <- needToRestartR(pkgDT)
    pkgDT <- flagRestartForLoadedInsufficient(pkgDT)
    whRestartNeeded <- which(grepl("restart", pkgDT$installResult))
    if  (length(whRestartNeeded)) {
      warning(.txtPleaseRestart, "; ", paste(pkgDT[whRestartNeeded]$Package, collapse = ", "),
              singularPlural(c(" was", " were"), l = whRestartNeeded), " already loaded and ",
              paste(pkgDT[whRestartNeeded]$packageFullName, collapse = ", "),
              singularPlural(c(" was", " were"), l = whRestartNeeded), " installed.")

    }

    # Recovery (pak path): a user-requested package may have been removed from
    # pkgDT by step-3b inside pakDepsToPkgDT (pak's CRAN resolution can't satisfy
    # a dev-version constraint) even though the installed version satisfies it.
    # If such a package is absent from pkgDT but is installed at a satisfying
    # version, add a minimal row back so doLoads() will call require() for it.
    if (exists("pkgDT", inherits = FALSE)) {
      userPkgFull   <- packages[!extractPkgName(packages) %in% .basePkgs]
      missingFromDT <- setdiff(extractPkgName(userPkgFull), pkgDT$Package)
      if (length(missingFromDT)) {
        ipAll <- tryCatch({
          ipRaw <- installed.packages(lib.loc = libPaths)
          setNames(ipRaw[, "Version"], ipRaw[, "Package"])
        }, error = function(e) character(0))
        # For each missing package, check installed version against user constraint
        missingPkgFull <- userPkgFull[extractPkgName(userPkgFull) %in% missingFromDT]
        missingPkgDT   <- toPkgDTFull(missingPkgFull)
        missingPkgDT   <- confirmEqualsDontViolateInequalitiesThenTrim(missingPkgDT)
        missingPkgDT   <- trimRedundancies(missingPkgDT)
        recoverable <- vapply(seq_len(NROW(missingPkgDT)), function(i) {
          pkg     <- missingPkgDT$Package[i]
          instVer <- ipAll[pkg]
          if (is.na(instVer) || !nzchar(instVer)) return(FALSE)
          ineq <- missingPkgDT$inequality[i]
          vsp  <- missingPkgDT$versionSpec[i]
          if (is.na(ineq) || !nzchar(ineq)) return(TRUE)   # no constraint -> any installed version OK
          isTRUE(compareVersion2(instVer, vsp, ineq))
        }, logical(1))
        if (any(recoverable)) {
          recoverDT <- missingPkgDT[recoverable]
          recoverPkgs <- recoverDT$Package
          set(recoverDT, NULL, "Version",            ipAll[recoverPkgs])
          set(recoverDT, NULL, "installed",          TRUE)
          set(recoverDT, NULL, "installedVersionOK", TRUE)
          set(recoverDT, NULL, "needInstall",        .txtDontInstall)
          # Assign loadOrder so doLoads() will call require() for these packages.
          # Start numbering after the max existing loadOrder to avoid collisions.
          maxLO <- if (!is.null(pkgDT$loadOrder) && any(!is.na(pkgDT$loadOrder)))
            max(pkgDT$loadOrder, na.rm = TRUE) else 0L
          set(recoverDT, NULL, "loadOrder", seq(maxLO + 1L, maxLO + NROW(recoverDT)))
          pkgDT <- rbindlist(list(pkgDT, recoverDT), fill = TRUE, use.names = TRUE)
          messageVerbose(
            "pak path: recovering ", length(recoverPkgs),
            " package(s) absent from dep tree but installed at satisfying version: ",
            paste(recoverPkgs, collapse = ", "),
            verbose = verbose, verboseLevel = 1
          )
        }
        # Remaining truly-missing packages (not installed / wrong version) -> diagnostic
        trulyMissing <- missingFromDT[!missingFromDT %in% (if (any(recoverable)) recoverDT$Package else character(0))]
        if (length(trulyMissing) && isTRUE(verbose >= 1))
          messageVerbose("pak path: user-requested packages absent from dep tree and not ",
                         "loadable (not installed or constraint not satisfied): ",
                         paste(trulyMissing, collapse = ", "),
                         verbose = verbose, verboseLevel = 1)
      }
    }

    # This only has access to "trimRedundancies", so it cannot know the right answer about which was loaded or not
    out <- doLoads(require, pkgDT, libPaths = libPaths, verbose = verbose)

    packagesDT <- matchWithOriginalPackages(pkgDT, packages)
    out <- packagesDT$require
    names(out) <- packagesDT[["packageFullName"]]

    if (verbose >= 2 || returnDetails %in% TRUE) {
      if (is.null(require)) {
        out <- character()
      }
      attr(out, "Require") <- pkgDT[]
    }
  } else {
    out <- logical()
    pkgDT <- NULL # the summary below reads it; character(0) / list() never built one
  }

  et <- Sys.time()
  et <- difftime(et, stRequire)
  numPacksInstalled <- NROW(pkgDT$installed[(pkgDT$installed %in% TRUE | is.na(pkgDT$installed)) &
                                              (pkgDT$needInstall %in% .txtInstall | is.na(pkgDT$installed)) &
                                              (pkgDT$needInstall %in% .txtInstall & pkgDT$installResult %in% "OK")])
  if (numPacksInstalled > 0)
    messageVerbose(paste0("Installed ", numPacksInstalled,
                          " packages in "),
                   round(et, 1), " ", attr(et, "units"), verbose = verbose)

  noneAv <- pkgDT$installResult %in% .txtNoneAvailable
  if (isTRUE(any(noneAv))) {
    warning(messageCantInstallNoVersion(
      paste(pkgDT[["packageFullName"]][which(noneAv)], collapse = ", ")), call. = FALSE)
  }

  noInternet <- pkgDT$installResult %in% .txtNoInternetNoLocalCantInstall
  if (isTRUE(any(noInternet))) {
    warning(messageCantInstallNoInternet(
      paste(pkgDT[["packageFullName"]][which(noInternet)], collapse = ", ")), call. = FALSE)
  }

  return(invisible(out))
}

rbindlistRecursive <- function(ll) {
  if (is(ll, "list")) {
    ll <- lapply(ll, rbindlistRecursive)
    ll <- rbindlist(ll, fill = TRUE, use.names = TRUE, idcol = FALSE)
  }
  ll
}

apCachedCols <- c("Package", "Repository", "Version", "Archs", "Depends", "Imports", "Suggests", "LinkingTo")

urlForArchivedPkgs <- "https://packagemanager.posit.co/cran/"
urlForPositPACKAGES <- file.path(urlForArchivedPkgs, "latest")
# urlForArchivedPkgs <- "https://packagemanager.rstudio.com/cran/"
# urlForArchivedPkgs <- "https://MRAN.revolutionanalytics.com/snapshot"

# A GitHub ref pinned to a commit (`owner/repo@<sha>`) is not satisfied by an
# installed copy of another commit, even at the same Version (dev versions do not
# always bump per commit). Compare the pin with the installed DESCRIPTION's
# RemoteSha / GithubSHA1 (as alreadyExistingDESCFile() does for branch HEADs) and
# mark a mismatch not OK. A pin may be abbreviated; an installed copy with no
# recorded SHA is left as it was.
installedShaDiffersFromPin <- function(pkgDT, libPaths) {
  if (!all(c("Repo", "Branch") %in% colnames(pkgDT))) return(pkgDT)
  isPin <- which(pkgDT[["installedVersionOK"]] %in% TRUE & pkgDT[["isPkgInstalled"]] %in% TRUE &
                   grepl("^[0-9a-fA-F]{7,40}$", pkgDT[["Branch"]]) &
                   !grepl("\\(HEAD\\)", pkgDT[["packageFullName"]]))
  for (k in isPin) {
    descFile <- file.path(libPaths, pkgDT[["Package"]][k], "DESCRIPTION")
    descFile <- descFile[file.exists(descFile)][1]
    if (is.na(descFile)) next
    sha <- installedSHA(descFile)
    if (!is.na(sha) && nzchar(sha) && !startsWith(tolower(sha), tolower(pkgDT[["Branch"]][k])))
      set(pkgDT, k, "installedVersionOK", FALSE)
  }
  pkgDT
}

whichToInstall <- function(pkgDT, install, verbose, libPaths = .libPaths()) {
  set(pkgDT, NULL, "isPkgInstalled", !is.na(pkgDT[["Version"]]))
  set(pkgDT, NULL, "installedVersionOK", !is.na(pkgDT[["Version"]])) # default: if it is installed,  say "OK"
  if (!is.null(pkgDT[[hasHEADtxt]])) {
    whHasHead <- which(pkgDT[[hasHEADtxt]] %in% TRUE)
    set(pkgDT, whHasHead, c("installedVersionOK", "isPkgInstalled"), list(FALSE, FALSE))
  }
  set(
    pkgDT, NULL, "hasVersionsToCompare",
    (nchar(pkgDT[["inequality"]]) > 0) %in% TRUE & !is.na(pkgDT[["Version"]])
  )
  if (any(pkgDT$hasVersionsToCompare %in% TRUE)) {
    pkgDT[hasVersionsToCompare %in% TRUE, installedVersionOK :=
            compareVersion2(Version, versionSpec, inequality)#,
          #by = seq(sum(hasVersionsToCompare))
    ]
  }

  pkgDT <- installedShaDiffersFromPin(pkgDT, libPaths)

  pkgDT <- checkHEAD(pkgDT)
  if (any(pkgDT[[hasHEADtxt]])) {
    ## A `(HEAD)` ref used to force installedVersionOK = FALSE on every row
    ## carrying it -- "always install", whatever is on disk.
    ##
    ## For a GitHub ref that is right: a branch HEAD moves without the
    ## DESCRIPTION version changing, so only a SHA comparison can settle it.
    ## For a CRAN-form ref, "HEAD" just means "the newest the repositories
    ## have", which we can settle here from metadata already in hand. Nothing
    ## downstream did it: the HEAD -> dontInstall comparison lives in
    ## doDownloads(), reachable only from doInstalls(), which is the `else`
    ## branch of `if (getOption("Require.usePak"))`. Under the default
    ## usePak = TRUE it never ran.
    ##
    ## That mattered because updatePackages() tags every installed CRAN
    ## package `pkg (HEAD)`, so Install() was being asked to reinstall the
    ## whole library -- 170 same-version rebuilds where update.packages()
    ## correctly found 3. Install() not reinstalling what you already have is
    ## the point of the package, so the fix belongs here, not in the caller.
    whHEAD <- which(pkgDT[[hasHEADtxt]] %in% TRUE)
    isGHrow <- if (is.null(pkgDT[["repoLocation"]])) rep(TRUE, length(whHEAD))
               else pkgDT[["repoLocation"]][whHEAD] %in% .txtGitHub
    ok <- rep(FALSE, length(whHEAD))

    ## CRAN-alike half: newest the repositories offer, by version.
    vor <- pkgDT[["VersionOnRepos"]]
    if (!is.null(vor)) {
      instV <- pkgDT[["Version"]][whHEAD]
      availV <- vor[whHEAD]
      cmp <- which(!isGHrow & !is.na(instV) & !is.na(availV))
      for (k in cmp) ok[k] <- utils::compareVersion(instV[k], availV[k]) >= 0
    }

    ## GitHub half: newest the branch points at, by SHA. Reuses
    ## alreadyExistingDESCFile(), which is the existing implementation of this
    ## question -- it reads GithubSHA1 out of the installed DESCRIPTION and
    ## compares it with getSHAfromGitHubMemoise(). doDownloads() calls the same
    ## machinery, but it sits on the legacy non-pak path, so under the default
    ## Require.usePak = TRUE nothing compared SHAs and every GitHub HEAD ref
    ## reinstalled unconditionally. Reading the SHA from disk means this does
    ## not depend on pkgDT carrying a local-SHA column.
    haveGHcols <- all(c("Account", "Repo", "Branch") %in% colnames(pkgDT))
    if (any(isGHrow) && haveGHcols) {
      acct <- pkgDT[["Account"]][whHEAD]
      repo <- pkgDT[["Repo"]][whHEAD]
      br <- pkgDT[["Branch"]][whHEAD]
      gh <- which(isGHrow & !is.na(acct) & !is.na(repo) & !is.na(br))
      for (k in gh) {
        ## Anything unresolvable -- no local DESCRIPTION, unreachable GitHub --
        ## leaves ok = FALSE, i.e. the old "install" answer. A network failure
        ## must never read as "you are up to date".
        res <- tryCatch(
          alreadyExistingDESCFile(libPaths = libPaths, Repo = repo[k],
                                  Account = acct[k], Branch = br[k],
                                  installResult = NA_character_,
                                  verbose = verbose),
          error = function(e) NULL)
        if (!is.null(res))
          ok[k] <- identical(res[[3]], .txtShaUnchangedNoInstall)
      }
    }
    set(pkgDT, whHEAD, "installedVersionOK", ok)
  }

  set(pkgDT, NULL, "needInstall", c(.txtDontInstall, .txtInstall)[pkgDT$installedVersionOK %in% FALSE + 1])
  whDontInstall <- pkgDT[["needInstall"]] %in% .txtDontInstall
  if (any(whDontInstall & pkgDT$installedVersionOK %in% FALSE)) {
    messageVerbose(messageCantInstallNoVersion(pkgDT[["packageFullName"]][whDontInstall]),
                   verbose = verbose, verboseLevel = 1)
  }
  if (identical(install, "force")) {
    askedByUser <- !is.na(pkgDT[["loadOrder"]])
    set(pkgDT, which(askedByUser), "needInstall", .txtInstall)
  }

  pkgDT
}


doLoads <- function(require, pkgDT, libPaths, verbose = getOption("Require.verbose")) {
  needRequire <- require
  if (is.character(require)) {
    pkgDT[Package %in% require, require := TRUE]
  } else {
    wh <- if (is.null(pkgDT[["loadOrder"]])) seq_len(NROW(pkgDT)) else which(!is.na(pkgDT[["loadOrder"]]))
    pkgDT[wh, require := isTRUE(require)]
  }

  # override if version was not OK
  if (any(pkgDT$require %in% TRUE)) {
    missingCols <- setdiff(c("installedVersionOK", "availableVersionOK", "installResult", "installed"), colnames(pkgDT))
    if (length(missingCols)) set(pkgDT, NULL, missingCols, NA)
    pkgDT[require %in% TRUE, require := (installedVersionOK %in% TRUE | installResult %in% "OK")]

    ## Fall-back: installation failed but an older version is present.
    ## Load whatever is installed rather than leaving the package completely unattached.
    ## Refusing to load is worse than loading a slightly-old version: the user has already
    ## been warned about the failure; silently skipping the load produces confusing errors
    ## (e.g. "object 'sppEquivalencies_CA' not found") with no hint about the real cause.
    fallback <- pkgDT$require %in% FALSE &
                pkgDT$installResult %in% .txtCouldNotBeInstalled &
                pkgDT$installed %in% TRUE
    if (any(fallback)) {
      fbPkgs  <- pkgDT$Package[fallback]
      fbVers  <- pkgDT$Version[fallback]
      fbSpecs <- pkgDT$packageFullName[fallback]
      warning(
        "Installation failed; loading installed version as fallback:\n",
        paste0("  ", fbPkgs, " (installed: ", fbVers,
               ", required: ", fbSpecs, ")", collapse = "\n"),
        call. = FALSE, immediate. = TRUE
      )
      set(pkgDT, which(fallback), "require", TRUE)
    }
  }


  out <- list()
  if (any(pkgDT$require %in% TRUE)) {
    setorderv(pkgDT, "loadOrder", na.last = TRUE)
    loadedSufficientByPkg <- if ("loadedSufficient" %in% names(pkgDT)) {
      tmp <- pkgDT[require %in% TRUE,
                   list(loadedSufficient = isTRUE(any(loadedSufficient %in% TRUE))),
                   by = "Package"]
      setNames(tmp$loadedSufficient, tmp$Package)
    } else {
      character(0)
    }
    # rstudio intercepts `require` and doesn't work internally
    out[[1]] <- mapply(x = unique(pkgDT[["Package"]][pkgDT$require %in% TRUE]), function(x) {
      warn_msgs <- character(0L)
      # When the package is already loaded with a sufficient version
      # (flagged by useLoadedIfSufficient), call require() WITHOUT lib.loc
      # so R simply attaches the live namespace.  Passing lib.loc would make
      # require() try to resolve the package from libPaths, which can hit
      # the "cannot be unloaded because <X> is imported by <Y>" error path
      # when libPaths has a different version.
      isLoadedSuff <- isTRUE(loadedSufficientByPkg[x])
      res <- withCallingHandlers(
        if (isLoadedSuff)
          base::require(x, character.only = TRUE, quietly = verbose <= 0)
        else
          base::require(x, lib.loc = libPaths, character.only = TRUE, quietly = verbose <= 0),
        warning = function(w) {
          warn_msgs <<- c(warn_msgs, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
      # Recover the common "cannot be unloaded because <package> is imported
      # by <other-pkgs>" failure: R prints that text directly (not as a
      # condition), then require() returns FALSE -- but the namespace IS still
      # loaded (unload failed, so it stayed). Detect via loadedNamespaces()
      # and attach the live namespace directly via attachNamespace(); using
      # require() again re-triggers R's version check + unload attempt, which
      # fails the same way. attachNamespace() bypasses that and just puts the
      # in-memory namespace on the search path.
      if (!isTRUE(res) && x %in% loadedNamespaces()) {
        if (!paste0("package:", x) %in% search()) {
          tryCatch(attachNamespace(x), error = function(e) {})
        }
        res <- paste0("package:", x) %in% search()
        if (isTRUE(res)) warn_msgs <- character(0L)
      }
      if (!isTRUE(res)) {
        ## Always visible regardless of verbose: a silently-unloaded package causes
        ## confusing downstream errors (e.g. "object 'sppEquivalencies_CA' not found").
        hint <- if (length(warn_msgs)) paste0(" (", paste(warn_msgs, collapse = "; "), ")") else ""
        warning("Require: require(\"", x, "\") returned FALSE -- package will not be attached", hint,
                "\n  Searched in: ", paste(libPaths, collapse = ", "),
                call. = FALSE, immediate. = TRUE)
      }
      res
    }, USE.NAMES = TRUE)
  }

  if (any(pkgDT$require %in% FALSE)) {
    out[[2]] <- mapply(x = pkgDT[["Package"]][pkgDT$require %in% FALSE], function(x) FALSE, USE.NAMES = TRUE)
  }
  out <- do.call(c, out)
  out[na.omit(pkgDT[["Package"]][!is.na(pkgDT[["loadOrder"]])])] # put in order, based on loadOrder

  out
}

recordLoadOrder <- function(packages, pkgDT) {
  dups <- duplicated(packages)
  if (any(dups)) {
    packages <- packages[!dups]
  }
  packagesWOVersion <- trimVersionNumber(packages)
  packagesWObase <- setdiff(packagesWOVersion, .basePkgs)
  pfn <- trimVersionNumber(pkgDT[["packageFullName"]])
  # Primary match: full packageFullName after stripping version specs.
  # Fallback match by plain Package name: needed when the user supplied a GitHub
  # ref (e.g. "owner/Pkg@branch", no version spec) that trimRedundantVersionAndNoVersion
  # replaced with a CRAN version-spec ref (e.g. "Pkg (>= X)") because a transitive
  # dep required a minimum version.  In that case pfn = "Pkg" but packagesWObase
  # = "owner/Pkg@branch" -- the packageFullName match fails even though it is the
  # same package.  Matching by Package name catches this.
  packagesWObaseNames <- extractPkgName(packagesWObase)
  wh <- pfn %in% packagesWObase | pkgDT[["Package"]] %in% packagesWObaseNames
  out <- try(pkgDT[wh, loadOrder := seq(sum(wh))])
  pkgDT[, loadOrder := na.omit(unique(loadOrder))[1], by = "Package"]

  if (is(out, "try-error")) {
    browserDeveloper("Error 1253; please contact developer")
  }
  pkgDT
}

removeDups <- function(pkgDT) {
  dups <- duplicated(pkgDT[["packageFullName"]])
  pkgDT[!dups]
}

dealWithStandAlone <- function(pkgDT, libPaths, standAlone) {
  if (isTRUE(standAlone)) {
    # Remove any packages that are not in libPaths[1], i.e., the main R library
    notInLibPaths1 <- (!pkgDT[["Package"]] %in% .basePkgs) &
      (!normPath(pkgDT$LibPath) %in% normPath(libPaths)) & !is.na(pkgDT$LibPath)
    if (any(notInLibPaths1)) {
      notInLP1 <- "notInLibPaths1"
      set(pkgDT, which(notInLibPaths1), notInLP1, TRUE)

      # This will set the Version in that libPaths to NA, meaning it will be considered uninstalled,
      #   so the machinery will install it in libPaths[1]
      pkgDT[notInLibPaths1, `:=`(
        installed = FALSE,
        LibPath = NA_character_,
        Version = NA_character_
      )]
      pkgDT <- pkgDT[!(duplicated(pkgDT, by = "packageFullName") &
                         notInLibPaths1 %in% TRUE)] # this will remove any that are identical packageFullName, which will be because they are in different libPaths
      set(pkgDT, NULL, notInLP1, NULL)
    }
    setorderv(pkgDT, c("Package", "LibPath"), na.last = TRUE)
  }
  pkgDT
}


getVersionOnRepos <- function(pkgInstall, repos, purge, libPaths, type = getOption("pkgType")) {

  for (i in 1:2) {
    ap <- available.packagesCached(repos = repos, purge = purge, type = type)[, ..apCachedCols]
    hasRepos <- unlist(lapply(repos, function(xx) {
      # need try: invalid regular expression 'https://raw.githubusercontent.com/r-hub/repos/main/ubuntu-22.04/4.5/libc++', reason 'Invalid use of repetition operators'
      tryCatch(any(grepl(pattern = xx, x = unique(ap$Repository))), silent = TRUE, error = function(e) FALSE)
    }))
    if (all(hasRepos)) {
      break
    }
    purgeAvailablePackages(repos, purge = TRUE)
  }

  setnames(ap, old = "Version", new = "VersionOnReposCurrent")

  # if both have a column, this creates i.XXX columns
  rmFromPkgInstall <- intersect(colnames(ap), colnames(pkgInstall)) |> setdiff("Package")
  if (length(rmFromPkgInstall))
    set(pkgInstall, NULL, rmFromPkgInstall, NULL)
  pkgInstall <- ap[pkgInstall, on = "Package"]
  whHasVoR <- which(!is.na(pkgInstall[["VersionOnReposCurrent"]]))
  if (is.null(pkgInstall[["VersionOnRepos"]]))
    set(pkgInstall, NULL, "VersionOnRepos", pkgInstall[["VersionOnReposCurrent"]])
  if (length(whHasVoR))
    set(pkgInstall, whHasVoR, "VersionOnRepos", pkgInstall[["VersionOnReposCurrent"]][whHasVoR])
  set(pkgInstall, NULL, "VersionOnReposCurrent", NULL)

  if (any(pkgInstall$repoLocation %in% .txtGitHub)) {
    if (!is.null(pkgInstall[["i.VersionOnRepos"]]))
      pkgInstall[repoLocation %in% .txtGitHub, VersionOnRepos := i.VersionOnRepos]
  }

  pkgInstallList <- split(pkgInstall, by = "repoLocation")
  if (!is.null(pkgInstallList[[.txtGitHub]])) {
    # If there are 2 repos for a package, must clear out one of them for GitHub packages
    #   -- the repos are essentially moot for GitHub packages, but will mess downstream with version numbers
    dupReposForGHPkgs <- pkgInstallList[[.txtGitHub]][, .N, by = "Package"][N > 1]
    if (NROW(dupReposForGHPkgs)) {
      pkgInstallList[[.txtGitHub]][Package %in% dupReposForGHPkgs[["Package"]] &
                                     get(hasHEADtxt) %in% TRUE,
                                   VersionOK := FALSE]

      pkgInstallList[[.txtGitHub]][Package %in% dupReposForGHPkgs[["Package"]] &
                                     get(hasHEADtxt) %in% FALSE,
                                   VersionOK := compareVersion2(version = VersionOnRepos,
                                                                versionSpec = versionSpec,
                                                                inequality = inequality),
                                   by = "Package"]
      setorderv(pkgInstallList[[.txtGitHub]], "VersionOK", order = -1L, na.last = TRUE)
      pkgInstallList[[.txtGitHub]] <- pkgInstallList[[.txtGitHub]][, .SD[1], by = "Package"]
      set(pkgInstallList[[.txtGitHub]], NULL, "VersionOK", NULL)
    }
    # packages that are both on GitHub and CRAN will get a VersionOnRepos; if the request is to load from GH, then change to NA
    pkgInstallList[[.txtGitHub]][repoLocation %in% .txtGitHub, VersionOnRepos := NA]
    pkgInstallList[[.txtGitHub]] <- getGitHubVersionOnRepos(pkgInstallList[[.txtGitHub]])
  }
  pkgInstall <- rbindlistRecursive(pkgInstallList)
  pkgInstall <- getVersionOnReposLocal(pkgInstall)
  pkgInstall
}


types <- function(length = 1L) {
  isOldMac <- isMacOS() && compareVersion(as.character(getRversion()), "4.0.0") < 0
  types <- if (isOldMac) {
    c("mac.binary.el-capitan", "source")
  } else if (!isWindows() && !isMacOS()) {
    c("source")
  } else {
    c("binary", "source")
  }
  if (identical(length, 1L)) {
    types <- types[1]
  }
}

doPkgSnapshot <- function(packageVersionFile, purge, libPaths,
                          install_githubArgs, install.packagesArgs, standAlone = TRUE,
                          type = getOption("pkgType"), verbose = getOption("Require.verbose"),
                          returnDetails, ...) {
  if (!isFALSE(packageVersionFile)) {
    if (isTRUE(packageVersionFile)) {
      packageVersionFile <- getOption("Require.packageVersionFile")
    }
    packages <- data.table::fread(packageVersionFile)

    if (packages[1, "Package"] == "R") {
      Rversion <- packages[["Version"]][1] |> versionMajorMinor()
      if (!compareVersion2(versionMajorMinor(), Rversion, inequality = "=="))
        ## warning(), not messageVerbose(): a snapshot pinned under a different
        ## R routinely fails to build -- packages pinned under an older R can
        ## use headers or functions the current one has removed (e.g. Calloc /
        ## Free before STRICT_R_HEADERS, is.R() now defunct) -- and the symptom
        ## is hundreds of lines of compiler output with no statement of the
        ## cause. A message at a verbosity level is suppressed by default in
        ## quiet sessions and swallowed entirely under testthat, so the one
        ## piece of information that explains the failure was the piece most
        ## likely to be lost.
        warning("The package snapshot was made using R ", Rversion,
                ". Current session is running R ", getRversion(),
                ". There may be difficulties installing packages; ",
                "if there are, please restart the session using R ", Rversion,
                call. = FALSE)
      packages <- packages[-1, ]
    }

    packages <- dealWithSnapshotViolations(packages,
                                           verbose = verbose, purge = purge,
                                           libPaths = libPaths, type = type, install_githubArgs = install_githubArgs,
                                           install.packagesArgs = install.packagesArgs
    ) # i.e., packages that can't coexist
    packages <- packages[!packages[["Package"]] %in% .basePkgs]
    repos <- getOption("repos")
    if (!is.null(packages$Repository)) {
      reposPoss <- unique(na.omit(packages$Repository))
      reposPoss <- setdiff(reposPoss, "CRAN")
      isRSPM <- reposPoss == "RSPM"
      RSPM <- if (any(isRSPM))
        reposPoss <- c(RSPM = urlForPositPACKAGES, reposPoss[!isRSPM])
      repos <- c(reposPoss, repos)
      dups <- duplicated(repos)
      if (any(dups)) {
        repos <- repos[!dups]
      }
    }

    # Get Require dependencies to omit them: it has to exist locally unless this is first install
    # packages <- removeRequireDeps(packages)

    need <- packages[["packageFullName"]]
    names(need) <- rep("", NROW(need))
    # isGH <- isGitHub(packages[["packageFullName"]])
    funnyNames <- packages[["Package"]] != extractPkgName(packages[["packageFullName"]])
    if (any(funnyNames)) {
      names(need)[funnyNames] <- packages[["Package"]][funnyNames]
    }
    ## A snapshot is a closed, fully pinned set: tell the pak path so it
    ## resolves the whole set once, installs it in dependency order with
    ## dependencies = FALSE, and never lets a lone ref pull its deps at
    ## unpinned versions (see pakPinnedInstall in pak.R).
    ## Unless the caller asks for dependencies (`dependencies = TRUE` or a
    ## type vector), also keep pak from expanding the set: following a pinned
    ## package's `Remotes` adds requests at other refs (a branch) beside the
    ## snapshot's own pins (see pakPinnedClosed in pak.R).
    assign("pakPinnedInstall", TRUE, envir = pakEnv())
    dotDeps <- list(...)$dependencies
    if (is.null(dotDeps) || isFALSE(dotDeps))
      assign("pakPinnedClosed", TRUE, envir = pakEnv())
    on.exit(rm(list = intersect(c("pakPinnedInstall", "pakPinnedClosed", "pakDepGraph"),
                                ls(pakEnv(), all.names = TRUE)),
               envir = pakEnv()), add = TRUE)
    out <- Require(need,
                   verbose = verbose, purge = purge, libPaths = libPaths, repos = repos,
                   install_githubArgs = install_githubArgs,
                   install.packagesArgs = install.packagesArgs,
                   standAlone = standAlone, require = FALSE, install = TRUE,
                   returnDetails = returnDetails, ...
    )

    messageVerbose("PLEASE RESTART R using the correct library to start using the installed snapshot",
                   verbose = verbose)
  } else {
    out <- FALSE
  }
  out
}

dealWithSnapshotViolations <- function(pkgSnapshotObj, install_githubArgs, install.packagesArgs,
                                       verbose = getOption("Require.verbose"),
                                       purge = getOption("Require.purge", FALSE),
                                       libPaths = .libPaths(),
                                       repos = getOption("repos"), type = getOption("pkgType")) {
  dd <- pkgSnapshotObj
  pkgDT <- toPkgDT(packageFullNameFromSnapshot(dd))
  toRm <- c(# "Package",
    "Version", "LibPath", "Depends", "Imports", "LinkingTo",
    "Remotes", "GithubRepo", "GithubUsername", "GithubRef", "GithubSHA1")#,
  # "Repository")
  keepCols1 <- setdiff(colnames(dd), toRm)
  set(pkgDT, NULL, keepCols1, dd[, ..keepCols1])

  pkgDT <- trimRedundancies(pkgDT, repos = repos, purge = purge, libPaths = libPaths,
                            verbose = verbose, type = type)
  return(pkgDT)
}

#' Compare package versions
#'
#' Alternative to `utils::compareVersion` that is vectorized on `version`,
#' `versionSpec` and/or `inequality`. This will also return an NA element
#' in the returned vector if one of the arguments has NA for that element.
#'
#' @param version One or more package versions. Can be `character` or `numeric_version`.
#' @param versionSpec One or more versions to compare to.
#'   Can be `character` or `numeric_version`.
#' @param inequality The inequality to use, i.e., `>=`.
#' @return a logical vector of the length of the longest of the 3 arguments.
#'
#' @family version specifications
#' @export
compareVersion2 <- function(version, versionSpec, inequality) {
  if (isTRUE(any(is(version, "numeric_version"))))
    version <- as.character(version)
  if (isTRUE(any(is(versionSpec, "numeric_version"))))
    versionSpec <- as.character(versionSpec)
  vsIsCharNA <- versionSpec %in% "NA"
  if (any(vsIsCharNA))
    versionSpec[vsIsCharNA] <- NA
  verIsCharNA <- version %in% "NA"
  if (any(verIsCharNA))
    version[verIsCharNA] <- NA
  out <- Map(
    vers = version, ineq = inequality, verSpec = versionSpec, # this will recycle, which may be bad
    function(ineq, vers, verSpec) {
      if (!is.na(ineq) && !is.na(vers) && !is.na(verSpec)) {
        a <- compareVersion(verSpec, vers)
        out <- do.call(ineq, list(0, a))
      } else {
        NA
      }
    }
  )
  out <- unlist(out)
  out
}

updatePackagesWithNames <- function(pkgDT, packages) {
  origPackagesHaveNames <- nchar(names(packages)) > 0
  if (any(origPackagesHaveNames, na.rm = TRUE)) {
    whHasHEAD <- grep(HEADgrepWithParentheses, names(packages))
    packageFullNameWithHEAD <- packages[whHasHEAD]
    if (length(whHasHEAD)) {
      ## TODO: this should use `checkHEAD` rather than the custom handling
      ## below. Left as a note, not a stop(): unlike the two guards in pak.R,
      ## this browser() was not an error check -- it sat unconditionally on a
      ## live path, and browser() is a no-op in a non-interactive session, so
      ## this code runs and works for users today. Converting it to stop()
      ## would turn a working path into a hard error for anyone passing a named
      ## package with a HEAD spec.
      pkgDT[
        match(packages[origPackagesHaveNames], packageFullName),
        hasHEAD := packageFullName %in% packageFullNameWithHEAD #
      ]
      names(packages)[whHasHEAD] <- NA
      origPackagesHaveNames[whHasHEAD] <- FALSE # Dealt with in previous line
      if (all(is.na(names(packages)))) names(packages) <- NULL
    }
    if (!is.null(names(packages))) {
      pkgDT[
        match(packages[origPackagesHaveNames], packageFullName),
        Package := names(packages[origPackagesHaveNames])
      ]
    }
  }
  pkgDT
}


addNamesToPackageFullName <- function(packageFullName, Package) {
  gg <- extractPkgName(packageFullName)
  dif <- !Package %in% gg
  alternateNamedPkgs <- Package[dif]
  if (NROW(alternateNamedPkgs)) {
    names(packageFullName) <- rep("", length(packageFullName))
    names(packageFullName)[dif] <- Package[dif]
  }
  packageFullName
}

setNcpus <- function() {
  Ncpus <- getOption("Ncpus")
  if (is.null(Ncpus)) {
    newVal <- if (requireNamespace("parallel", quietly = TRUE)) {
      min(8, parallel::detectCores())
    } else {
      4
    }

    opts <- options(Ncpus = newVal)
  } else {
    opts <- NULL
  }
  opts
}

getGitHubVersionOnRepos <- function(pkgGitHub) {
  notYet <- is.na(pkgGitHub[["VersionOnRepos"]])
  if (any(notYet)) {
    pkgGitHub <- dlGitHubFile(pkgGitHub)
    dFile <- pkgGitHub[["DESCFile"]]
    hasDFile <- which(!is.na(dFile))
    fesLenDFile <- file.exists(pkgGitHub$DESCFile[hasDFile])
    if (any(!fesLenDFile)) {
      set(pkgGitHub, hasDFile[!fesLenDFile], "DESCFile", "")
      # pkgGitHub[hasDFile[!fesLenDFile], DESCFile := ""]
    }
    if (any(fesLenDFile)) {
      set(pkgGitHub, hasDFile[fesLenDFile], "VersionOnRepos",  DESCRIPTIONFileVersionV(dFile[hasDFile[fesLenDFile]]))
      mayNeedPackageNameChange <- DESCRIPTIONFileOtherV(dFile[hasDFile[fesLenDFile]], other = "Package")
      alreadyCorrect <- pkgGitHub[["Package"]][hasDFile[fesLenDFile]] == mayNeedPackageNameChange
      notAlreadyCorrect <- alreadyCorrect %in% FALSE
      if (any(notAlreadyCorrect)) {
        set(pkgGitHub, hasDFile[fesLenDFile][notAlreadyCorrect], "Package",
            mayNeedPackageNameChange[notAlreadyCorrect])
      }
    }
    # pkgGitHub[!is.na(DESCFile), VersionOnRepos := DESCRIPTIONFileVersionV(DESCFile)]
  }
  # }
  pkgGitHub
}

confirmEqualsDontViolateInequalitiesThenTrim <- function(pkgDT,
                                                         ifViolation = c("removeEquals", "stop"),
                                                         verbose = getOption("Require.verbose")) {
  # Basically, if the package has no version specification, it can take "any version", so don't use it
  #   at all, unless it is the only description
  set(pkgDT, NULL, "hasInequality", !is.na(pkgDT[["inequality"]]))
  pp <- pkgDT[, keep44 := if (any(hasInequality)) ifelse(hasInequality, .I, NA) else .I, by = "Package"]
  pkgDT <- pp[unique(na.omit(keep44))]
  if (!is.null(pkgDT[["parentPackage"]])) {
    pkgDT[, needKeep := grepl("\\(", parentPackage) | is.na(parentPackage)]
    pkgDT[, keep55 := if (any(needKeep)) ifelse(needKeep | is.na(parentPackage), .I, NA) else .I, by = "Package"]
    pkgDT <- pkgDT[unique(na.omit(keep55))]
  }


  set(pkgDT, NULL, "isEquals", pkgDT[["inequality"]] == "==")
  pkgDT[,  oppositeInequals := any(grepl("<", inequality)) & any(grepl(">", inequality)), by = "Package"]
  pkgDT[, hasEqualsAndInequals := any(isEquals %in% TRUE) && any(isEquals %in% FALSE), by = "Package"]

  if (any(pkgDT$hasEqualsAndInequals)) {
    pkgDT[hasEqualsAndInequals %in% TRUE, EqualsDoesntViolate := {
      out <- rep(NA, length.out = .N)
      wh <- which(isEquals)
      whNot <- which(!isEquals)
      if (length(wh)) {
        out[wh] <- try(unlist(Map(verSpec = versionSpec[wh], function(verSpec) {
          all(compareVersion2(verSpec, versionSpec[whNot], inequality[whNot]))
        })))
        if (is(out, "try-error")) {
          browserDeveloper("Error 844; please contact developer")
        }
        out
      }
      out
    },
    by = "Package"
    ]
    set(pkgDT, which(pkgDT$isEquals %in% TRUE & pkgDT$hasEqualsAndInequals %in% FALSE), "EqualsDoesntViolate", TRUE)
    pkgDT[, violation := if (any(isEquals %in% TRUE) && all(!EqualsDoesntViolate %in% TRUE)) {
      TRUE
    } else {
      FALSE
    },
    by = "Package"
    ]

    set(pkgDT, NULL, "isGT", pkgDT[["inequality"]] == ">")
    pkgDT[, hasGTAndInequals := any(isGT %in% TRUE) && any(isGT %in% FALSE), by = "Package"]
    pkgDT[hasGTAndInequals %in% TRUE, GTDoesntViolate := {
      compareVersion3(.N, isGT, versionSpec, inequality)
      # out <- rep(NA, length = .N)
      # wh <- which(isGT)
      # whNot <- which(!isGT)
      # if (length(wh)) {
      #   out[wh] <- try(unlist(Map(verSpec = versionSpec[wh], function(verSpec) {
      #     withCallingHandlers(
      #       all(compareVersion2(versionSpec[whNot], verSpec, inequality[wh]))
      #       , warning = function(w)
      #     )
      #   })))
      #   if (is(out, "try-error")) {
      #     browserDeveloper("Error 844; please contact developer")
      #   }
      #   out
      # }
      # out
    },
    by = "Package"
    ]

    pkgDT[, violation2 := if (any(isGT %in% TRUE) && all(GTDoesntViolate %in% FALSE)) {
      TRUE
    } else {
      FALSE
    },
    by = "Package"
    ]

    if (any(pkgDT$violation %in% TRUE)) {
      messageVerbose(green(
        .txtFollowingPkgsVersionCantBeMet,
        "keeping the newer version: "
      ), verbose = verbose, verboseLevel = 1)
      cols <- c("Package", "packageFullName", "versionSpec")
      cols2 <- setdiff(cols, "packageFullName")
      cols3 <- c(cols, "versionToKeep")
      violationsDF <- pkgDT[violation %in% TRUE & !is.na(versionSpec), ..cols]
      # can't use setorderv on versions b/c stored as character vector
      orderVersions <- order(violationsDF[[cols2[1]]],
                             package_version(violationsDF[[cols2[[2]]]]),
                             decreasing = TRUE)
      violationsDF <- violationsDF[orderVersions,]
      violationsDF <- violationsDF[, versionToKeep := {
        ver <- rep("", length = .N)
        ver[1] <- versionSpec[1]
        ver
      }, by = "Package"][, ..cols3]
      assign("violations", violationsDF, envir = pkgEnv())
      messageDF(verbose = verbose, verboseLevel = 1, violationsDF)
      if (grepl("remove|rm", ifViolation[1])) {
        keepCols2 <- pkgDT$violation %in% TRUE & !pkgDT[["inequality"]] %in% "==" | pkgDT$violation %in% FALSE
        rm <- pkgDT[which(!keepCols2)]
        pkgDT <- pkgDT[which(keepCols2)]
        pkgDT[Package %in% rm[["Package"]], installResult := msgPackageViolation]
        ## When we rejected an exact `==X` pin in favour of a `>=Y` / `>Y`,
        ## narrow the surviving constraint to `==Y` (the minimum that
        ## satisfies the surviving inequality) instead of latest. Honours
        ## the user intent that motivated the `==` pin: "as close to X as
        ## we can get while still satisfying everyone else's lower bound."
        .pinSurvivorToMinimumAfterExactReject(pkgDT, rm)
      }
    }

    if (any(pkgDT$violation2 %in% TRUE)) {
      messageVerbose(green(
        .txtFollowingPkgsVersionCantBeMet,
        "keeping the newer version: "
      ), verbose = verbose, verboseLevel = 1)
      cols <- c("Package", "packageFullName", "versionSpec")
      cols2 <- setdiff(cols, "packageFullName")
      cols3 <- c(cols, "versionToKeep")
      violationsDF <- pkgDT[violation2 %in% TRUE & !is.na(versionSpec), ..cols]
      # can't use setorderv on versions b/c stored as character vector
      orderVersions <- order(violationsDF[[cols2[1]]],
                             package_version(violationsDF[[cols2[[2]]]]),
                             decreasing = TRUE)
      violationsDF <- violationsDF[orderVersions,]
      violationsDF <- violationsDF[, versionToKeep := {
        ver <- rep("", length = .N)
        ver[1] <- versionSpec[1]
        ver
      }, by = "Package"][, ..cols3]
      messageDF(verbose = verbose, verboseLevel = 1, violationsDF)
      if (grepl("remove|rm", ifViolation[1])) {
        ## Capture the rejected `==` rows BEFORE filtering so we can pin
        ## survivors to the minimum that satisfies the surviving
        ## inequality. Symmetric with the violation block above.
        rm <- pkgDT[!(violation2 %in% TRUE & !inequality %in% "==" | violation2 %in% FALSE)]
        pkgDT <- pkgDT[violation2 %in% TRUE & !inequality %in% "==" | violation2 %in% FALSE]
        .pinSurvivorToMinimumAfterExactReject(pkgDT, rm)
      }
    }

    pkgDT[, keepCols3 := if (any(isEquals %in% TRUE) && any(EqualsDoesntViolate %in% TRUE)) {
      .I[isEquals %in% TRUE & EqualsDoesntViolate %in% TRUE][1]
    } else {
      .I
    },
    by = "Package"
    ]

    pkgDT <- pkgDT[unique(keepCols3)]

    # get rid of the GT if they are TRUE
    pkgDT[, remove := (isGT %in% TRUE & GTDoesntViolate %in% TRUE)]
    if (any(pkgDT$remove))
      pkgDT <- pkgDT[!remove %in% TRUE]


    set(pkgDT, NULL, c("isEquals", "hasEqualsAndInequals", "EqualsDoesntViolate", "keepCols3"), NULL)
  }

  if (any(pkgDT$oppositeInequals)) {
    whOppositeInequals <- which(pkgDT$oppositeInequals)
    pkgDT[whOppositeInequals,
          violationsDoubleInequals := detectDoubleInequalsViolations(inequality, versionSpec, .N)
          , by = "Package"]
    if (grepl("remove|rm", ifViolation[1]) && any(pkgDT$violationsDoubleInequals[whOppositeInequals])) {
      set(pkgDT, NULL, "keepCols4", TRUE)
      pkgDT[whOppositeInequals, keepCols4 := !grepl("<", pkgDT[["inequality"]][whOppositeInequals]), by = "Package"]
      rm <- pkgDT[which(!keepCols4)]
      pkgDT <- pkgDT[which(keepCols4)]
      pkgDT[Package %in% rm[["Package"]], installResult := msgPackageViolation]
      set(pkgDT, NULL, c("violationsDoubleInequals", "keepCols4"), NULL)
    }

  }
  pkgDT
}

# ---------------------------------------------------------------------------
# .pinSurvivorToMinimumAfterExactReject: called from
# confirmEqualsDontViolateInequalitiesThenTrim after we've dropped a
# `==X` row because some other constraint (typically `>=Y` with Y > X)
# can't be reconciled. For each Package whose `==X` got rejected this
# way, rewrite the surviving `>=Y` row(s) as `==Y` (mutates
# `pkgDT` in place, including `packageFullName` so downstream pak ref
# construction picks up the pin). A surviving `>Y` is left as it is:
# `==Y` does not satisfy it.
#
# Why: the rejected `==X` represented user intent ("as old as
# possible"). Latching the surviving floor to its minimum keeps as
# close to that intent as the surviving constraint allows, instead
# of letting pak fetch CRAN's latest. End-to-end driver: user listed
# `c("stringfish (==0.17.0)", ...)` while another package required
# `stringfish (>= 0.18.0)`; previous behaviour kept `>= 0.18.0` and
# pak installed `0.19.0`. Now we pin to `== 0.18.0`.
# ---------------------------------------------------------------------------
.pinSurvivorToMinimumAfterExactReject <- function(pkgDT, rm) {
  if (!is.data.table(rm) || !NROW(rm)) return(invisible(pkgDT))
  if (!all(c("Package", "inequality") %in% names(rm))) return(invisible(pkgDT))
  rejectedExactPkgs <- rm[inequality %in% "==", unique(Package)]
  if (!length(rejectedExactPkgs)) return(invisible(pkgDT))
  toPin <- pkgDT$Package %in% rejectedExactPkgs &
           pkgDT$inequality %in% ">=" &
           !is.na(pkgDT$versionSpec) &
           nzchar(pkgDT$versionSpec)
  if (!any(toPin)) return(invisible(pkgDT))
  pkgDT[which(toPin), `:=`(
    inequality = "==",
    packageFullName = paste0(Package, " (== ", versionSpec, ")")
  )]
  invisible(pkgDT)
}

detectDoubleInequalsViolations <- function(inequality, versionSpec, N) {
  {
    res <- logical(N)
    whGT <- grep(">", inequality)
    whLT <- grep("<", inequality)
    res[whLT] <- mapply(whL = whLT, function(whL) {
      all(compareVersion2(rep(versionSpec[whL], length(whGT)), versionSpec[whGT], inequality[whGT]))
    })
    res[whGT] <- mapply(whG = whGT, function(whG)
      compareVersion2(rep(versionSpec[whG], length(whLT)), versionSpec[whLT], inequality[whLT]))
    return(!res)
  }
}

compareVersion3 <- function(.N, isGT, versionSpec, inequality) {
  out <- rep(NA, length = .N)
  wh <- which(isGT)
  whNot <- which(!isGT)
  if (length(wh)) {
    out[wh] <-
      unlist(
        Map(verSpec = versionSpec[wh], function(verSpec) {
          all(compareVersion2(versionSpec[whNot], verSpec, inequality[whNot]))
        })
      )
    if (is(out[wh], "try-error")) {
      browserDeveloper("Error 844; please contact developer")
    }
    out
  }
  out
}

#' Collapse redundant package specifications
#'
#' Given package specifications that may name the same package more than once --
#' e.g. `"pkg"`, `"pkg (>= 1.0)"` and `"user/pkg@branch"` -- reduce them to one
#' entry per package, keeping the most specific requirement. This is the
#' reduction `Require()` applies to a dependency set before installing, exposed
#' because packages that assemble their own `reqdPkgs`-style lists need the same
#' rule to agree with what `Require()` will actually do.
#'
#' @param pkgInstall Package specifications: a character vector, or a
#'   `data.table` as produced internally by `Require`.
#' @param repos,purge,libPaths Unused; retained so existing positional calls
#'   keep working.
#' @param verbose Numeric or logical, controlling messaging verbosity.
#' @param type Package type, as in [utils::install.packages()].
#'
#' @return A `data.table` with one row per package, with redundant entries
#'   removed. Callers wanting the specifications back as text take the
#'   `packageFullName` column.
#'
#' @family version specifications
#' @export
#' @examples
#' trimRedundancies(c("data.table", "data.table (>= 1.14.0)"))
#'
#' @importFrom data.table rleid
trimRedundancies <- function(pkgInstall, repos = NULL, purge = NULL, libPaths = NULL,
                             verbose = getOption("Require.verbose"),
                             type = getOption("pkgType")) {
  if (!is.data.table(pkgInstall)) {
    pkgInstall <- toPkgDT(pkgInstall)
    pkgInstall <- parsePackageFullname(pkgInstall)
  }
  if (NROW(pkgInstall)) {
    pkgInstall <- removeDups(pkgInstall)
    if (anyDuplicated(pkgInstall[["Package"]])) {
      if (!is.null(pkgInstall[[hasHEADtxt]])) {
        hasHeadRows <- which(pkgInstall[[hasHEADtxt]] %in% TRUE)
        whToRM <- which(pkgInstall[["Package"]] %in% pkgInstall[hasHeadRows][["Package"]])
        whToRM <- setdiff(whToRM, hasHeadRows)
        if (length(whToRM))
          pkgInstall <- pkgInstall[-whToRM]
      }

      versionSpecNotNA <- !is.na(pkgInstall$versionSpec)
      if (any(versionSpecNotNA)) {
        verSpec <- pkgInstall$versionSpec[versionSpecNotNA]
        isHEAD <- verSpec %in% "HEAD"
        verSpec[isHEAD] <- "0.0.0"
        verSpec <- sub("^([0-9]+)$", "\\1.0", verSpec) # package_version() needs two parts: "3" is "3.0"
        ord <- order(package_version(verSpec),
                     decreasing = TRUE, na.last = TRUE
        ) # can't use setorderv because data.table can't sort on package_version class
      } else {
        ord <- seq(NROW(pkgInstall))
      }

      pkgInstallTmp <- list()
      if (any(versionSpecNotNA)) {
        pkgInstallTmp[[1]] <- pkgInstall[versionSpecNotNA][ord]
      } # use the order to reorder them. It is not sort key.
      if (any(!versionSpecNotNA)) {
        pkgInstallTmp[[2]] <- pkgInstall[versionSpecNotNA %in% FALSE]
      }
      pkgInstall <- rbindlist(pkgInstallTmp)
      # set(pkgInstall, NULL, "versionSpecGroup", data.table::rleid(pkgInstall$versionSpec))
      setOrderOn <- list(colm = c("Package", # "versionSpecGroup",
                                  "inequality", "repoLocation"),
                         ordr = c(1L, # 1L,
                                  -1L, 1L))
      setDT(setOrderOn)
      setOrderOn <- setOrderOn[setOrderOn$colm %in% colnames(pkgInstall)]
      setorderv(pkgInstall, setOrderOn$colm, #c("Package", "versionSpecGroup", "inequality", "repoLocation"),
                order = setOrderOn$ordr, na.last = TRUE)

      pkgAndInequality <-
        intersect(colnames(pkgInstall), c("Package", "inequality", "repoLocation"))#, "versionSpecGroup")

      pkgInstall[, keepBasedOnRedundantInequalities :=
                   unlist(lapply(.I, function(ind) {
                     ifelse(is.na(inequality), ind,
                            ifelse(inequality == ">=", .I[1], ifelse(inequality %in% c("<=", "<"), tail(.I, 1), .I))
                     )
                   })),
                 by = pkgAndInequality
      ]

      pkgInstall <- pkgInstall[unique(keepBasedOnRedundantInequalities)]
      set(pkgInstall, NULL, "keepBasedOnRedundantInequalities", NULL)
      pkgInstall <- confirmEqualsDontViolateInequalitiesThenTrim(pkgInstall)

      if (any(pkgInstall[["inequality"]] %in% c(">", "<"))) {
        pkgInstall[, keepBasedOnRedundantInequalities :=
                     unlist(lapply(.I, function(ind) {
                       ifelse(is.na(inequality), ind,
                              ifelse(inequality == ">", .I[1], ifelse(inequality == "<", tail(.I, 1), .I))
                       )
                     })),
                   by = pkgAndInequality
        ]
        pkgInstall <- pkgInstall[unique(keepBasedOnRedundantInequalities)]
        set(pkgInstall, NULL, "keepBasedOnRedundantInequalities", NULL)
        pkgInstall <- confirmEqualsDontViolateInequalitiesThenTrim(pkgInstall)

      }
      pkgInstall <- trimRedundantVersionAndNoVersion(pkgInstall)
      # pkgInstall <- removeDups(pkgInstall)
    }
  }
  pkgInstall[]
}

trimRedundantVersionAndNoVersion <- function(pkgInstall) {
  set(pkgInstall, NULL, "hasVers", !is.na(pkgInstall$versionSpec))
  hasV <- pkgInstall$hasVers == TRUE
  pkgInstall[, `:=`(
    atLeastOneWithVersionSpec = any(hasVers)
    # Current = all(Current == TRUE)
  ), by = "Package"]
  pkgInstall <-
    pkgInstall[!(pkgInstall$atLeastOneWithVersionSpec == TRUE &
                   pkgInstall$hasVers == FALSE)] # remove cases where no version spec >1 case
}


parsePackageFullname <- function(pkgDT, sorted = TRUE) {
  set(pkgDT, NULL, "versionSpec", extractVersionNumber(pkgDT[["packageFullName"]]))
  wh <- which(!is.na(pkgDT$versionSpec))
  if (length(wh)) {
    set(pkgDT, wh, "inequality", extractInequality(pkgDT[["packageFullName"]][wh]))
  } else {
    set(pkgDT, NULL, "inequality", NA_character_)
  }
  # pkgDT[!is.na(pkgDT$versionSpec), inequality := extractInequality(pkgDT[["packageFullName"]])]
  if (isTRUE(sorted))
    setorderv(pkgDT, c("Package", "versionSpec"), order = c(1L, -1L), na.last = TRUE)
  pkgDT
}

NoPkgsSupplied <- "No packages supplied"

HEADgrepWithParentheses <- " *\\(HEAD\\)"
hasHEADtxt <- "hasHEAD"

packageFullNameFromSnapshot <- function(snapshot) {
  isGH <- !is.na(snapshot$GithubRepo) & nzchar(snapshot$GithubRepo)
  out <- ifelse(isGH,
                paste0(
                  snapshot$GithubUsername, "/", snapshot$GithubRepo, "@",
                  snapshot$GithubSHA1
                ), snapshot[["Package"]]
  )
  ## Only append "(==Version)" for non-GitHub rows with a Version. A GH ref
  ## already has its identity locked by the SHA; appending "(==NA)" produces
  ## a malformed ref like "owner/repo@sha@NA" downstream and pak fails to
  ## resolve it.
  hasVersion <- !is.na(snapshot[["Version"]]) & nzchar(snapshot[["Version"]])
  appendVer <- hasVersion & !isGH
  out[appendVer] <- paste0(out[appendVer], " (==", snapshot[["Version"]][appendVer], ")")
  out <- addNamesToPackageFullName(out, snapshot[["Package"]])
  out
}

#' Update installed packages with latest available versions
#'
#' Similar to `update.packages`, but works for archived, non-archived,
#' and Github packages.
#'
#' @param libPaths The library to update; defaults to `.libPaths()[1]`
#' @param purge Logical. Should the assessment of `installed.packages` purge the cached
#'   version. Default is `FALSE`
#' @param packages `NULL`, the default, updates every package installed in `libPaths`.
#'   Otherwise, a character vector of packages (as for [Require()]): these are
#'   updated, or installed if missing, together with all of their dependencies
#'   (recursively), each to the latest GitHub commit of its branch or the latest CRAN
#'   release, like `pak::pak(packages, upgrade = TRUE)`. To update only the named
#'   packages, and a dependency only when it fails a version floor, use
#'   [UpdateOrInstall()].
#' @inheritParams Require
#' @return Run for its side effect, namely, updating installed packages to their latest
#' possible state, whether they are on CRAN currently, archived, or on GitHub.
#' @export
#'
updatePackages <- function(libPaths = .libPaths()[1], purge = FALSE,
                           verbose = getOption("Require.verbose"), packages = NULL) {

  libPaths <- doLibPaths(libPaths, standAlone = FALSE)

  ip <- doInstalledPackages(libPaths, purge, includeBase = FALSE)

  if (is.null(packages)) {
    pkgs <- installedHEADspecs(ip)
  } else {
    # named packages and their whole dependency tree, each as one (HEAD) request;
    # one that is installed keeps the GitHub ref (or CRAN) it was installed from
    packages <- parseMultiLinePackages(packages)
    req <- addHEAD(packages)
    deps <- unlist(pkgDep(req, libPaths = libPaths, recursive = TRUE, purge = purge,
                          verbose = verbose), use.names = FALSE)
    pkgs <- addHEAD(c(req, deps[!extractPkgName(deps) %in% .basePkgs]))
    userGH <- extractPkgName(packages[isGH(packages)])
    fromIP <- extractPkgName(pkgs) %in% setdiff(ip[["Package"]], userGH)
    pkgs <- c(installedHEADspecs(ip[ip[["Package"]] %in% extractPkgName(pkgs[fromIP]), ]), pkgs[!fromIP])
  }

  # check for SHAs that need user input to update:
  pkgsSplit <- strsplit(pkgs, split = "@")
  hasHash <- mapply(pkg = pkgsSplit, function(pkg) {
    out <- FALSE
    if (length(pkg) > 1) {
      br <- strsplit(pkg[-1], split = " *\\(")[[1]][1]
      if (grepl("[[:alnum:]]{40}", br)) out <- TRUE
    }
    out
  })
  if (any(hasHash)) {
    message("These packages are installed with an exact hash from github; \n",
            "you want these updated? (if Y, then will take `main` branch; ",
            "if N, then no updates for those packages)")
    message(paste(pkgs[hasHash], collapse = "\n"))
    if (interactive()) {
      updated <- readline("Y or N: ")
    } else {
      updated <- "N"
    }
    updated <- tolower(updated)
    if (startsWith(updated, "y"))
      pkgs[hasHash] <- asHEAD(unlist(lapply(pkgsSplit[hasHash], function(x) x[[1]])))
    else {
      message("Not updating these packages")
      pkgs <- pkgs[!hasHash]
    }
  }

  Install(pkgs, libPaths = libPaths, purge = purge, verbose = verbose)
}

asHEAD <- function(x) paste0(x, " (HEAD)")

# One "(HEAD)" request per installed package: "account/repo@branch (HEAD)" for
# GitHub packages, "pkg (HEAD)" for the rest.
installedHEADspecs <- function(ip) {
  installedPkgSpecs(ip, ref = ip$GithubRef, ghSuffix = asHEAD(""), cranSuffix = asHEAD(""))
}

# One spec per installed package: "account/repo[/subfolder]@ref<ghSuffix>" for
# GitHub packages, "pkg<cranSuffix>" for the rest. Suffixes are vectors or length 1.
installedPkgSpecs <- function(ip, ref, ghSuffix = "", cranSuffix = "") {
  noSubFolder <- is.na(ip$GithubSubFolder) | !nzchar(ip$GithubSubFolder) | ip$GithubSubFolder == "NA"
  paste0(ifelse(
    !is.na(ip$GithubRepo),
    paste0(ip$GithubUsername, "/", ip$GithubRepo,
           ifelse(noSubFolder, "", paste0("/", ip$GithubSubFolder)),
           "@", ref, ghSuffix),
    paste0(ip[["Package"]], cranSuffix) # cran
  ))
}

getVersionOnReposLocal <- function(pkgDT) {
  if (nzchar(.requirePkgInfoDir())) {
    set(pkgDT, NULL, "tmpOrder", seq(NROW(pkgDT)))
    if (any(is.na(pkgDT[["VersionOnRepos"]]))) {
      pkgDTList <- split(pkgDT, !is.na(pkgDT[["VersionOnRepos"]]))
      if (!is.null(pkgDTList$`FALSE`)) {
        localFilesOuter <- dir(.requirePkgInfoDir())
        pkgNoVoR <- pkgDTList$`FALSE`
        wh <- pkgNoVoR[["repoLocation"]] %in% .txtGitHub
        if (any(wh)) {
          pkgNoVoR[which(wh %in% TRUE), localFile := {
            PackagePattern <- paste0("^", Package, ".*(\\_|\\-)+.*", Branch)
            localFiles <- grep(PackagePattern, localFilesOuter, value = TRUE) # can be length 0, 1, or >1 e.g., tar.gz, zip
            if (length(localFiles) == 0) {
              localFiles <- ""
            } else {
              isBinaryFile <- isBinary(localFiles)
              if (any(isBinaryFile %in% TRUE)) {
                localFiles <- localFiles[isBinaryFile]
              }
              if (length(localFiles) > 1) localFiles <- localFiles[1]
            }
            localFiles
          },
          by = seq(sum(wh))
          ]
          hasLocalNow <- (nchar(pkgNoVoR$localFile) > 0) %in% TRUE
          if (any(hasLocalNow %in% TRUE)) {
            pkgNoVoR[hasLocalNow, VersionOnRepos := extractVersionNumber(filenames = localFile)]
            pkgNoVoR[hasLocalNow, haveLocal := .txtLocal]
          }
          pkgDT <- rbindlistRecursive(pkgDTList) # the pkgNoVoR was just a pointer
          setorderv(pkgDT, "tmpOrder")
          set(pkgDT, NULL, "tmpOrder", NULL)
        }
      }
    }
  }

  pkgDT
}

browserDeveloper <- function(mess = "", envir = parent.frame()) {
  if (identical(SysInfo[["user"]], "emcintir")) {
    print(mess)
  } else {
    stop(mess)
  }
}

# For each requested package (GitHub or CRAN), replace all its requests with one
# "pkg (HEAD)", written "account/repo@branch (HEAD)" for GitHub. The ref kept is
# the one that wins without HEAD: a GitHub ref over a CRAN one, a ref naming a
# branch over one without, then the highest minimum version. Its other requests
# go if they have no version or a minimum version (">=", ">"), which the latest
# commit or release meets. A package with an exact or maximum pin ("==", "<=",
# "<") in any request is kept as requested, as are base packages.
addHEAD <- function(pkgs) {
  nm <- extractPkgName(pkgs)
  gh <- isGH(pkgs)
  minOrNone <- !grepl("\\(", pkgs) | grepl(HEADgrepWithParentheses, pkgs) |
    extractInequality(pkgs) %in% c(">=", ">")
  heads <- setdiff(unique(nm[minOrNone]), c(nm[!minOrNone], .basePkgs))
  for (p in heads) {
    wh <- which(nm == p)
    cand <- if (any(gh[wh])) wh[gh[wh]] else wh
    ver <- extractVersionNumber(pkgs[cand])
    ver[!grepl("^[0-9]+[.-][0-9.-]*$", ver)] <- "0.0"
    best <- cand[order(!grepl("@", pkgs[cand]), -xtfrm(package_version(ver)))[1]]
    pkgs[wh[1]] <- asHEAD(trimVersionNumber(pkgs[best]))
    pkgs[wh[-1]] <- NA
  }
  pkgs[!is.na(pkgs)]
}

isGitHub <- function(pkg, filenames) {
  if (!missing(filenames)) {
    isGH <- grepl("-[[:alnum:]]{40}_", basename(filenames))
  } else {
    isGH <- extractPkgGitHub(pkg)
    isGH <- !is.na(isGH)
  }
  isGH
}

#' @rdname Require
#' @export
#' @details
#' `Install` is the same as `Require(..., require = FALSE)`, for convenience.
Install <- function(packages, packageVersionFile,
                    libPaths, # nolint
                    install_githubArgs = list(),
                    install.packagesArgs = list(INSTALL_opts = "--no-multiarch"),
                    standAlone = getOption("Require.standAlone", FALSE),
                    install = TRUE,
                    repos = getOption("repos"),
                    purge = getOption("Require.purge", FALSE),
                    verbose = getOption("Require.verbose", FALSE),
                    type = getOption("pkgType"),
                    typeExplicit = !missing(type),
                    upgrade = FALSE,
                    ...) {

  if (!missing(packages)) {
    packagesSubstituted <- substitute(packages)
    packages <- substitutePackages(packagesSubstituted, parent.frame())
  }
  # Install() always installs, but takes "force" or "HEAD" from the option
  if (missing(install) && getOption("Require.install", TRUE) %in% c("force", "HEAD"))
    install <- getOption("Require.install")

  Require(packages,
          packageVersionFile,
          libPaths,
          install_githubArgs,
          install.packagesArgs,
          standAlone,
          install = install,
          require = FALSE,
          repos,
          purge,
          verbose,
          type,
          ## named, deliberately: `type` above is positional, so missing(type)
          ## inside Require() would always be FALSE when called from here and
          ## every Install() would look like an explicit type request
          typeExplicit = typeExplicit,
          upgrade,
          ...
  )
}

#' @rdname Require
#' @export
#' @details
#' `UpdateOrInstall(packages, ...)` is exactly `Install(packages, install = "HEAD", ...)`: every
#' package named is installed if missing, or updated to the latest commit of its
#' GitHub branch or the newest CRAN release if it is not current.
#' Dependencies are updated only when they fail a version floor, like
#' `pak::pak(upgrade = FALSE)`. To update the named packages and *all* their
#' dependencies, use [updatePackages()] with its `packages` argument.
UpdateOrInstall <- function(...) Install(..., install = "HEAD")

## Expand any character element containing newlines into one element per line,
## trimming whitespace and dropping blank or `#`-commented lines. Lets users
## paste a heredoc-style block into `Require()`, e.g.
##   Require("
##     dplyr
##     lme4
##     # ggplot2
##     PredictiveEcology/LandR@development
##   ")
## Single-line strings and named vectors (which can't contain newlines in
## practice) pass through untouched. If a named element somehow expands to
## more than one package the name is dropped, since one alias cannot map to
## several packages.
parseMultiLinePackages <- function(packages) {
  if (!is.character(packages) || !any(grepl("\n", packages, fixed = TRUE))) {
    return(packages)
  }
  hadNames <- !is.null(names(packages))
  nms <- if (hadNames) names(packages) else rep("", length(packages))
  parts <- Map(function(p, nm) {
    if (!grepl("\n", p, fixed = TRUE)) {
      out <- p
      names(out) <- nm
      return(out)
    }
    lines <- trimws(strsplit(p, "\n", fixed = TRUE)[[1]])
    lines <- lines[nzchar(lines) & !grepl("^#", lines)]
    if (!length(lines)) return(character(0))
    names(lines) <- if (nzchar(nm) && length(lines) == 1L) nm else rep("", length(lines))
    lines
  }, packages, nms)
  ## Strip Map's outer list names (which default to the input *values* when
  ## the input vector had no names) so unlist doesn't prefix them onto the
  ## inner names we set above.
  names(parts) <- NULL
  out <- unlist(parts, use.names = TRUE)
  if (is.null(out)) return(character(0))
  if (!hadNames || !any(nzchar(names(out)))) names(out) <- NULL
  out
}

substitutePackages <- function(packagesSubstituted, envir = parent.frame()) {

  ## `Require({ dplyr; lme4; PredictiveEcology/LandR@development })`:
  ## R's parser accepts a `{...}` block in place of a vector, so each line is
  ## a standalone expression we can deparse back into a package spec. This
  ## avoids the parse errors that would arise from passing bare unquoted
  ## names as positional args. Comments (`# ...`) are stripped by the parser
  ## before we ever see the tree, so they don't appear in the result.
  ## Version constraints like `pkg (>= 1.0)` still don't parse inside `{...}`
  ## and remain a parse error -- use the quoted/multi-line-string form for
  ## those.
  if (is.call(packagesSubstituted) &&
      identical(packagesSubstituted[[1L]], as.name("{"))) {
    exprs <- as.list(packagesSubstituted)[-1L]
    return(vapply(exprs, function(e) paste(deparse(e), collapse = ""),
                  character(1L)))
  }

  # Deal with non character strings first
  packages2 <- if (isTRUE(all(is.character(packagesSubstituted)))) {
    packagesSubstituted
  } else {
    deparse(packagesSubstituted)
  }
  isName <- is.name(packagesSubstituted)
  # isName <- is.name(packages2)
  if (isName) {
    packagesTmp2 <- get0(packages2, envir = envir)
    if (is(packagesTmp2, "list")) {
      kk <- lapply(packagesTmp2, substitutePackages, envir = envir)
    }
    if (is.character(packagesTmp2))
      packages <- packagesTmp2

    # packages <- packages2
  } else {
    isGH <- isGitHub(packages2)
    if (isTRUE(isGH)) {
      packages <- packages2
    } else {
      # if (length(packages2) > 1) {
      #   packagesTmp2 <- packages2
      # } else {
      #   # packagesTmp2 <- get0(packages2, envir = envir)
      #   # if (is.character(packagesTmp2))
      #   #   packages <- packagesTmp2
      # }
      # }

      # Recursion internally to c or list
      if (is.call(packagesSubstituted) && !is.character(packagesSubstituted) || is(packagesSubstituted, "list")) {
        packages <- try(eval(packagesSubstituted, envir = envir), silent = TRUE)
        if (is(packages, "try-error") || is(packagesSubstituted, "list")) {
          nams <- names(packagesSubstituted[-1])
          if (is.null(nams)) nams <- rep("", length(packagesSubstituted[-1]))
          packages <- unlist(Map(i = seq_len(length(packagesSubstituted[-1])) + 1,
                                 nam = nams, function(i, nam) {
                                   # First try to evaluate; only if fails do we do the recursion on each element
                                   out <- try(eval(packagesSubstituted[i], envir = envir), silent = TRUE) # e.g., paste("SpaDES (>= ",version,")")
                                   if (is(out, "try-error"))
                                     out <- substitutePackages(packagesSubstituted = as.list(packagesSubstituted)[[i]], envir = envir)
                                   if (!is.null(nam))
                                     if (nzchar(nam))
                                       names(out) <- nam
                                   out
                                 }))
        }
      }
    }
  }

  if (!exists("packages", inherits = FALSE))
    packages <- packages2

  packages
}

# The libraries Require.cloneFrom names. TRUE: the libraries R builds a
# session from (R_LIBS, R_LIBS_USER, R_LIBS_SITE). Never the target library
# `toLib` or R's own .Library.
cloneSources <- function(rcf = getOption("Require.cloneFrom"), toLib) {
  if (isTRUE(rcf))
    rcf <- unlist(strsplit(Sys.getenv(c("R_LIBS", "R_LIBS_USER", "R_LIBS_SITE")),
                           .Platform[["path.sep"]], fixed = TRUE))
  if (!is.character(rcf)) return(character())
  norm <- function(x) normalizePath(path.expand(x), winslash = "/", mustWork = FALSE)
  rcf <- unique(norm(rcf[nzchar(rcf)]))
  rcf <- rcf[dir.exists(rcf)]
  setdiff(rcf, norm(c(toLib, .Library)))
}

# The copies of `pkgs` in libraries `libs` that may be cloned (hard-linked or
# copied) instead of installed: built under this R version (and, if compiled,
# for this platform and not on Windows; see canClone()), readable, and not
# mid-install (00LOCK). pak /
# callr / processx / cli are never cloned -- they bundle native helper
# executables that don't survive a file-by-file copy (see .pakNoCopyPkgs()).
# One row per copy, in the order of `libs`.
clonablePackages <- function(libs, pkgs, toLib = NULL) {
  fields <- c("Built", "NeedsCompilation", "RemoteType", "RemoteSha", "GithubSHA1")
  ip <- do.call(rbind, lapply(libs, function(lib) {
    if (dir.exists(file.path(lib, "00LOCK"))) return(NULL)
    mess <- capture.output(
      type = "message",
      ip <- installed.packages(lib.loc = lib, fields = fields)
    )
    clearErrorReadRDSFile(mess, lib)
    ip <- ip[ip[, "Package"] %in% pkgs, , drop = FALSE]
    if (length(grep("Error in readRDS", mess))) # some packages in lib are broken
      ip <- ip[!ip[, "Package"] %in% unlist(unname(packageHasError(lib))), , drop = FALSE]
    # none of pkgs here; also, paste0("00LOCK-", character(0)) below is "00LOCK-"
    if (!NROW(ip)) return(NULL)
    ip[!dir.exists(file.path(lib, paste0("00LOCK-", ip[, "Package"]))), , drop = FALSE]
  }))
  if (is.null(ip)) return(data.table(Package = character(), LibPath = character(),
                                     Version = character()))
  ip <- canClone(ip)
  ip <- ip[!ip[, "Package"] %in% .pakNoCopyPkgs(), , drop = FALSE]
  # a package + version that failed the load check in toLib (cloneCheck.R)
  ip <- ip[!paste(ip[, "Package"], ip[, "Version"]) %in% cloneCheckExcluded(toLib), , drop = FALSE]
  as.data.table(ip)
}

# A copy built from a git remote (a development build): never cloned for a
# CRAN-style request, even at a version that meets it.
cloneIsDevBuild <- function(cp) {
  !is.na(cp[["RemoteType"]]) & !cp[["RemoteType"]] %in% c("standard", "any", "cran")
}

# Copy each package in `cp` (rows of clonablePackages()) from
# its library into `toLib`.
cloneCopies <- function(cp, toLib) {
  for (lib in unique(cp[["LibPath"]]))
    copyPackageFilesInner(cp[["Package"]][cp[["LibPath"]] == lib], fromLib = lib, toLib = toLib)
  cloneCheckRecord(cp, toLib) # loaded after the install; see cloneCheckStart()
}

# Copy each of `Packages` from `fromLib` into `toLib`. By default (`Require.cloneMethod = "copy"`) every
# file is copied, never hard-linked: a link makes two libraries share one inode, so a later in-place
# write to either (a second clone, a reinstall) empties the file in both (26,525 files in every
# library sharing them, 2026-11-25). Each package is copied into a working folder inside `toLib`
# (same file system) and renamed into place, so a clone replaces the whole package folder, and `toLib`
# is locked meanwhile so two processes cannot clone into it at once. With `"hardlinkReadOnly"`
# (experimental) only the per-file step changes; see linkPackageReadOnly().
copyPackageFilesInner <- function(Packages, fromLib, toLib, method = cloneMethod()) {
  checkPath(toLib, create = TRUE)
  withCloneLock(toLib, function(refreshLock) {
    lapply(Packages, function(packToClone) {
      from <- file.path(fromLib, packToClone)
      if (!dir.exists(from) || identical(normPath(from), normPath(file.path(toLib, packToClone))))
        return(invisible(FALSE))
      work <- tempfile("00CLONE-", tmpdir = toLib)
      on.exit(unlink(work, recursive = TRUE), add = TRUE)
      dir.create(work)
      ok <- (identical(method, "hardlinkReadOnly") && linkPackageReadOnly(from, work)) ||
        all(file.copy(from, work, recursive = TRUE, copy.date = TRUE))
      ok <- ok && replaceDirByRename(file.path(work, packToClone), file.path(toLib, packToClone))
      refreshLock() # a long clone must not look abandoned
      invisible(ok)
    })
  })
}

# `Require.cloneMethod`: "copy" (the default) or "hardlinkReadOnly". Never a link on Windows, and
# an unknown value is a warning and "copy". (A link that fails, e.g. across file systems, is
# handled per package by linkPackageReadOnly().)
cloneMethod <- function(method = getOption("Require.cloneMethod", "copy")) {
  method <- as.character(method)[1]
  if (is.na(method) || !method %in% c("copy", "hardlinkReadOnly")) {
    warning("Require.cloneMethod must be 'copy' or 'hardlinkReadOnly', not '", method, "'; using 'copy'",
            call. = FALSE)
    return("copy")
  }
  if (isWindows()) "copy" else method
}

# Top-level entries of an installed package that R CMD INSTALL makes itself (code, help, metadata).
# Everything else in an installed package came from its inst/ folder (data files, databases,
# templates), which a package may write into at run time, so linkPackageReadOnly() copies it.
.cloneLinkableTop <- c("DESCRIPTION", "NAMESPACE", "INDEX", "Meta", "R", "data", "demo", "doc",
                       "exec", "help", "html", "libs", "po")

# Experimental: make the folder `from` appear as `to`/<basename(from)> by hard-linking each file
# that R itself installed (see .cloneLinkableTop; files from inst/ are copied, keeping their mode),
# after taking the write bits off the source file. Permissions belong to the inode, so the file is
# read-only under every name and a later write in place (`file.copy(overwrite = TRUE)`, `writeBin()`)
# fails with EACCES instead of truncating the file in every library that shares it. Replacing a
# file or folder by rename needs only a writable directory, and directories are made new, not linked,
# so installs, `remove.packages()` and `unlink()` still work. Returns FALSE, leaving nothing behind
# in `to`, if anything fails (a symlink in the package, chmod not permitted, a link across file
# systems); the caller then copies. The cheap checks (symlinks, new folders) come first, then every
# file is linked, and only then are the sources chmodded (a link shares the inode, so the mode applies
# under both names). A failed link therefore changes no mode; a failed chmod puts back the modes of
# exactly the files it changed. Either way the fallback copy has the original modes. The shared files
# are writable for the moments between the links and the chmod, while the destination library is locked.
# (`link` and `chmod` are arguments so that tests can make them fail.)
linkPackageReadOnly <- function(from, to, link = file.link, chmod = Sys.chmod) {
  top <- file.path(to, basename(from))
  changed <- character()
  orig <- integer()
  ok <- tryCatch({
    files <- list.files(from, recursive = TRUE, all.files = TRUE, no.. = TRUE, include.dirs = FALSE)
    dirs <- setdiff(list.dirs(from, full.names = FALSE, recursive = TRUE), "")
    src <- file.path(from, files)
    mode <- as.integer(file.mode(src))
    orig <- setNames(mode, src)
    ro <- bitwAnd(mode, bitwNot(strtoi("222", 8L))) # no write bit for anyone
    lnk <- sub("/.*", "", files) %in% .cloneLinkableTop # the rest came from inst/: copied
    todo <- lnk & mode != ro
    all(!is.na(mode)) && !any(nzchar(Sys.readlink(src))) && dir.create(top) &&
      all(vapply(file.path(top, dirs), dir.create, logical(1))) &&
      all(suppressWarnings(link(src[lnk], file.path(top, files[lnk])))) &&
      all(file.copy(src[!lnk], file.path(top, files[!lnk]), copy.mode = TRUE, copy.date = TRUE)) &&
      { changed <- src[todo]; all(chmod(src[todo], mode = as.octmode(ro[todo]))) }
  }, error = function(e) FALSE)
  if (!isTRUE(ok)) {
    unlink(top, recursive = TRUE)
    if (length(changed)) Sys.chmod(changed, mode = as.octmode(orig[changed]))
  }
  isTRUE(ok)
}

# Put the folder `new` at `to` with file.rename(), never writing into `to`. An existing `to` is
# renamed aside first and removed only once `new` is in place; if that fails it is put back.
replaceDirByRename <- function(new, to) {
  old <- NULL
  if (dir.exists(to)) {
    old <- tempfile("00OLD-", tmpdir = dirname(to))
    if (!file.rename(to, old)) return(FALSE)
  }
  ok <- file.rename(new, to)
  if (!ok && !is.null(old)) file.rename(old, to)
  if (ok && !is.null(old)) unlink(old, recursive = TRUE)
  ok
}

# Run `fun(refreshLock)` holding an exclusive lock on library `lib`: the folder
# `00LOCK-RequireClone`, as R's own install makes 00LOCK-<pkg>. It is made complete, with a file
# `owner` holding the owner's token (pid, host, random) inside, in a temporary folder that is then
# renamed to the lock name: the rename fails if a lock exists, and a lock never exists without
# its owner. A lock is abandoned, and taken over, only if its owner is on this host and no longer
# running, or is on another host (or its liveness cannot be tested, as on Windows) and the lock
# has not been refreshed for `staleOtherHost` seconds. The owner refreshes the lock's time after
# each package. A takeover first renames the lock to a unique name, which only one process can
# do; if the folder renamed was not the one judged abandoned, it is put back. If the lock is
# lost anyway (a refresh finds another owner's token, or the folder gone), `fun` is run again once
# the lock is held again: cloning twice is harmless. filelock is neither an Import nor a Suggest
# of Require, so it is not used. Leftover working folders of an interrupted clone (`00CLONE-*`,
# `00OLD-*`) are removed once the lock is held.
withCloneLock <- function(lib, fun, wait = 300, staleOtherHost = 6 * 3600, noOwnerGrace = 60) {
  lock <- file.path(lib, "00LOCK-RequireClone")
  host <- Sys.info()[["nodename"]]
  readOwner <- function(l) tryCatch(readLines(file.path(l, "owner"), n = 1, warn = FALSE),
                                    error = function(e) character(0), warning = function(w) character(0))
  abandoned <- function(owner) {
    ageSecs <- tryCatch(as.numeric(difftime(Sys.time(), file.mtime(lock), units = "secs")),
                        error = function(e) 0)
    if (!length(owner) || !nzchar(owner)) return(isTRUE(ageSecs > noOwnerGrace)) # not a lock of ours
    parts <- strsplit(owner, " ", fixed = TRUE)[[1]]
    alive <- if (identical(parts[2], host) && !isWindows())
      tryCatch(isTRUE(tools::pskill(as.integer(parts[1]), 0)), error = function(e) NA) else NA
    if (is.na(alive)) isTRUE(ageSecs > staleOtherHost) else !alive
  }
  acquire <- function() {
    token <- paste(Sys.getpid(), host, format(as.numeric(Sys.time()) * 1e6, scientific = FALSE),
                   sample.int(.Machine$integer.max, 1))
    deadline <- Sys.time() + wait
    repeat {
      new <- tempfile("00LOCK-RequireCloneNew-", tmpdir = lib)
      dir.create(new)
      writeLines(token, file.path(new, "owner"))
      if (suppressWarnings(file.rename(new, lock))) return(token)
      unlink(new, recursive = TRUE)
      owner <- readOwner(lock)
      if (dir.exists(lock) && abandoned(owner)) {
        dead <- tempfile("00LOCK-RequireCloneDead-", tmpdir = lib)
        if (suppressWarnings(file.rename(lock, dead))) {
          if (identical(readOwner(dead), owner)) unlink(dead, recursive = TRUE)
          else suppressWarnings(file.rename(dead, lock)) # a fresh lock slipped in between: give it back
        }
      } else if (Sys.time() > deadline) {
        stop("Another process has been cloning into ", lib, " for over ", wait, " seconds (",
             lock, "); if none is running, delete that folder")
      } else {
        Sys.sleep(0.1)
      }
    }
  }
  repeat {
    token <- acquire()
    mine <- function() identical(readOwner(lock), token)
    release <- function() if (mine()) unlink(lock, recursive = TRUE)
    refreshLock <- function() {
      if (!mine() || !isTRUE(suppressWarnings(Sys.setFileTime(lock, Sys.time()))))
        stop(structure(class = c("cloneLockLost", "error", "condition"),
                       list(message = paste0("the lock on ", lib, " was lost"), call = NULL)))
    }
    unlink(list.files(lib, "^00(CLONE|OLD)-", full.names = TRUE), recursive = TRUE)
    out <- tryCatch(list(value = fun(refreshLock)),
                    cloneLockLost = function(e) NULL,
                    finally = release())
    if (!is.null(out)) return(out$value)
  }
}


# If a list of dependencies includes Remotes from DESCRIPTION file
# mergeRemotes <- function(depsList) {
#   lapply(depsList, function(dep) {
#     pkgDT <- parseGitHub(dep)
#     isGH <- !is.na(pkgDT$githubPkgName)
#     ver <- extractVersionNumber(pkgDT[["packageFullName"]])
#     verNotGH <- ver[!isGH]
#     hasVerNotGH <- !is.na(verNotGH)
#     verGH <- ver[isGH]
#     wh1 <- which(!isGH)[hasVerNotGH]
#     ma1 <- match(pkgDT[["Package"]][!isGH], pkgDT[["Package"]][isGH]) |> na.omit()
#     ma2 <- match(pkgDT[["Package"]][isGH], pkgDT[["Package"]][!isGH]) |> na.omit()
#     wh <- which(!is.na(ma2))
#     hasVer2 <- hasVerNotGH[ma2]#[wh]
#     ineq <- extractInequality(pkgDT[["packageFullName"]][ma2][hasVer2])#[!isGH])
#     # ma[!is.na(ver)]
#     newPFN <- paste0(pkgDT[["packageFullName"]][isGH][ma1][hasVer2], " (", ineq, verNotGH[ma2][hasVer2], ")")
#     pkgDT[which(!isGH)[ma2][hasVer2], packageFullName := newPFN]
#     pkgDT <- pkgDT[-which(isGH)[hasVer2]]
#     pkgDT[["packageFullName"]]
#   })
# }

canClone <- function(ip) {
  keep <- correctBuilt(ip, RversionDot()) %in% TRUE
  # A copy has compiled code if R installed a libs/ folder (NeedsCompilation
  # is unreliable: tidyselect says "yes" and has none). It is cloned only when
  # built for this platform, and never on Windows (a loaded DLL is locked, so
  # a hard-linked one would block later updates in both libraries). The
  # platform is read from the installed DESCRIPTION: before R 4.6,
  # installed.packages() gives Built as the bare version ("4.5.3").
  pkgDir <- file.path(ip[, "LibPath"], ip[, "Package"])
  compiled <- dir.exists(file.path(pkgDir, "libs"))
  if (isWindows()) {
    keep <- keep & !compiled
  } else {
    # ... and only from a library on a local disk (isLocalLib())
    libs <- unique(ip[keep & compiled, "LibPath"])
    local <- setNames(isLocalLib(libs), libs)
    keep[keep & compiled] <- local[ip[keep & compiled, "LibPath"]]
    sameBuild <- vapply(pkgDir[keep & compiled], function(d) {
      built <- read.dcf(file.path(d, "DESCRIPTION"), fields = "Built")[1, 1]
      sub("^[^;]*; *([^;]*);.*$", "\\1", built) %in% R.version$platform
    }, logical(1))
    keep[keep & compiled] <- sameBuild
  }
  ip[keep, , drop = FALSE]
}

RversionDot <- function() {
  # This adds a trailing "." so that it is e.g., 4.3., not 4.3  because
  paste0(paste(R.version$major,
               gsub("^(.{1,2})\\..+$", "\\1", R.version$minor),
               sep = "."), ".")
}

correctBuilt <- function(ip, RversionDot) {
  # installed.packages() gives Built as the raw DESCRIPTION field in R >= 4.6
  # ("R 4.6.1; ; <date>; unix") and as the bare version before ("4.5.3"), so
  # drop any "R " before comparing.
  startsWith(sub("^R ", "", ip[, "Built"]), prefix = RversionDot)
}

matchWithOriginalPackages <- function(pkgDT, packages) {
  # might be missing `require` column
  colsToKeep <- intersect(colnames(pkgDT), c("Package", "loadOrder", "require"))
  packagesDT <- pkgDT[, ..colsToKeep]
  origPkgNames <- extractPkgName(packages)
  # Trigger join when: (a) pkgDT has transitive deps not in the user's list, OR
  # (b) some originally-requested package is absent from pkgDT (e.g. excluded
  #     because its version constraint could not be satisfied).
  if (isTRUE(!all(pkgDT[["packageFullName"]] %in% packages)) ||
      !all(origPkgNames %in% pkgDT$Package)) {
    # Some packages will have disappeared from the pkgDT b/c of trimRedundancies
    # or unsatisfiable version constraints. Right-join ensures every originally
    # requested package appears in the result.
    packagesDT <- unique(packagesDT, on = "Package")[
      toPkgDT(packages)[, c("Package", "packageFullName")], on = c("Package")]
    # Packages absent from pkgDT get require = NA from the join; coerce to FALSE
    # so callers receive a clean logical vector (not NA or logical(0)).
    if ("require" %in% names(packagesDT))
      set(packagesDT, which(is.na(packagesDT$require)), "require", FALSE)
  }
  unique(packagesDT)[]
}


packageHasError <- function(libs = .libPaths(), packages = NULL) {
  problems <- Map(lib = libs, function(lib) {
    pkgs <- dir(lib)

    # need to intersect packages with pkgs
    if (!is.null(packages))
      pkgs <- intersect(packages, pkgs)

    suppressWarnings(
      out <- Map(pkg = pkgs, function(pkg) {
        f <- system.file("Meta", "package.rds", package = pkg, lib.loc = lib)
        tryCatch({readRDS(f); FALSE}, error = function(e) TRUE)
      })
    )
    out <- out[unlist(out)]
    names(out)
  })
  if (!is.null(packages)) {
    problems <- Map(p = problems, function(p) p[p %in% packages])
  }
  problems
}

alreadyExistingDESCFile <- function(libPaths, Repo, Account, Branch, installResult, verbose) {
  alreadyExistingDESCRIPTIONFile <- file.path(libPaths[1], Repo, "DESCRIPTION")
  SHAonGH <- getSHAfromGitHubMemoise(repo = Repo, acct = Account, br = Branch, verbose = verbose)
  if (file.exists(alreadyExistingDESCRIPTIONFile)) {
    SHAonLocal <- installedSHA(alreadyExistingDESCRIPTIONFile)
    SHAonLocal <- unique(SHAonLocal)[1] # seems like it can be >1, which is an error
    # SHAonGH <- if (identical(SHAonGH, SHAonLocal)) FALSE else SHAonGH
    if (identical(SHAonGH, SHAonLocal)) {
      messageVerbose(msgShaNotChanged(Account, Repo, Branch),
                     verbose = verbose, verboseLevel = 1
      )
      installResult <- .txtShaUnchangedNoInstall
    }
  } else {
    SHAonLocal <- ""
  }
  list(SHAonLocal, SHAonGH, installResult)
}

packVer <- function(package, lib.loc = .libPaths()[1]) {
  DESCRIPTIONFileVersionV(file.path(lib.loc, package, "DESCRIPTION"))
}


clearErrorReadRDSFile <- function(mess, libPath = .libPaths()[1]) {
  if (length(mess)) {
    if (isTRUE(any(grepl("Error in readRDS", mess)))) {
      dd <- dir(libPath, full.names = TRUE)
      a <- lapply(grep("_cache$", dd, value = TRUE, invert = TRUE), function(d)
        tryCatch(readRDS(file.path(d, "Meta", "package.rds")), silent = TRUE,
                 error = function(e) {print(d); unlink(d, recursive = TRUE)}))
    }
  }
}


# A package can end up installed at a version that satisfies the request while an
# OLDER, insufficient version is still LOADED in the session -- e.g. a dependency
# (reproducible) pulled in via another package's `Imports` from a different
# library before the satisfying version was installed. R cannot hot-swap a loaded
# namespace, so the session keeps using the stale version (and `find.package()`
# returns its path) until R is restarted. Flag those rows with an installResult
# containing "restart" so the existing "Please restart R" warning fires -- without
# this, Require silently installs the new version and the user keeps running the
# old one. Fires whenever the LOADED version fails the constraint but the on-disk
# (installed) version meets it, regardless of whether the install happened this
# call (covers a satisfying version already on disk from a prior run too).
flagRestartForLoadedInsufficient <- function(pkgDT) {
  if (!NROW(pkgDT) ||
      !all(c("Package", "versionSpec", "inequality", "Version") %in% names(pkgDT)))
    return(pkgDT)
  loaded <- setdiff(loadedNamespaces(), .basePkgs)
  if (!length(loaded)) return(pkgDT)
  for (i in seq_len(NROW(pkgDT))) {
    pkg <- pkgDT[["Package"]][i]
    if (!pkg %in% loaded) next
    ## A `(HEAD)` row installed in this call (install = "HEAD") has no version
    ## constraint to test: the loaded copy is stale whenever the install ran.
    if (all(c(hasHEADtxt, "needInstall", "installResult") %in% names(pkgDT)) &&
        isTRUE(pkgDT[[hasHEADtxt]][i]) && pkgDT[["needInstall"]][i] %in% .txtInstall &&
        pkgDT[["installResult"]][i] %in% "OK") {
      set(pkgDT, i, "installResult",
          paste0("Need to restart R (loaded ", getNamespaceVersion(pkg), "; HEAD installed)"))
      next
    }
    vSpec <- pkgDT[["versionSpec"]][i]
    ineq  <- pkgDT[["inequality"]][i]
    if (is.na(vSpec) || !nzchar(vSpec) || is.na(ineq) || !nzchar(ineq)) next
    loadedVer <- tryCatch(as.character(getNamespaceVersion(pkg)),
                          error = function(e) NA_character_)
    if (is.na(loadedVer) || !nzchar(loadedVer)) next
    if (isTRUE(compareVersion2(loadedVer, vSpec, ineq))) next     # loaded already OK
    instVer <- pkgDT[["Version"]][i]
    if (!is.na(instVer) && nzchar(instVer) && !identical(loadedVer, instVer) &&
        isTRUE(compareVersion2(instVer, vSpec, ineq))) {
      set(pkgDT, i, "installResult",
          paste0("Need to restart R (loaded ", loadedVer, " < required ",
                 ineq, " ", vSpec, "; ", instVer, " installed)"))
    }
  }
  pkgDT
}

needToRestartR <- function(pkgDT) {
  whNeedInstall <- pkgDT[["needInstall"]] %in% .txtInstall
  toRm <- pkgDT[["Package"]][whNeedInstall] %in% extractPkgName(unlist(.RequireDependencies))
  if (any(toRm)) {
    NeedRestart <- if (getOption("Require.installPackagesSys") > 0) {
      # Can install when in a different process
      pkgDT[["Package"]][whNeedInstall][toRm] %in% "Require"
    } else {
      FALSE
    }

    whRm <- which(whNeedInstall)[toRm]

    # Try to install them anyway, but it will fail and report error
    # set(pkgDT, whRm, "needInstall", .txtDontInstall)

    set(pkgDT, whRm, "installed", TRUE)
    set(pkgDT, whRm, "installResult", "Can't install Require dependency")
    if (any(NeedRestart))
      set(pkgDT, whRm, "installResult", "Need to restart R")
  }
  pkgDT
}


macBinaryFileExtNoDot <- "tgz"
macBinaryFileExt <- paste0(".", macBinaryFileExtNoDot)
macBinaryFileExtGrep <- gsub("\\.", "\\\\.", macBinaryFileExt)
