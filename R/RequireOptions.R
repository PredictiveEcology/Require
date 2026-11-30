#' `Require` options
#'
#' These provide top-level, powerful settings for a comprehensive reproducible workflow.
#' See Details below.
#'
#' \describe{
#'   \item{`RequireOptions()`}{prints the default values of package options set at startup,
#'     which may have been changed (e.g., by the user) during the current session.}
#'   \item{`getRequireOptions()`}{prints the current values of package options.}
#' }
#'
#' @return A named list of the package options and their default values.
#' @export
#'
#' @details
#' Below are options that can be set with `options("Require.xxx" = newValue)`,
#' where `xxx` is one of the values below, and `newValue` is a new value to give
#' the option. Sometimes these options can be placed in the user's `.Rprofile`
#' file so they persist between sessions.
#'
#' Each option can also be given a startup value with an environment variable:
#' `R_REQUIRE_` followed by the option name in upper case with words separated
#' by `_`, e.g. `R_REQUIRE_CLONE_FROM=FALSE` for `Require.cloneFrom` or
#' `R_REQUIRE_OFFLINE_MODE=TRUE` for `Require.offlineMode`. `TRUE` and `FALSE` are read
#' as logical, a number as a number when the option is numeric, and anything
#' else as a comma-separated character vector. An option already set when
#' `Require` loads (e.g., in `.Rprofile`) takes precedence. The exception is
#' `cachePkgDir`, which uses `R_REQUIRE_PKG_CACHE`.
#'
#' The following options are likely of interest to most users:
#' \describe{
#' \item{`install`}{ Default: `TRUE`. This is the default argument to `Require`.
#'   If this is `FALSE`, then no installations
#'   will be attempted, and missing packages will result in an error.
#'   `"force"` reinstalls the requested packages. `"HEAD"` installs every
#'   requested package, GitHub or CRAN, if missing, and updates it if not
#'   current: to the latest commit of its branch (GitHub, as if written
#'   `"account/repo@branch (HEAD)"`) or the newest release (CRAN). This replaces a
#'   minimum version, `>=`; exact or maximum versions are kept. Dependencies are
#'   updated only when they fail a version floor. Loaded packages are installed
#'   too, with a warning to restart R. `UpdateOrInstall()` is the synonym;
#'   e.g. `options(Require.install = "HEAD")` before `setupProject()` to update
#'   all the project's packages. `Install` ignores `TRUE`/`FALSE` here
#'   (it always installs) but uses `"force"` and `"HEAD"`.}
#' \item{`cachePkgDir`}{ Deprecated and ignored: redirect pak's package cache
#'   with the `R_USER_CACHE_DIR` environment variable instead.
#'   `R_REQUIRE_PKG_CACHE` is deprecated for the same reason.}
#' \item{`otherPkgs`}{ Deprecated. Has no effect on installation; it is only
#'   returned by the deprecated [sourcePkgs()]. See also `spatialPkgs`.}
#' \item{`noRemotes`}{ Default: `FALSE`. If `TRUE`, GitHub-style specs
#'   (`account/repo@branch`) passed to `Require`/`Install` are rewritten to their
#'   bare package name (the version constraint, if any, is preserved). The
#'   packages are then resolved from `repos` (e.g., a CRAN-like or r-universe
#'   repository serving prebuilt binaries) instead of being cloned and built
#'   from GitHub source. This avoids the need for git authentication and a
#'   source-build toolchain (e.g., Rtools on Windows), which is useful for
#'   workshops and other binary-only setups. Because version constraints are
#'   kept, `repos` must provide a version that satisfies them, otherwise
#'   resolution will fail (rather than silently falling back to GitHub). Ensure
#'   the relevant repository (e.g., `predictiveecology.r-universe.dev`) is in
#'   `getOption("repos")`.}
#' \item{`purge`}{Default: `FALSE`. If set to (almost) all internal caches used
#'   by `Require` will be deleted and rebuilt. This should not generally be
#'   necessary as it will automatically be deleted after (by default) 1 hour (set
#'   via `R_AVAILABLE_PACKAGES_CACHE_CONTROL_MAX_AGE` environment variable in seconds).}
#' \item{`cloneFrom`}{ Default: `TRUE`. Libraries to clone packages from: any
#'   package that is to be installed and is already in one of them, in a usable
#'   form, is copied (never hard-linked, so a write to one library cannot change
#'   another) into the destination library instead of being downloaded and installed, which is
#'   much faster when populating a new project library. `TRUE` means the
#'   libraries R starts a session from (`R_LIBS`, `R_LIBS_USER`, `R_LIBS_SITE`);
#'   a character vector names the libraries; `FALSE` or `NULL` turns cloning
#'   off. The destination library and R's own `.Library` are never used.
#'   Only copies built under the same R minor version are cloned; a copy with
#'   compiled code also has to have been built for this platform and be in a
#'   library on a local disk, and is never cloned on Windows. After the
#'   install, every clone is loaded in a fresh R process; one that fails is
#'   deleted, installed normally, and never cloned into that library again. In
#'   an interactive session this check runs in the background and the next
#'   `Require()`/`Install()` on that library acts on it; otherwise the call
#'   waits for it. Never cloned: `pak`, `callr`, `processx` or `cli`, whose
#'   native helper executables do not survive a file-by-file copy, and never a
#'   copy that is mid-install or unreadable. A package already in the
#'   destination library is never overwritten. A GitHub package is cloned
#'   only from a copy of the same commit; a CRAN package never from a
#'   development (GitHub) build. A
#'   copy is used when its version meets the user's requirement and those of
#'   every package pak plans to install; of several copies, the version pak
#'   resolved is preferred, then the highest.}
#' \item{`cloneMethod`}{ Default: `"copy"`. How `cloneFrom` puts a package into the
#'   destination library: `"copy"` copies every file. `"hardlinkReadOnly"` is
#'   experimental: each file that R itself installed (R code, compiled code,
#'   help, metadata) is hard-linked, not copied, after the write
#'   permission is taken off the *source* file. Files the package ships in its
#'   `inst/` folder (data files, databases) are copied as usual, because a
#'   package may write into those. Permissions belong to the file,
#'   not to a name for it, so the file is read-only in every library that shares it,
#'   and writing into it in place (`file.copy(overwrite = TRUE)`, `writeBin()`,
#'   `cat >`) is an error instead of silently emptying the file in all of them.
#'   Replacing a file or folder by renaming one over it, as R's installer and
#'   `Require` do, needs only a writable folder and still works, as do
#'   `remove.packages()` and `unlink()`. **This mode changes the source library:
#'   its package files become read-only, so any tool that edits an installed
#'   package's files in place (a package that writes into its own folder at run
#'   time, a manual edit) now fails there and in every clone.** Installing a
#'   newer version into either library gives that library its own new files; the
#'   other keeps the old ones. Space is saved and cloning is faster, but nothing
#'   is shared across file systems or on Windows, where a package is copied; a
#'   package that cannot be chmodded or linked (a symlink in it, a source you do
#'   not own) is copied too, never left half-linked. Also set by the environment
#'   variable `R_REQUIRE_CLONE_METHOD`.}
#' \item{`downloadTimeout`}{Default: `300L` (seconds). Used as the floor for
#'   `options("timeout")` while `Require` itself downloads a file from GitHub
#'   ([.downloadFileMasterMainAuth()]). R's stock 60-second timeout is too
#'   short for slow connections. Package installs are downloaded by pak's own
#'   client and are not affected.}
#' \item{`spatialPkgs`}{ Deprecated. Has no effect on installation; it is only
#'   returned by the deprecated [sourcePkgs()]. See also `otherPkgs`.}
#' \item{`checkInternet`}{ Default: `TRUE`. Whether `Require` may run a short
#'   internet probe before work that needs the network. Results are cached for
#'   `Require.internetExistsTimeout` seconds (30). Setting this `FALSE` skips
#'   the probe at most call sites, but not those that pass `force = TRUE`,
#'   where failing late costs more than a 2-second check.}
#' \item{`forcePakReinstall`}{ Default: `FALSE`. Set `TRUE` to force one clean
#'   `install.packages("pak")` into the project library. This is the remedy for
#'   a pak whose bundled callr/processx helper executables no longer run --
#'   the state a file-by-file copy of a library leaves pak in. `find.package()`
#'   cannot detect that (every file is present, they just do not run), so the
#'   reinstall has to be asked for explicitly.}
#' \item{`installPackagesSys`}{ Default: `2L`. A remnant of the removed
#'   non-pak path. Its one remaining effect: when non-zero, updating `Require`
#'   itself is reported as needing a restart of R.}
#' \item{`offlineMode`}{ Default: `FALSE`. When `TRUE`, `Require` attempts no
#'   network access and installs only from local caches. It is also set
#'   automatically -- together with `Require.offlineModeSetAutomatically` --
#'   when an install fails and an internet probe finds no connection.}
#' \item{`packageVersionFile`}{ Default: `"packageVersions.txt"`. The default
#'   file path used by `pkgSnapshot()` when writing a snapshot.}
#' \item{`standAlone`}{ Default: `TRUE`. The default `standAlone` argument for
#'   `Require`, `Install` and `setLibPaths()`. `TRUE` means the given library
#'   path is used on its own, without the user and site libraries appended;
#'   `FALSE` appends them. It controls whether those libraries are added, not
#'   how many library paths may be given -- passing several is always allowed.}
#' \item{`updateRprofile`}{ Default: `FALSE`. Whether `setLibPaths()` also
#'   writes the library path into the project `.Rprofile`, so it persists
#'   across sessions.}
#' \item{`usePak`}{ Deprecated. The non-pak install path has been removed and
#'   pak is always used. Setting this to `FALSE` gives a warning once per
#'   session and is otherwise ignored.}
#' \item{`verbose`}{ Default: `1`. See ?Require. }
#' }
#'
#' @rdname RequireOptions
RequireOptions <- function() {
  optionsFromEnvVars(list(
    Require.cachePkgDir = "default",
    Require.checkInternet = TRUE,
    Require.cloneFrom = TRUE,
    Require.cloneMethod = "copy",
    Require.downloadTimeout = 300L,
    Require.install = TRUE,
    Require.installPackagesSys = 2L, # if (isMacOS()) 2L else 2L,
    Require.otherPkgs = c(
      "cpp11",
      "igraph",
      "Rcpp",
      "RcppParallel"
    ),
    Require.noRemotes = FALSE,
    Require.offlineMode = FALSE,
    Require.packageVersionFile = "packageVersions.txt",
    Require.purge = FALSE,
    Require.spatialPkgs = c(
      "lwgeom",
      "raster",
      "rgdal",
      "rgeos",
      "s2",
      "sf",
      "sp",
      "terra",
      "units"
    ), # c("raster", "s2", "sf", "sp", "units")
    Require.standAlone = TRUE,
    Require.usePak = TRUE,
    Require.forcePakReinstall = FALSE,
    Require.updateRprofile = FALSE,
    Require.verbose = 1
  ))
}

# The environment variable that sets an option's startup value:
# Require.cloneFrom -> R_REQUIRE_CLONE_FROM.
requireOptionEnvVar <- function(opt) {
  paste0("R_REQUIRE_", toupper(gsub("([a-z0-9])([A-Z])", "\\1_\\2", sub("^Require\\.", "", opt))))
}

# Replace each default in `opts` whose environment variable (see
# requireOptionEnvVar()) is set. TRUE/FALSE are read as logical, a number
# when the default is a number, anything else as a comma-separated character
# vector. Require.cachePkgDir is left out: it is deprecated, and has
# R_REQUIRE_PKG_CACHE.
optionsFromEnvVars <- function(opts) {
  for (nm in setdiff(names(opts), "Require.cachePkgDir")) {
    val <- trimws(Sys.getenv(requireOptionEnvVar(nm)))
    if (!nzchar(val)) next
    def <- opts[[nm]]
    new <- if (toupper(val) %in% c("TRUE", "FALSE")) {
      as.logical(toupper(val))
    } else if (is.numeric(def)) {
      num <- suppressWarnings(as.numeric(val))
      if (is.integer(def) && !is.na(num)) num <- as.integer(num)
      num
    } else {
      trimws(strsplit(val, ",", fixed = TRUE)[[1]])
    }
    if (length(new) == 1 && is.na(new)) {
      warning(requireOptionEnvVar(nm), " = '", val, "' is not a valid value for ", nm,
              "; using the default", call. = FALSE)
      next
    }
    opts[[nm]] <- new
  }
  opts
}

#' @export
#' @rdname RequireOptions
getRequireOptions <- function() {
  opts <- names(RequireOptions())
  vals <- lapply(opts, getOption)
  names(vals) <- opts

  return(vals)
}
