msgPackageViolation <- "Package version violation detected; installing this"
.txtMsgIsInUse <- "in use and will not be installed"
comma <- ", "

.txtGetArchiveDetailsInner <- "getArchiveDetailsInner"
.txtGetSHAfromGitHub <- "getSHAfromGitHub"
.txtPkgHasGHP <- "hasGHP"
.txtPleaseRestart <- "Please restart R"
.txtPleaseChangeReqdVers <- "Please change required version"
.txtInternetExistsTime <- "internetExistsTime"
.txtInternetExists <- "internetExists"
.txtCntInstllDep <- "Can't install dependency"
.txtConflictsWith <- "Conflicts with"

.txtNoInternetNoLocalCantInstall <- "No internet and no local copy; can't install"

.txtMissingValueWhereTFNeeded <- "missing value where TRUE/FALSE needed"
.txtUnableToAccessIndex <- "unable to access index"
# Benign side effects of base R's available.packages() trying PACKAGES.rds first
# and falling through to PACKAGES.gz. r-universe never serves PACKAGES.rds, so
# these warnings fire on every successful r-universe fetch.
.txtBenignAvailPkgsWarns <- paste(
  "cannot open URL .*PACKAGES\\.rds.*404",
  "downloaded length 0 != reported length [0-9]+",
  sep = "|"
)
.txtGitHub <- "GitHub"
.txtCouldNotBeInstalled <- "could not be installed"
.txtCldNotSlvPkgDeps <- "Could not solve package dependencies"
.txtFailedToDLFrom <- "Failed to download.+from"
.txtPakNoPkgCalledPak <- "there is no package called 'pak'"
.txtPakProcessxExec <- "Native call to processx_exec failed"

## Guidance appended to the two pak failures a user cannot diagnose from the
## message pak gives them. Both are about *where pak lives*, which pak has no
## way to explain, so Require has to say it.
.txtPakNotOnLibPaths <- paste0(
  "\n\npak could not load itself in its own subprocess. pak does its work in a ",
  "subprocess that loads pak from the library path it inherits, so this means ",
  "no entry on .libPaths() has pak -- a pak loaded in *this* session does not ",
  "reach it. Install pak into one of .libPaths(), or pass a library that has ",
  "it, e.g.\n",
  "  setLibPaths(c(projLib, pakLib), standAlone = TRUE)\n",
  "If pak is on .libPaths() and this persists, its metadata cache may be ",
  "corrupt: try pak::meta_clean().")

.txtPakBrokenInstall <- paste0(
  "\n\nThis is pak's signature for a damaged pak installation: pak's embedded ",
  "callr/processx helper executables do not survive a file-by-file copy of a ",
  "library, which an rsync-style project bootstrap will do. find.package() ",
  "cannot detect it -- every file is present, they just do not run -- and ",
  "retrying cannot help, because a fresh subprocess loads the same copy. ",
  "Force one clean reinstall of pak with:\n",
  "  options(Require.forcePakReinstall = TRUE)")
.txtUnknownArchiveType <- "unknown archive type"
.txtFollowingPkgsVersionCantBeMet <- "The following shows packages whose version requirements can not be met; "

# "installation of package 'ccissr' had non-zero exit status"
# "installation of 2 packages failed"
.txtInstallationNonZeroExit <- "installation of.+had non-zero exit status"

# "installation of.+failed" # "installation of 2 packages failed:"
.txtInstallationPkgFailed <- "installation of.+failed"
.txtDidYouSpell <- "Did you spell the GitHub.com repository, package and or branch/gitRefs correctly?"

.txtGitHubCols <- list()
.txtGitHubCols$Br <- "Branch"
.txtGitHubCols$Repo <- "Repo"
.txtGitHubCols$GSF <- "GitSubFolder"
.txtGitHubCols$Acct <- "Account"

# .txtGitHubParsedCols <- c(.txt, "Repo", "Branch", "Account")

.txtDontInstall <- "dontInstall"
.txtInstall <- "install"
.txtLocal <- "Local"
## starts with "OK" (so it still counts as a usable package) but is not "OK" (nothing was installed, so it is not counted as installed)
.txtOKKept <- "OK; kept (unchanged)"
.txtShaUnchangedNoInstall <- "SHA unchanged; no install"

.txtNoneAvailable <- "noneAvailable"

.txtGitHubMissingToken <- "GitHub repository not accessible does it need authentication? "

messageCantFind <- function(br, acct, repo)
  paste0("Can't find ", paste0(acct, "/", repo, "@", br), "; \n -- does it exist? --")

GitHubMessage <- 0


messageCantInstallNoVersion <- function(packagesFullName) {
  N <- unique(packagesFullName)
  dd <- singularPlural(c("doesn't", "don't"), l = N)
  vv <- singularPlural(c("specification", "specifications"), l = N)
  turquoise(
    paste(unique(packagesFullName), collapse = comma),
    " ", .txtCouldNotBeInstalled, "; package ", dd ,
    " exist or the version ", vv," cannot be met"
  )
}

messageCantInstallNoInternet <- function(packagesFullName) {
  turquoise(
    paste(unique(packagesFullName), collapse = comma),
    " ", .txtCouldNotBeInstalled, "; no internet"
  )
}


msgPleaseChangeRqdVersion <- function(Package, ineq, newVersion) {
  paste0(.txtPleaseChangeReqdVers, " e.g., ",
         paste0(Package, " (", ineq, newVersion,")"))
}


## The GitHub spelling of msgPleaseChangeRqdVersion().
##
## A GitHub ref names a *branch*, so an unsatisfiable `>=` floor on one usually
## means the ref points at the wrong branch -- not that the floor is too high.
## `FOR-CAST/nrvtools (>= 0.2.11)` resolves to the default branch, which had
## 0.2.9; 0.2.11 existed all along, on `development`. The CRAN spelling of this
## message ("Please change required version e.g., nrvtools (>=0.2.9)") is then
## the exact opposite of the fix, and reads as though the requested version does
## not exist anywhere. Name the ref, the branch it resolved to, and what that
## branch actually has, so the branch is the first thing the user checks.
##
## It still ends with msgPleaseChangeRqdVersion() verbatim, capital and all:
## `.txtPleaseChangeReqdVers` is a contract, not just prose. The suite greps
## warnings for it (setup.R's testWarnsInUsePleaseChange(), and
## test-01:254 for this very GitHub-ref case), so a version of this sentence
## that merely reads the same -- lower-cased to sit mid-sentence, say -- stops
## matching and takes those tests with it.
msgPleaseChangeRqdVersionGH <- function(packageFullName, ineq, versionSpec, newVersion) {
  ref <- trimVersionNumber(packageFullName)
  repo <- sub("@.*$", "", ref)
  branch <- if (grepl("@", ref)) sub("^.*@", "", ref) else "HEAD"
  branchTxt <- if (identical(branch, "HEAD")) "its default branch"
               else paste0("branch '", branch, "'")
  paste0(ref, ": ", branchTxt, " has ", newVersion, ", which does not satisfy '",
         ineq, " ", versionSpec, "'. Another branch may -- e.g. `", repo,
         "@<branch> (", ineq, " ", versionSpec, ")`. ",
         msgPleaseChangeRqdVersion(ref, ineq, newVersion), " if no branch has it")
}


## Picks the spelling that fits the ref: `packageFullName` is what the user
## actually wrote, so a GitHub ref gets the branch-aware message and everything
## else keeps the CRAN one.
msgUnsatisfiedVersion <- function(packageFullName, Package, ineq, versionSpec,
                                  newVersion) {
  isGHref <- !is.null(packageFullName) && length(packageFullName) == 1L &&
    !is.na(packageFullName) && isGH(packageFullName)
  if (isGHref)
    msgPleaseChangeRqdVersionGH(packageFullName, ineq = ineq,
                                versionSpec = versionSpec, newVersion = newVersion)
  else
    msgPleaseChangeRqdVersion(Package, ineq = ">=", newVersion = newVersion)
}


msgShaNotChanged <- function(Account, Repo, Branch) {
  paste0("Skipping install of ", paste0(Account, "/", Repo, "@", Branch),
         ", the SHA1 has not changed from last install")
}


paste0WithLineFeed <- function(mess, lineWidth = getOptionWidthWithBuffer()) {

  lapply(mess, function(m) {
    if (nchar(m) > lineWidth) {
      nch <- lineWidth
      m <- gsub(paste0('(.{1,',nch,'})(\\s|$)'), '\\1\n', m)
    }
    # remove last one
    m <- gsub("\n$", "", m)
    m
  })
  mess
}

getOptionWidthWithBuffer <- function(buff = 10) getOption("width") - 10

msgStripColor <- function(msg) {
  gsub("\033\\[..{0,1}m", "", msg)
}
