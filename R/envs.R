newEmptyEnv <- function() {
  new.env(parent = emptyenv())
}

#' 1st level --> create the .pkgEnv object in Require
#' @param parentEnv The parent environment in which to make the new environment.
#'   Defaults to `asNamespace("Require")`
envPkgCreate <- function(parentEnv = asNamespace("Require")) {
  assign(.envPkgName, newEmptyEnv(), envir = parentEnv)
}

pkgEnv <- function(envir = .GlobalEnv) {
  memPersist <- isTRUE(getOption("Require.cachePersist", NULL))
  if (!memPersist)
    envir <- asNamespace("Require")
  env <- get0(.envPkgName, envir = envir, inherits = FALSE)
  if (is.null(env))
    env <- envPkgCreate(parentEnv = envir)
  env
}

# 2nd level
pkgEnvStartTimeCreate <- function() {
  assign(.envPkgStartTimeName, Sys.time(), envir = pkgEnv())
}

pkgEnvStartTime <- function() {
  get0(.envPkgStartTimeName, envir = pkgEnv())
}


#' 2nd level
pkgDepEnv <- function() {
  get0(.envPkgDepName, envir = pkgEnv())
}

envPkgDepCreate <- function() {
  assign(.envPkgDepName, newEmptyEnv(), envir = pkgEnv())
}


#' 2nd level
pakEnv <- function() {
  env <- get0(.envPakName, envir = pkgEnv())
  if (is.null(env)) {
    envPakCreate()
    env <- get0(.envPakName, envir = pkgEnv())
  }
  env
}

envPakCreate <- function() {
  assign(.envPakName, newEmptyEnv(), envir = pkgEnv())
}



# 2nd level
envPkgDepGitHubSHACreate <- function() {
  assign(.txtGetSHAfromGitHub, newEmptyEnv(), envir = pkgEnv())
}

envPkgDepGitHubSHA <- function() {
  get0(.txtGetSHAfromGitHub, envir = pkgEnv())
}


#' 3rd level  for deps #############################################
envPkgDepDepsCreate <- function() {
  if (is.null(pkgDepEnv()))
    envPkgDepCreate()
  assign(.envPkgDepDepsName, newEmptyEnv(), envir = pkgDepEnv())
}

envPkgDepDeps <- function() {
  if (is.null(pkgDepEnv()))
    envPkgDepCreate()
  get0(.envPkgDepDepsName, envir = pkgDepEnv())
}

envPkgDepArchiveDetailsInnerCreate <- function() {
  assign(.txtGetArchiveDetailsInner, newEmptyEnv(), envir = pkgEnv())
}

envPkgDepArchiveDetailsInner <- function() {
  get0(.txtGetArchiveDetailsInner, envir = pkgEnv())
}

.envPkgDepDepsName <- "deps"
.envPkgDepName <- "pkgDep"
.envPakName <- "pak"
.envPkgName <- ".Require.pkgEnv"
.envPkgStartTimeName <- "startTime"

archiveFile <- function(repo)
  sprintf("%s/src/contrib/Meta/archive.rds", repo)
