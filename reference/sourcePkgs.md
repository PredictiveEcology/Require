# A list of R packages that should likely be installed from Source, not Binary

Deprecated. This was the list of R packages that the non-pak install
path installed from source on Linux, even if `getOptions("repos")` was a
binary repository. That path has been removed, and the list no longer
affects installation. The function still returns the list, built from
the options `Require.spatialPkgs` and `Require.otherPkgs`.

## Usage

``` r
sourcePkgs(additional = NULL, spatialPkgs = NULL, otherPkgs = NULL)
```

## Arguments

- additional:

  Any other packages to be added to the other 2 argument vectors

- spatialPkgs:

  A character vector of package names that focus on spatial analyses.

- otherPkgs:

  A character vector of package names that often require system specific
  compilation.

## Value

A sorted concatenation of the 3 input parameters.
