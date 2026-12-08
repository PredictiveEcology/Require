## Release information

Require 2.2.0 makes `pak` the only install path: the older path built on
`install.packages()` is removed, so a single resolver and installer handles
every request. The minimum R version rises to 4.3, the oldest version its
checks run on. Eleven packages leave Suggests: nine that nothing in the code
or tests used, plus tibble and rprojroot, whose last uses were removed or
rewritten in base R. `sys` leaves Imports. The rest is bug fixes found by a
large expansion of the unit tests; they are listed in NEWS.md.

## Test environments

* Ubuntu 24.04, R 4.6.1 (local, `R CMD check --as-cran` on the built tarball,
  with `NOT_CRAN` unset)
* win-builder: R-devel (2026-11-17 r90926), R 4.6.2 (release), R 4.5.3 (oldrelease)
* R-hub: macOS R 4.6.2 on x86_64 and arm64; macOS R 4.5.3; Windows R 4.6.2
* GitHub Actions: Ubuntu from R-devel to R 4.3, Windows from R-devel to R 4.4,
  macOS release, plus a run with dependencies installed into a library of
  their own

## R CMD check results

0 errors | 0 warnings | 1 note

The note came from the win-builder R-oldrelease (R 4.5.3) run, under "checking
CRAN incoming feasibility":

    Found the following (possibly) invalid URLs:
      URL: https://stackoverflow.com/a/36873741/3890027
        From: man/setLibPaths.Rd
        Status: 403
        Message: Forbidden

Stack Overflow returns 403 to non-browser clients; the link is valid. No other
platform reported it. It was also reported, and explained, for 2.1.1.

## Downstream dependencies

One reverse dependency on CRAN: SpaDES.core 3.2.1.

revdepcheck: 0 new problems, 0 packages failed to check. SpaDES.core 3.2.1
checks with status OK against both Require 2.1.1 and this version.
