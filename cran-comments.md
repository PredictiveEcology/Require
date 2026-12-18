## Release information

This is a quick update, 9 days after 2.2.0, to fix the ERROR on
r-oldrel-macos-arm64. One test used `aarch64-apple-darwin20` as an example of
"a platform other than this one"; on that machine it is this one, so the test
failed and no 2.2.0 binary was built there. That also gives the reverse
dependency SpaDES.core an ERROR on that platform ("Require unsuitable
version"). The test now uses a platform name that cannot match.

It also fixes a NOTE that Require caused in SpaDES.core's check on
r-devel-linux-x86_64-fedora-gcc ("non-standard things in the check directory:
'pak'"): under `R CMD check`, Require no longer copies 'pak' into the check
directory. The other changes are small bug fixes, listed in NEWS.md.

## Test environments

* Ubuntu 24.04, R 4.6.1 (local, `R CMD check --as-cran` on the built tarball,
  with `NOT_CRAN` unset)
* win-builder: R-devel (2026-12-16 r91107), R 4.6.2 (release), R 4.5.3 (oldrelease)
* R-hub: macOS arm64 R 4.5.3 (aarch64-apple-darwin20, the platform of the
  ERROR), macOS arm64 R 4.6.2, Windows R 4.6.2
* GitHub Actions: Ubuntu and Windows from R-devel to R 4.3, macOS release

## R CMD check results

0 errors | 0 warnings | 1 note

The note came from the win-builder R-oldrelease (R 4.5.3) run, under "checking
CRAN incoming feasibility": three URLs returned 403 Forbidden. Two are the
authors' ORCID links in man/Require.Rd, and one is a Stack Overflow answer in
man/setLibPaths.Rd. Both sites refuse non-browser clients; the links are
valid. No other platform reported them, and the Stack Overflow one was also
reported, and explained, for 2.2.0.

## Downstream dependencies

One reverse dependency on CRAN: SpaDES.core 3.3.0.

revdepcheck: 0 new problems, 0 packages failed to check. SpaDES.core 3.3.0
checks with status OK against both Require 2.2.0 and this version.
