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

TODO

## R CMD check results

TODO

## Downstream dependencies

TODO (SpaDES.core 3.3.0)
