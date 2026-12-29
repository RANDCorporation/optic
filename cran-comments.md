## Submission summary

This release fixes the ERRORs on the CRAN check page (examples, tests and
vignette re-building), which come from `purrr::cross()` being defunct in
purrr 1.3.0. optic no longer uses `cross()`.

It also fixes the URL NOTE raised on our previous submission (1.1.3): the
CDC WONDER link in `man/overdoses.Rd` now uses https. All URLs pass
`urlchecker::url_check()`.

## Test environments

* local: macOS 15 (aarch64), R 4.6.1
* GitHub Actions: ubuntu-latest (R release, oldrel-1), windows-latest
  (R release), macos-latest (R release)
* win-builder: R-devel

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

There are no reverse dependencies on CRAN.
