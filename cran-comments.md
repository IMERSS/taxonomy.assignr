## Test environments

* local: Ubuntu 26.04 (WSL2), R 4.5.2
* win-builder: R-devel
* R-hub (GitHub Actions), all R-devel (4.7.0):
  * Ubuntu 26.04
  * Windows Server 2022
  * macOS 26 (arm64)
  * macOS 27 (arm64) with sanitizers (m1-san)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Internet resources

* **Where:** the package downloads iNaturalist's open data taxa table and a Catalogue of Life release, and calls the
  IMERSS taxon service at https://api.imerss.org.
* **Examples:** those that need these are in `\dontrun{}`, as they download about 220 MB or submit work to a shared
  service. `latest_dump_releases()` makes two small requests and is in `\donttest{}`. All other examples, the
  tests and the vignette use a small example taxonomy shipped in `inst/extdata`, and make no requests.
* **Failures:** network functions stop with an informative error. None of them is called on load.

## Files written

* **Where:** the downloaded dumps and the database built from them go in `tools::R_user_dir("taxonomy.assignr",
  "cache")`, or a directory the user names. Nothing is written there unless the user calls `open_dumps()`,
  `update_dumps()` or `assign_taxa()` without supplying dumps.
* **Examples, tests and vignette:** these write only to `tempdir()`.
