## Submission

This is an update of FRApp from version 1.0.0 to version 1.1.0.

This release introduces support for hierarchical grouping levels without random effects, structured model results, estimated recovery curves, redesigned PDF reports, and extended RData exports.

Data validation, model initialization, diagnostic plots, and package documentation have also been improved.

## Test environments

* Local macOS 27.2.1, R 4.6.2
* Windows, R-release (4.6.2, 2026-10-29 ucrt), win-builder
* Windows, R-devel (2026-12-09 r91045 ucrt), win-builder

## R CMD check results

* Local macOS: 0 errors, 0 warnings, 1 note.
* Windows R-release: Status OK.
* Windows R-devel: Status OK.

The local NOTE concerns HTML validation, which was skipped because the system-provided HTML Tidy version on macOS is outdated.

## Reverse dependencies

There are no reverse dependencies on CRAN.