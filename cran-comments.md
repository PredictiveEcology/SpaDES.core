## Why this update

This is a feature release. SpaDES.core no longer depends on quickPlot, and it
needs reproducible 3.3.0, which is now on CRAN. It adds tools for describing
modules (`DESCRIPTIONfromModule()`), for finding where module objects are
defined (`objectsDefined()`), and for working with replicate outputs
(`repFiles()`, `tagReplicate()`). Event caching can now key only on what an
event's code reads. `downloadData()` is deprecated. It also fixes many bugs,
listed in `NEWS.md`.

## Where it was tested

|                | Platform     | R                                  |
|----------------|--------------|------------------------------------|
| Our machines   | Ubuntu 24.04 | 4.6.1                              |
| GitHub Actions | Ubuntu       | devel, release, oldrel-1, 4.3      |
|                | Windows      | devel, release, oldrel-1, oldrel-2 |
|                | macOS        | release                            |
| win-builder    | Windows      | devel, oldrelease                  |

## R CMD check results

0 errors | 0 warnings | 0 notes locally and on win-builder R-devel.

win-builder R-oldrelease gave one NOTE: six Stack Overflow links in the help
pages returned "Status: 403 Forbidden". The links work in a browser; Stack
Overflow refuses automated requests.

## Reverse dependencies

The only CRAN reverse dependency is NetLogoR (Suggests). Its check against this
version gave no new problems.
