## Resubmission

The first submission of 3.3.0 gave "Overall checktime 12 min > 10 min" on
Windows R-devel. The slowest test files now skip on CRAN; they still run on
GitHub Actions. On win-builder R-devel (2026-12-12 r91071) the check time is
now 477s, with tests 60s (was 292s).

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
| win-builder    | Windows      | devel (2026-12-10 r91053), 4.5.3   |
| R-hub          | Windows      | devel (2026-12-11 r91059)          |
|                | macOS arm64  | devel (2026-12-11 r91059)          |

## R CMD check results

0 errors | 0 warnings | 1 note

Ubuntu 24.04 with R 4.6.1 (`R CMD check --as-cran`), win-builder R-devel
(2026-12-10 r91053) and R-hub gave no notes. The note came from win-builder
R-oldrelease (R 4.5.3), under "checking CRAN incoming feasibility":

    Found the following (possibly) invalid URLs:
      URL: https://stackoverflow.com/a/24569739/3890027
        From: man/tryCatch.Rd
        Status: 403
        Message: Forbidden

and the same for five more stackoverflow.com links. The links work in a
browser; Stack Overflow refuses automated requests.

## Reverse dependencies

The only CRAN reverse dependency is NetLogoR (Suggests). Its check against this
version gave no new problems.
