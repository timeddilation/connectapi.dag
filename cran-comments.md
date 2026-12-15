## Submission

This is the first submission of connectapi.dag to CRAN.

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Test environments

All runs used `R CMD check --as-cran` on the same tarball, built with
`R CMD build` on R 4.6.2. Each gave 0 errors, 0 warnings and 1 note
(new submission):

* Ubuntu 26.04.1 LTS, R 4.6.2 (2026-10-29), Docker image
  `rocker/r-ver:4.6.2`, with pdflatex, tidy and qpdf.
* Debian forky/sid, R-devel (2026-12-07 r91037), Docker image
  `rocker/r-devel`, with pdflatex, tidy and qpdf.
* Ubuntu 26.04.1 LTS, R 4.6.2 (2026-10-29), local machine, with
  `--no-manual` because LaTeX is not installed there.

win-builder also gave 0 errors, 0 warnings and 1 note (new submission), on a
tarball built from the same sources with `devtools::check_win_devel()`:

* Windows Server 2022 x64, R-devel (2026-12-14 r91093 ucrt).

`urlchecker::url_check()` and `spelling::spell_check_package()` report no
problems.

## Examples in \dontrun{}

Two examples wrap a single call in `\dontrun{}`:

* `dag_write_connect_pin()` writes a DAG as a pin to a 'Posit Connect'
  server.
* `dag_write_rmd()` first checks that the pin exists on a 'Posit Connect'
  server, then writes a file (to `tempdir()` in the example).

Both need a 'Posit Connect' server and an API key, which are not available on
CRAN machines. The code before `\dontrun{}` in each example, which builds the
DAG, runs normally.

## Tests and vignettes

No test, example or vignette contacts a server. They use simulated tasks
(`sim_task()`, or `connect_task(simulated = TRUE)`), which never make network
calls. The vignette code that needs a server is shown with `eval = FALSE`.
Tests that write files write only under `tempdir()`.
