# WebTrials

[![R tests](https://github.com/tanaphum/WebTrials/actions/workflows/tests.yaml/badge.svg)](https://github.com/tanaphum/WebTrials/actions/workflows/tests.yaml)

Shiny application for clinical-trial randomization: server-side randomization
list generation, patient enrolment, an admin dashboard, and encrypted user
management with a tamper-evident audit trail.

## Testing

Pure, side-effect-free functions live under [`R/`](R/) and are covered by a
`testthat` suite in [`tests/testthat/`](tests/testthat/).

Run the full suite locally:

```r
setwd("D:/project/app_main")
testthat::test_dir("tests/testthat")
```

Or use the standalone runner (auto-sets its working directory, installs
`testthat` if needed, returns a CI-friendly exit code):

```r
source("run_tests.R")
```

```bash
Rscript run_tests.R
```

## Continuous integration

Every push and pull request runs the suite via
[GitHub Actions](.github/workflows/tests.yaml) across a matrix of R versions
(`release`, `oldrel-1`, `oldrel-2`, and `4.3.2`).
