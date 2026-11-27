# run_tests.R
# Runs every test file in tests/testthat/ and stops with an error if any test fails,
# so CI (and you, locally) get a clear pass or fail.
#
# Run after the pipeline (R/00_setup.R to R/07_pay_and_satisfaction.R) has produced data/tidy/ and output/:
#   Rscript tests/run_tests.R

library(testthat)
library(here)

results <- test_dir(
  here("tests", "testthat"),
  reporter = ProgressReporter$new(show_praise = FALSE),
  stop_on_failure = TRUE     # non-zero exit code on any failure, which marks the CI run as failed
)
