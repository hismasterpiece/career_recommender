# helper-paths.R
# testthat loads files named helper-*.R before the tests. These helpers keep file reading in one place.

library(tidyverse)
library(here)

# Read a tidy table built by R/02_tidy_onet.R
read_tidy <- function(file) read_csv(here("data", "tidy", file), show_col_types = FALSE)

# Read a result file written by R/03-R/07 into output/
read_output <- function(file) read_csv(here("output", file), show_col_types = FALSE)

# Skip a test with a clear message when the pipeline has not produced its input yet
need_file <- function(...) {
  path <- here(...)
  if (!file.exists(path)) skip(paste("Missing", path, "- run the R/ scripts first"))
  path
}
