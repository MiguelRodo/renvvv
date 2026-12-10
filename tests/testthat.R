# This file is part of the standard {testthat} test machinery.
# For more information on this file and testthat see:
# https://testthat.r-lib.org

library(testthat)
library(renvvv)

options(Ncpus = 2L)
if (!identical(Sys.getenv("RENVVV_TEST_REMOTE"), "true")) {
  source("testthat/helper-renv-project.R", local = TRUE)
  options(repos = c(CRAN = .empty_repo()), renv.config.ppm.enabled = FALSE)
}

test_check("renvvv")
