test_that("isolated workers retain caller Ncpus and apply the CRAN cap", {
  skip_if_not_installed("callr")
  installed <- find.package("renvvv", lib.loc = .libPaths(), quiet = TRUE)
  if (!length(installed) || !file.exists(file.path(installed[1L], "Meta", "package.rds"))) {
    skip("The worker requires an installed copy of renvvv")
  }
  old <- Sys.getenv("_R_CHECK_LIMIT_CORES_", unset = NA_character_)
  on.exit({
    if (is.na(old)) Sys.unsetenv("_R_CHECK_LIMIT_CORES_")
    else Sys.setenv("_R_CHECK_LIMIT_CORES_" = old)
  }, add = TRUE)
  previous <- options(Ncpus = 6L)
  on.exit(options(previous), add = TRUE)

  worker <- function() .provision_r(function(library) {
    ns <- loadNamespace("renvvv", lib.loc = library)
    with_fast_options <- get(".with_fast_options", ns, inherits = FALSE)
    c(inherited = getOption("Ncpus"),
      default = with_fast_options(prefer_binaries = FALSE, code = getOption("Ncpus")),
      explicit = with_fast_options(prefer_binaries = FALSE, ncpus = 3L,
                                   code = getOption("Ncpus")))
  }, list(dirname(installed[1L])), isolate_site = TRUE)

  Sys.setenv("_R_CHECK_LIMIT_CORES_" = "true")
  expect_identical(worker(), c(inherited = 6L, default = 2L, explicit = 2L))
  Sys.setenv("_R_CHECK_LIMIT_CORES_" = "false")
  expect_identical(worker(), c(inherited = 6L, default = 6L, explicit = 3L))
})
