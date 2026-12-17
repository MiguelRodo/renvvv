test_that("standard restore cannot query a project renv origin excluded by an override", {
  sb <- .recovery_sandbox()
  private <- "https://private.invalid/forbidden"
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(Lab = private)),
    Packages = list(renv = list(Package = "renv", Version = "9.8.7",
                                Source = "Repository", Repository = private)))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  repo <- c(CRAN = .recovery_file_url(sb$root))
  old <- options(renv.config.repos.override = repo,
                 renv.download.override = function(...) stop("unexpected download"))
  on.exit(options(old))
  testthat::local_mocked_bindings(
    .renv_restore_or_update_impl = function(...) stop("unexpected native restore")
  )
  args <- list(project = sb$project, library = sb$library, clean = FALSE)
  expect_error(renv3_restore(args_restore = args), "project renv pin with the selected repositories")
  expect_error(.prewarm_standard(.restore_repositories(lock), character(), sb$project, NULL),
               "project renv pin with the selected repositories")
  expect_identical(tools::md5sum(path), before)
  expect_false(dir.exists(file.path(sb$library, "renv")))
})
