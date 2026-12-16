test_that("writing updates reject CRAN namesakes of Bioconductor repository records", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  lock <- fx$cases$consistent
  lock$R$Repositories$BioCsoft <- .empty_repo()
  lock$Packages$dcDep$Repository <- "BioCsoft"
  old <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo,
                 renv.bioconductor.repos = c(BioCsoft = .empty_repo()))
  on.exit(options(old), add = TRUE)
  args <- list(project = sb$project, library = sb$library, lockfile = lock, repos = c(CRAN = fx$repo))
  result <- renv3_update(backend = "native", details = TRUE, prefer_binaries = FALSE,
                         args_update = args, skip = "dcABefore")
  outcomes <- stats::setNames(vapply(result$packages, `[[`, "", "outcome"),
                              vapply(result$packages, `[[`, "", "package"))
  expect_identical(result$status, "partial")
  expect_identical(outcomes[["dcABefore"]], "skipped")
  expect_identical(outcomes[["dcDep"]], "held_back")
  expect_identical(outcomes[["dcRight"]], "held_back")
  expect_false(any(dir.exists(file.path(sb$library, c("dcDep", "dcRight", "dcABefore")))))
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")

  # A conflicting release must also be held when filtering binary candidates.
  filter <- options(renv.settings.update.filter = "win.binary")
  on.exit(options(filter), add = TRUE)
  args$lockfile$Bioconductor <- list(Version = "3.21")
  args$lockfile$Packages <- lock$Packages["dcDep"]
  args$lockfile$Packages$dcDep$Repository <- "Bioconductor 3.20"
  result <- renv3_update(backend = "native", details = TRUE, prefer_binaries = FALSE,
                         args_update = args)
  expect_identical(result$packages[[1L]]$outcome, "held_back")
  expect_match(result$packages[[1L]]$reason, "Bioconductor")
  expect_false(dir.exists(file.path(sb$library, "dcDep")))
})

test_that("an implicit project lock protects Bioconductor records in legacy updates", {
  sb <- .recovery_sandbox()
  wd <- setwd(sb$project)
  on.exit(setwd(wd), add = TRUE, after = FALSE)
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = .empty_repo())),
               Packages = list(dcDep = list(Package = "dcDep", Version = "1.0.0",
                                            Source = "Repository", Repository = "BioCsoft")))
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  testthat::local_mocked_bindings(.check_renv_activation = function() NULL,
    .renv_restore_or_update_impl = function(package_list, ...) {
      expect_length(unlist(package_list), 0L)
    })
  renv3_update(backend = NULL, args_update = list(library = sb$library), prefer_binaries = FALSE)
})
