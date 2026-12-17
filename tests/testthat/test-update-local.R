test_that("updates never replace unresolved lock sources with repository copies", {
  skip_on_cran()
  fx <- .recovery_update_fixture()
  old <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  on.exit(options(old), add = TRUE)
  records <- list(
    dcUp = list(Source = "Local", Path = "./vendor/dcUp"),
    dcSkipped = list(Source = "Cellar"),
    dcNew = list(Source = "URL", RemoteType = "url", RemoteUrl = paste0(fx$new, "/missing.tar.gz")),
    dcBase = list(Source = "Repository", Repository = "CRAN", Path = "./vendor/dcBase"),
    dcWant = list(Source = "Repository", Repository = "CRAN"),
    dcAbsent = list(Source = "Repository", Repository = "CRAN")
  )
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$new)),
               Packages = lapply(names(records), function(pkg) {
                 c(list(Package = pkg, Version = "1.0.0"), records[[pkg]])
               }))
  names(lock$Packages) <- names(records)
  for (backend in list(list(backend = "native"), list(backend = NULL), list())) {
    sb <- .recovery_sandbox()
    utils::install.packages("dcSkipped", lib = sb$library, repos = c(CRAN = fx$old),
                            type = "source", quiet = TRUE)
    args <- list(project = sb$project, library = sb$library, lockfile = lock)
    if (!length(backend)) {
      expect_error(renv3_update(args_update = args, backend = NULL, prompt = TRUE),
                   "requires staged updates")
      expect_error(renv3_update(args_update = args, backend = NULL, args_install = list(lock = TRUE)),
                   "lock = TRUE")
    }
    result <- do.call(renv3_update, c(list(args_update = args, details = TRUE,
                                           prefer_binaries = FALSE), backend))
    rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
    for (pkg in c("dcUp", "dcSkipped", "dcNew", "dcBase")) {
      expect_identical(rows[[pkg]]$outcome, "held_back", info = pkg)
    }
    expect_false(any(dir.exists(file.path(sb$library, c("dcUp", "dcNew", "dcBase", "dcWant")))))
    expect_identical(.recovery_run_fixture(sb$library, "dcSkipped"), "1.0.0")
    expect_identical(.recovery_run_fixture(sb$library, "dcAbsent"), "1.0.0")
  }
})

test_that("a filtered update with only unsupported sources needs no index", {
  sb <- .recovery_sandbox()
  old <- options(renv.settings.update.filter = "win.binary")
  on.exit(options(old), add = TRUE)
  testthat::local_mocked_bindings(.update_index = function(...) stop("Unexpected index request"))
  lock <- list(Packages = list(dcUp = list(Package = "dcUp", Version = "1.0.0", Source = "Cellar")))
  args <- list(project = sb$project, library = sb$library, lockfile = lock)
  result <- renv3_update(args_update = args, details = TRUE, backend = "native")
  expect_identical(result$packages[[1L]]$outcome, "held_back")
  expect_length(result$attempt_log, 0L)
})
