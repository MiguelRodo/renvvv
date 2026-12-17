test_that("update previews are refused before activation, delegation or restore", {
  started <- FALSE
  unexpected <- function(...) {
    started <<- TRUE
    stop("Unexpected project work")
  }
  testthat::local_mocked_bindings(
    .check_renv_activation = unexpected,
    .backend_delegate = unexpected,
    renvvv_restore = unexpected
  )
  for (update in list(renv3_update, renvvv_update, renv3_restore_and_update,
                      renvvv_restore_and_update)) {
    expect_error(update(args_update = list(check = TRUE)),
                 "renv::update.*pak.*BiocManager even with pak disabled.*disposable.*separate library")
    expect_error(update(args_install = list(check = TRUE)), "renv::update")
    expect_error(update(args_update = list(che = TRUE)), "renv::update")
    expect_error(update(args_update = list(check = FALSE, check = TRUE)), "renv::update")
    expect_error(update(args_update = list(check = NA)), "renv::update")
    expect_error(update(args_update = list(exclude = "one", exclude = "two")), "exclude")
  }
  expect_false(started)

  for (operation in c("update", "restore_and_update")) {
    expect_error(.provision_check_args(operation, list(args_update = list(check = TRUE))),
                 "renv::update")
  }
})

test_that("update combines exclude with skip and updates independent packages", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  packages <- c("dcUp", "dcSkipped", "dcStay", "dcAbsent", "dcWant")
  utils::install.packages(c("dcUp", "dcSkipped", "dcWant"), lib = sb$library,
                          repos = c(CRAN = fx$old), type = "source", quiet = TRUE)
  expect_identical(.recovery_run_fixture(sb$library, "dcSkipped"), "1.0.0")
  records <- lapply(packages, function(pkg) {
    list(Package = pkg, Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  })
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$new)),
               Packages = stats::setNames(records, packages))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  old <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  on.exit(options(old), add = TRUE)

  args <- list(project = sb$project, library = sb$library)
  held <- list(exclude = "dcSkipped")
  plan <- renv3_update(args_update = args, args_install = held, check = TRUE, backend = "native")
  preview <- stats::setNames(plan$packages, vapply(plan$packages, `[[`, "", "package"))
  expect_identical(preview$dcSkipped$outcome, "skipped")
  expect_identical(preview$dcWant$outcome, "held_back")
  for (operation in list(renv3_update, renv3_restore_and_update)) {
    expect_error(operation(args_update = c(args, list(lock = TRUE)),
                           args_install = held, backend = "native"), "lock = TRUE")
    expect_error(operation(args_update = c(args, held), args_install = list(lock = TRUE)),
                 "lock = TRUE")
  }
  expect_identical(tools::md5sum(path), before)
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "1.0.0")

  result <- renv3_update(
    args_update = list(project = sb$project, library = sb$library, lockfile = path,
                       check = FALSE, exclude = c("dcSkipped", "dcAbsent")),
    skip = "dcStay", backend = "native", prefer_binaries = FALSE, details = TRUE
  )
  rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
  expect_identical(rows$dcUp$outcome, "updated")
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcSkipped"), "1.0.0")
  # dcWant 2.0.0 needs dcSkipped >= 2.0.0, which the update must leave alone.
  expect_identical(.recovery_run_fixture(sb$library, "dcWant"), "1.0.0")
  expect_false(rows$dcWant$outcome %in% c("updated", "already_current"))
  for (pkg in c("dcSkipped", "dcAbsent", "dcStay")) {
    expect_identical(rows[[pkg]]$outcome, "skipped")
    expect_identical(rows[[pkg]]$usability$loadability, "unverified")
  }
  expect_false(any(dir.exists(file.path(sb$library, c("dcAbsent", "dcStay")))))
  expect_identical(tools::md5sum(path), before)
})

test_that("unsafe lock requests fail before activation, delegation or restoration", {
  unexpected <- function(...) stop("unexpected project work")
  testthat::local_mocked_bindings(.check_renv_activation = unexpected,
                                  .backend_delegate = unexpected, renvvv_restore = unexpected)
  for (operation in list(renv3_update, renv3_restore_and_update)) {
    expect_error(operation(skip = "dcSkipped", args_update = list(lock = TRUE)), "lock = TRUE")
    expect_error(operation(args_install = list(lock = FALSE, lock = TRUE)), "lock = TRUE")
    expect_error(operation(args_update = list(loc = TRUE)), "Spell out lock")
    expect_error(operation(args_install = list(excl = "dcSkipped")), "Spell out lock")
    expect_error(operation(backend = "pak", args_install = list(lock = TRUE)), "lock = TRUE")
  }
  expect_error(renv3_update(check = TRUE, args_update = list(lock = TRUE)), "lock = TRUE")
  old <- options(renv.settings.ignored.packages = "dcSkipped")
  on.exit(options(old), add = TRUE)
  expect_error(renv3_update(backend = NULL, args_update = list(lock = TRUE)), "lock = TRUE")
})
