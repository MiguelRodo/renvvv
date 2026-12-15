test_that("metadata preview never activates a project, delegates or installs", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  path <- .recovery_update_project(sb, fx)
  args <- list(project = sb$project, library = sb$library, exclude = c("dcSkipped", "dcAbsent"))
  old <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new,
                 renv.config.pak.enabled = TRUE)
  on.exit(options(old), add = TRUE)
  unexpected <- function(...) stop("unexpected installer or activation")
  testthat::local_mocked_bindings(.check_renv_activation = unexpected, .ensure_cli = unexpected,
                                  .backend_delegate = unexpected,
                                  .recovery_update = unexpected, .backend_select = unexpected)
  inventory <- function() {
    files <- list.files(sb$root, recursive = TRUE, all.files = TRUE, full.names = TRUE)
    tools::md5sum(files)
  }
  before <- inventory()
  result <- renv3_update(check = TRUE, args_update = args, backend = "pak")
  expect_true(result$preview)
  expect_identical(result$attempts, 0L)
  expect_identical(result$status, "complete")
  rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
  expect_identical(rows$dcUp$outcome, "would_update")
  expect_identical(rows$dcUp$candidate, "2.0.0")
  expect_identical(rows$dcStay$outcome, "already_current")
  expect_identical(rows$dcSkipped$outcome, "skipped")
  expect_identical(rows$dcAbsent$outcome, "skipped")
  expect_identical(rows$dcWant$outcome, "held_back")
  expect_match(rows$dcWant$reason, "dcSkipped")
  extra <- renv3_update(check = TRUE, args_update = args, args_install = list(exclude = "dcUp"))
  omitted <- Filter(function(row) row$package %in% c("dcUp", "dcSkipped", "dcAbsent"), extra$packages)
  expect_length(omitted, 3L)
  expect_true(all(vapply(omitted, function(row) row$outcome == "skipped", FALSE)))
  args$lockfile <- renv::lockfile_read(path)
  args$lockfile$Packages$dcBio <- list(Source = "Bioconductor", Package = "dcBio", Version = "1.0")
  args$library <- file.path(sb$root, "untouched")
  second <- renvvv_update(check = TRUE, args_update = args)
  expect_identical(second$status, "partial")
  last <- utils::tail(second$packages, 1L)[[1L]]
  expect_identical(last$outcome, "unverified")
  expect_false(file.exists(args$library))
  expect_identical(inventory(), before)
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "1.0.0")
  expect_error(renv3_update(check = NA, args_update = args), "check")
  expect_error(.provision_check_args("update", list(check = TRUE)), "read-only")
})

test_that("project update.filter holds an unavailable binary and its clients across retries", {
  skip_if_not_installed("jsonlite")
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  path <- .recovery_update_project(sb, fx)
  lock <- renv::lockfile_read(path)
  lock$Packages <- lock$Packages[c("dcUp", "dcWant", "dcSkipped", "dcFail")]
  # Give the same source archives separate metadata for this test only.
  repo <- file.path(sb$root, "repo")
  dir.create(repo)
  src <- file.path(dirname(fx$newer), "..", "..", "..", "new", "src")
  expect_true(file.copy(src, repo, recursive = TRUE))
  contrib <- file.path(repo, "src", "contrib")
  db <- read.dcf(file.path(contrib, "PACKAGES"))
  db[, "NeedsCompilation"] <- "yes"
  unlink(file.path(contrib, c("PACKAGES.gz", "PACKAGES.rds")))
  write.dcf(db, file.path(contrib, "PACKAGES"))
  url <- .recovery_file_url(repo)
  lock$R$Repositories$CRAN <- url
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  types <- c("win.binary", "mac.binary.big-sur-arm64")
  for (type in types) {
    dir <- sub("^file:/+", if (.Platform$OS.type == "windows") "" else "/",
               utils::contrib.url(url, type))
    dir.create(dir, recursive = TRUE)
    ok <- db[, "Package"] != "dcSkipped"
    write.dcf(db[ok, ], file.path(dir, "PACKAGES"))
  }
  settings <- renv::paths$settings(project = sb$project)
  dir.create(dirname(settings), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(list(update.filter = types), settings)
  old <- options(repos = c(CRAN = url), renv.config.repos.override = url)
  on.exit(options(old), add = TRUE)
  args <- list(project = sb$project, library = sb$library)
  expect_error(renv3_restore_and_update(args_update = args, prefer_cache = TRUE), "update.filter")
  git <- lock
  git$Packages$dcSkipped <- list(
    Package = "dcSkipped", Version = "1.0.0", Source = "GitHub",
    RemoteUsername = "example", RemoteRepo = "dcSkipped", RemoteRef = "main"
  )
  preview <- renv3_update(check = TRUE, args_update = c(args, list(lockfile = git)))
  outcomes <- stats::setNames(vapply(preview$packages, `[[`, "", "outcome"),
                              vapply(preview$packages, `[[`, "", "package"))
  expect_identical(outcomes[["dcSkipped"]], "unverified")
  expect_identical(outcomes[["dcWant"]], "would_update")

  transitive <- lock
  transitive$Packages <- transitive$Packages["dcWant"]
  for (check in c(TRUE, FALSE)) {
    client <- renv3_update(args_update = c(args, list(lockfile = transitive)),
                           check = check, details = TRUE, backend = "native")
    expect_identical(client$packages[[1L]]$outcome, "held_back")
    expect_identical(client$attempts, 0L)
    if (!check) {
      expect_identical(client$status, "partial")
      scripts <- file.path(sb$project, "scripts")
      dir.create(scripts)
      wd <- setwd(scripts)
      on.exit(setwd(wd), add = TRUE, after = FALSE)
      testthat::local_mocked_bindings(project = function(...) sb$project, .package = "renv")
      args$project <- NULL
      args$lockfile <- path
    }
    result <- renv3_update(args_update = args, check = check, prefer_binaries = FALSE,
                           details = TRUE, backend = "native")
    rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
    expect_identical(rows$dcSkipped$outcome, "held_back")
    for (type in types) expect_match(rows$dcSkipped$reason, type, fixed = TRUE)
    expect_identical(rows$dcWant$outcome, "held_back")
    expect_match(rows$dcWant$reason, "dcSkipped")
    attempts <- unlist(lapply(result$attempt_log, `[[`, "packages"))
    expect_false(any(c("dcWant", "dcSkipped") %in% attempts))
    expect_identical(.recovery_run_fixture(sb$library, "dcWant"), "1.0.0")
    expect_identical(.recovery_run_fixture(sb$library, "dcSkipped"), "1.0.0")
    expect_identical(.recovery_run_fixture(sb$library, "dcUp"), if (check) "1.0.0" else "2.0.0")
    expect_identical(.recovery_run_fixture(sb$library, "dcFail"), "1.0.0")
    expect_identical(tools::md5sum(path), before)
  }
})

test_that("a lockfile-only preview uses the native library and merged repositories", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  libs <- .libPaths()
  wd <- setwd(sb$project)
  on.exit({
    options(old)
    .libPaths(libs)
    setwd(wd)
  }, add = TRUE, after = FALSE)
  .libPaths(c(sb$library, libs))
  utils::install.packages("dcUp", lib = sb$library, repos = c(CRAN = fx$old),
                          type = "source", quiet = TRUE)
  path <- file.path(sb$root, "external.lock")
  renv::lockfile_write(list(Packages = list(dcUp = list(
    Package = "dcUp", Version = "1.0.0", Source = "Repository", Repository = "CRAN"
  ))), path)
  args <- list(lockfile = path)
  install <- list(repos = c(CRAN = fx$old))
  testthat::local_mocked_bindings(.check_renv_activation = function() stop("unexpected activation"))
  for (check in c(TRUE, FALSE)) {
    plan <- renv3_update(check = check, backend = "native", details = TRUE,
                         args_update = args, args_install = install, prefer_binaries = FALSE)
    expect_identical(if (check) plan$library else plan$packages[[1L]]$library, sb$library)
    expect_identical(plan$packages[[1L]]$outcome, "already_current")
    expect_identical(plan$attempts, 0L)
  }
  args$repos <- c(CRAN = fx$new)
  plan <- renv3_update(check = TRUE, args_update = args, args_install = install)
  expect_identical(plan$packages[[1L]]$candidate, "2.0.0")
  expect_identical(plan$packages[[1L]]$actual_version, "1.0.0")
})

test_that("session holds reach delegated updates without skipping restoration", {
  sb <- .recovery_sandbox()
  old <- options(renv.settings.ignored.packages = "dcSkipped")
  on.exit(options(old), add = TRUE)
  renv::lockfile_write(list(Packages = list()), file.path(sb$project, "renv.lock"))
  args <- list(project = sb$project, library = sb$library)
  calls <- list()
  testthat::local_mocked_bindings(
    .backend_delegate = function(operation, backend, env) {
      calls[[operation]] <<- env$skip
      TRUE
    },
    renvvv_restore = function(skip, ...) {
      calls$restore <<- skip
      TRUE
    }
  )
  renv3_update(skip = "dcOther", args_update = args)
  expect_setequal(calls$update, c("dcOther", "dcSkipped"))
  calls <- list()
  renv3_restore_and_update(skip = "dcOther", args_restore = args, args_update = args)
  expect_named(calls, c("restore", "update"))
  expect_identical(calls$restore, "dcOther")
  expect_setequal(calls$update, c("dcOther", "dcSkipped"))
})

test_that("an unavailable RDS index still allows gzip fallback and restores warn", {
  old <- options(warn = 1L)
  on.exit(options(old), add = TRUE)
  requested <- character()
  download <- function(url, destfile, ...) {
    requested <<- c(requested, basename(url))
    if (endsWith(url, "PACKAGES.rds")) {
      warning("HTTP 404 for PACKAGES.rds")
      stop("download failed")
    }
    if (!endsWith(url, "PACKAGES.gz")) stop("unexpected download")
    gz <- gzfile(destfile, "wt")
    on.exit(close(gz))
    writeLines(c("Package: dcUp", "Version: 2.0.0"), gz)
    0L
  }
  testthat::local_mocked_bindings(download.file = download, .package = "utils")
  repo <- paste0("https://fixture.invalid/", basename(tempfile()))
  index <- .update_index(repo, "source")
  expect_identical(getOption("warn"), 1L)
  expect_identical(requested, c("PACKAGES.rds", "PACKAGES.gz"))
  expect_identical(index["dcUp", "Version"], "2.0.0")
})
