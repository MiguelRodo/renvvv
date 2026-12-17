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
  pinned <- renv3_update(check = TRUE, backend = "native", args_update = args,
                         packages = "dcStay", pins = list(dcStay = list(exact = TRUE)))
  expect_identical(pinned$attempts, 0L)
  expect_identical(pinned$packages[[1L]]$outcome, "held_back")
  expect_match(pinned$packages[[1L]]$reason, "pinned identity")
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
  # Binary indexes simulate the release policy on both platforms. Only
  # the source repository contains actual packages for the installer.
  old <- options(repos = c(CRAN = url), renv.config.repos.override = url, pkgType = "source")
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

  # A newly introduced compiled dependency can be missing from the preview.
  # Neither phase may publish lock records before the binary checks finish.
  git$Packages <- git$Packages["dcSkipped"]
  filtered <- c(args, list(lockfile = git))
  started <- FALSE
  testthat::local_mocked_bindings(
    renvvv_restore = function(...) {
      started <<- TRUE
      stop("unexpected restore")
    },
    .backend_pak_problem = function(...) "no cache integration"
  )
  for (operation in list(renv3_update, renv3_restore_and_update)) {
    expect_error(operation(args_update = c(filtered, list(lock = TRUE))), "lock = TRUE")
    expect_error(operation(args_update = filtered, args_install = list(lock = TRUE)), "lock = TRUE")
    expect_error(operation(args_update = filtered, backend = "pak"), "no cache integration")
  }
  expect_false(started)
  expect_identical(tools::md5sum(path), before)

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

  # The session only has version 1. The reviewed repository supplies version 2.
  options(repos = c(CRAN = fx$old), renv.config.repos.override = fx$old)
  result <- renv3_update(args_update = list(lockfile = path), backend = "native",
                         args_install = list(repos = c(CRAN = fx$new)),
                         details = TRUE, prefer_binaries = FALSE)
  expect_identical(result$packages[[1L]]$outcome, "updated")
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")
  expect_identical(getOption("repos"), c(CRAN = fx$old))
  expect_identical(getOption("renv.config.repos.override"), fx$old)

  mismatch <- renv3_update(args_update = args, backend = "native", details = TRUE,
                           prefer_binaries = FALSE, pins = list(dcUp = list(version = "locked")))
  expect_identical(mismatch$policy_compliance, "violated")
  expect_identical(mismatch$packages[[1L]]$outcome, "failed_retained")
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
  expect_null(attr(index, "incomplete"))
})

test_that("a local lock previews the current library and a missing lock requires a target", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(repos = c(CRAN = fx$old), renv.config.repos.override = fx$old)
  wd <- setwd(sb$project)
  libs <- .libPaths()
  on.exit({
    .libPaths(libs)
    options(old)
    setwd(wd)
  }, add = TRUE, after = FALSE)
  .libPaths(c(sb$library, libs))
  testthat::local_mocked_bindings(project = function(default = NULL) default, .package = "renv")
  for (check in c(TRUE, FALSE)) {
    expect_error(renv3_update(check = check, backend = "native"), "No lockfile or active project")
  }
  utils::install.packages("dcUp", lib = sb$library, repos = c(CRAN = fx$old),
                          type = "source", quiet = TRUE)
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(list(Packages = list(dcUp = list(
    Package = "dcUp", Version = "1.0.0", Source = "Repository", Repository = "CRAN"
  ))), path)
  activated <- FALSE
  testthat::local_mocked_bindings(.check_renv_activation = function() activated <<- TRUE)
  expect_error(renv3_update(limit = "invalid", backend = "native"), "Invalid movement limit")
  expect_false(activated)
  preview <- renv3_update(check = TRUE, backend = "native")
  expect_false(activated)
  update <- renv3_update(backend = "native", details = TRUE, prefer_binaries = FALSE)
  expect_true(activated)
  expect_identical(preview$library, sb$library)
  expect_identical(update$packages[[1L]]$library, preview$library)
  expect_identical(preview$packages[[1L]]$outcome, "already_current")
  expect_identical(update$packages[[1L]]$outcome, "already_current")
})

test_that("automatic previews leave conflicting worker candidates unverified", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(repos = c(CRAN = fx$old), renv.config.repos.override = NULL,
                 renvvv.provision_renv = TRUE, renv.config.pak.enabled = TRUE,
                 pkgType = "both", renv.ppm.ignoredUrls = NULL)
  on.exit(options(old), add = TRUE)
  args <- list(project = sb$project, library = sb$library)
  utils::install.packages(c("dcUp", "dcStay"), lib = sb$library,
                          repos = c(CRAN = fx$old), type = "source", quiet = TRUE)
  pkgs <- c("dcUp", "dcStay")
  records <- lapply(pkgs, function(pkg) {
    list(Package = pkg, Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  })
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(list(
    R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$new)),
    Packages = stats::setNames(records, pkgs)
  ), path)
  queried <- character()
  index <- .update_index
  testthat::local_mocked_bindings(
    .backend_delegate = function(...) stop("unexpected worker"),
    .update_index = function(repos, type) {
      queried <<- c(queried, unname(repos))
      index(repos, type)
    }
  )
  native <- renv3_update(check = TRUE, args_update = args, backend = "native")
  expect_identical(native$status, "complete")
  expect_true(all(vapply(native$packages, function(row) row$outcome == "already_current", FALSE)))
  queried <- character()
  plan <- renv3_update(check = TRUE, args_update = args)
  expect_identical(queried, c(fx$old, fx$new))
  rows <- stats::setNames(plan$packages, vapply(plan$packages, `[[`, "", "package"))
  expect_identical(plan$status, "partial")
  expect_identical(rows$dcUp$outcome, "unverified")
  expect_match(rows$dcUp$reason, "worker")
  expect_null(rows$dcUp$candidate)
  expect_identical(rows$dcStay$outcome, "already_current")

  libs <- .libPaths()
  on.exit(.libPaths(libs), add = TRUE, after = FALSE)
  .libPaths(c(sb$library, libs))
  testthat::local_mocked_bindings(project = function(...) sb$project, .package = "renv")
  for (backend in c("auto", "pak")) {
    expect_error(renv3_update(check = TRUE, backend = backend), "different libraries")
    explicit <- renv3_update(check = TRUE, backend = backend, args_update = list(library = sb$library))
    expect_identical(explicit$library, sb$library)
  }

  # A configured mirror prevents delegation even when a worker is enabled.
  options(renv.config.repos.override = c(CRAN = fx$old))
  expect_identical(.backend_select("auto")$selected, "native")
  for (backend in c("auto", "pak")) {
    queried <- character()
    preview <- renv3_update(check = TRUE, backend = backend, args_update = args)
    expect_identical(queried, fx$old)
    expect_identical(preview$packages, native$packages)
    expect_identical(renv3_update(check = TRUE, backend = backend)$library, sb$library)
  }

  options(renv.config.repos.override = NULL, renv.ppm.ignoredUrls = fx$new)
  queried <- character()
  excluded <- renv3_update(check = TRUE, args_update = args)
  expect_identical(queried, fx$old)
  expect_identical(excluded$packages, native$packages)
})

test_that("partial indexes cannot establish that a filtered update is unavailable", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(renv.settings.update.filter = "win.binary", warn = -1L)
  on.exit(options(old), add = TRUE)
  utils::install.packages("dcUp", lib = sb$library, repos = c(CRAN = fx$old),
                          type = "source", quiet = TRUE)
  working <- file.path(sb$root, "working")
  contrib <- file.path(working, "src", "contrib")
  dir.create(contrib, recursive = TRUE)
  writeLines(c("Package: dcStay", "Version: 1.0.0", "NeedsCompilation: no"),
             file.path(contrib, "PACKAGES"))
  repos <- c(working = .recovery_file_url(working), missing = "https://fixture.invalid/down")
  testthat::local_mocked_bindings(download.file = function(...) stop("unavailable"), .package = "utils")
  lock <- list(Packages = list(dcUp = list(
    Package = "dcUp", Version = "1.0.0", Source = "Repository", Repository = "missing"
  )))
  args <- list(project = sb$project, library = sb$library, lockfile = lock, repos = repos)
  index <- .update_index(repos, "source")
  expect_identical(rownames(index), "dcStay")
  expect_true(attr(index, "incomplete"))
  for (check in c(TRUE, FALSE)) {
    messages <- testthat::capture_messages(
      plan <- renv3_update(args_update = args, check = check, details = TRUE,
                           backend = "native", prefer_binaries = FALSE)
    )
    if (!check) expect_true(any(grepl("Could not verify repository candidates", messages)))
    expect_identical(plan$packages[[1L]]$outcome, "unverified")
    expect_false(identical(plan$status, "complete"))
    expect_identical(plan$attempts, 0L)
    expect_identical(getOption("warn"), -1L)
  }
})

test_that("a stale active project cannot override an explicit update library", {
  sb <- .recovery_sandbox()
  wd <- setwd(sb$project)
  on.exit(setwd(wd), add = TRUE, after = FALSE)
  testthat::local_mocked_bindings(project = function(...) file.path(sb$root, "removed"),
                                  .package = "renv")
  for (check in c(TRUE, FALSE)) {
    result <- renv3_update(args_update = list(library = sb$library), backend = "native",
                           check = check, details = TRUE, prefer_binaries = FALSE)
    expect_identical(result$status, "complete")
    expect_length(result$packages, 0L)
    expect_error(renv3_update(backend = "native", check = check), "No lockfile or active project")
  }
})

test_that("preview cannot verify a locked Bioconductor package by name on CRAN", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  mirror <- "https://mirror.invalid/packages/3.20/data/annotation"
  repos <- list(CRAN = fx$new, BioCsoft = "file:///packages/3.20/bioc", BioCann = mirror)
  origins <- c("BioCsoft", "BioCann", mirror, "Bioconductor 3.20",
               .policy_bioc_repos("3.20")[["BioCexp"]])
  for (release in list("3.20", NULL, "3.21")) {
    lock <- list(R = list(Repositories = repos), Bioconductor = list(Version = release))
    for (origin in origins) {
      lock$Packages <- list(dcUp = list(Package = "dcUp", Version = "1.0.0",
                                        Source = "Repository", Repository = origin))
      args <- list(project = sb$project, library = sb$library, lockfile = lock,
                   repos = c(CRAN = fx$new))
      result <- renv3_update(check = TRUE, args_update = args)
      expect_identical(result$status, "partial")
      expect_identical(result$packages[[1L]]$outcome, "unverified")
      expect_null(result$packages[[1L]]$candidate)
    }
  }
})
