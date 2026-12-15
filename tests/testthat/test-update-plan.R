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
    ok <- db[, "Package"] != "dcSkipped" | type == "win.binary"
    write.dcf(db[ok, ], file.path(dir, "PACKAGES"))
  }
  settings <- renv::paths$settings(project = sb$project)
  dir.create(dirname(settings), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(list(update.filter = types), settings)
  old <- options(repos = c(CRAN = url), renv.config.repos.override = url)
  on.exit(options(old), add = TRUE)
  args <- list(project = sb$project, library = sb$library)
  expect_error(renv3_restore_and_update(args_update = args, prefer_cache = TRUE), "update.filter")
  transitive <- lock
  transitive$Packages <- transitive$Packages["dcWant"]
  for (check in c(TRUE, FALSE)) {
    client <- renv3_update(args_update = c(args, list(lockfile = transitive)),
                           check = check, details = TRUE, backend = "native")
    expect_identical(client$packages[[1L]]$outcome, "held_back")
    expect_identical(client$attempts, 0L)
    if (!check) expect_identical(client$status, "partial")
    result <- renv3_update(args_update = args, check = check, prefer_binaries = FALSE, details = TRUE)
    rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
    expect_identical(rows$dcSkipped$outcome, "held_back")
    expect_match(rows$dcSkipped$reason, "mac.binary.big-sur-arm64", fixed = TRUE)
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
