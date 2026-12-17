.result_fixture <- function(library, package, version, ...) {
  path <- file.path(library, package)
  dir.create(file.path(path, "Meta"), recursive = TRUE, showWarnings = FALSE)
  desc <- c(Package = package, Version = version, ...)
  write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
  file.create(file.path(path, "NAMESPACE"))
  saveRDS(
    list(DESCRIPTION = c(desc, Built = as.character(getRversion())),
         Built = list(R = getRversion())),
    file.path(path, "Meta", "package.rds")
  )
}

.result_rows <- function(result) {
  setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
}

.result_tempdir <- function() {
  path <- tempfile("renvvv-result-")
  dir.create(path)
  path
}

test_that("install results distinguish caller-local sources from GitHub references", {
  root <- .result_tempdir()
  old <- setwd(root)
  on.exit({
    setwd(old)
    unlink(root, recursive = TRUE)
  })
  dir.create("owner/demo", recursive = TRUE)
  dir.create("demo")
  writeLines(c("Package: demo", "Version: 1.2.3"), "demo/DESCRIPTION")
  archive <- "owner/demo_1.2.3.tar.gz"
  utils::tar(archive, "demo", compression = "gzip", tar = "internal")
  for (path in c("./demo", normalizePath("demo", winslash = "/"), archive)) {
    expect_identical(.extract_pkg_name(path), "demo")
    expect_identical(.provision_request(path)$source, paste("local", path))
    expect_identical(.provision_request(path)$version, "1.2.3")
  }
  expect_identical(.provision_request("local::owner/demo")$source, "local owner/demo")
  expect_identical(.provision_request("owner/demo")$source, "github owner/demo")
  sha <- strrep("a", 40L)
  github <- .provision_request(paste0("github::owner/demo@", sha))
  expect_identical(github$source, "github owner/demo")
  expect_identical(github$commit, sha)
})

test_that("install records each attempt but verifies only the target library", {
  skip_if_not_installed("testthat", "3.1.7")
  target <- .result_tempdir()
  ambient <- .result_tempdir()
  old_libpaths <- .libPaths()
  old_options <- options(renv.config.pak.enabled = FALSE)
  on.exit({
    options(old_options)
    .libPaths(old_libpaths)
    unlink(c(target, ambient), recursive = TRUE)
  }, add = TRUE)
  .libPaths(c(ambient, old_libpaths))
  .result_fixture(ambient, "resultbad", "1.0")
  testthat::local_mocked_bindings(
    install = function(packages, library, ...) {
      if ("resultbad" %in% packages) stop("fixture failed to build")
      .result_fixture(library, "resultgood", "1.0")
    },
    .package = "renv"
  )

  args <- list(library = target)
  result <- suppressMessages(renv3_install(
    c("resultbad", "resultgood@1.0"), args_install = args,
    details = TRUE, prefer_binaries = FALSE
  ))
  rows <- .result_rows(result)
  expect_identical(result$status, "partial")
  expect_identical(rows$resultbad$outcome, "missing")
  expect_null(rows$resultbad$after)
  expect_match(rows$resultbad$reason, "fixture failed")
  expect_identical(as.character(rows$resultbad$attempt_ids), c("install:1", "install:2"))
  expect_identical(rows$resultgood$after$version, "1.0")
  expect_identical(rows$resultgood$outcome, "installed")
  expect_identical(rows$resultgood$usability$dependencies, "compatible")
  expect_equal(rows$resultgood$library, normalizePath(target, winslash = "/"))
  expect_identical(result$attempts, 3L)
  expect_identical(as.character(result$effective_backends), "renv")
  expect_identical(result$attempt_log[[1]]$state, "error")
  expect_identical(result$attempt_log[[1]]$error$category, "unclassified")
  expect_identical(result$attempt_log[[3]]$state, "completed")
  expect_identical(
    suppressMessages(withVisible(renvvv_install(
      "resultbad", args_install = args, prefer_binaries = FALSE
    ))),
    list(value = TRUE, visible = FALSE)
  )
})

test_that("a matching version can still verify an ordinary installer error", {
  skip_if_not_installed("testthat", "3.1.7")
  sb <- .recovery_sandbox()
  .result_fixture(sb$library, "resultgood", "1.0")
  testthat::local_mocked_bindings(.install_request = function(...) stop("installer output error"))
  result <- suppressMessages(renv3_install("resultgood@1.0", backend = "native", details = TRUE,
    args_install = list(project = sb$project, library = sb$library)))
  expect_identical(result$attempts, 2L)
  expect_identical(result$attempt_log[[2L]]$error$category, "unclassified")
  expect_identical(result$packages[[1L]]$outcome, "already_satisfied")
  expect_identical(result$status, "complete")
})

test_that("only forced rebuilds fail when matching pins survive installer errors", {
  skip_if_not_installed("testthat", "3.1.7")
  sb <- .recovery_sandbox()
  .result_fixture(sb$library, "resultgood", "1.0")
  .result_fixture(sb$library, "resultbad", "1.0")
  testthat::local_mocked_bindings(.install_request = function(args, ...) {
    if (length(args$packages) > 1L) stop("batch failed")
    stop("individual error for ", args$packages)
  })
  run <- function(rebuild) suppressMessages(renv3_install(
    c("resultbad@1.0", "resultgood@1.0"), backend = "native", details = TRUE,
    args_install = list(project = sb$project, library = sb$library, rebuild = rebuild)
  ))
  result <- run(c("other", "resultbad"))
  rows <- .result_rows(result)
  expect_identical(result$status, "partial")
  expect_identical(rows$resultgood$outcome, "already_satisfied")
  expect_identical(rows$resultbad$outcome, "failed_retained")
  expect_identical(rows$resultbad$reason, "individual error for resultbad@1.0")
  for (rebuild in list(TRUE, "*", c("other", NA_character_))) {
    expect_identical(run(rebuild)$status, "failed")
  }
})

test_that("restore reports skips and blocked dependencies without changing the lockfile", {
  skip_if_not_installed("testthat", "3.1.7")
  project <- .result_tempdir()
  target <- .result_tempdir()
  fallback <- .result_tempdir()
  on.exit(unlink(c(project, target, fallback), recursive = TRUE), add = TRUE)
  lock <- file.path(project, "renv.lock")
  packages <- c("resultbad", "resultblocked", "resultgood", "resultskip")
  records <- lapply(setNames(packages, packages), function(pkg) list(
    Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN"
  ))
  records$resultblocked$Requirements <- "resultbad"
  renv::lockfile_write(list(Packages = records), file = lock)
  original <- tools::md5sum(lock)
  testthat::local_mocked_bindings(.check_renv_activation = function() NULL)
  testthat::local_mocked_bindings(
    restore = function(packages, library, ...) {
      if (!identical(unname(packages), "resultgood")) stop("unavailable archive")
      .result_fixture(library, "resultgood", "1.0", Repository = "CRAN")
    },
    install = function(packages, library, ...) {
      if ("resultbad" %in% packages) {
        .result_fixture(library, "resultbad", "1.0", Repository = "CRAN")
      }
      if ("resultblocked" %in% packages) stop("unavailable archive")
    },
    .package = "renv"
  )

  # Exercise legacy renv exclusion and its separate fallback library. A hard
  # skip instead requires staged installation to protect transitive requests.
  result <- suppressMessages(renvvv_restore(backend = NULL,
    args_restore = list(project = project, library = target, lockfile = lock,
                        exclude = "resultskip"),
    args_install = list(library = fallback), prefer_binaries = FALSE,
    details = TRUE
  ))
  rows <- .result_rows(result)
  expect_identical(result$status, "partial")
  expect_identical(rows$resultgood$lockfile_match, "match")
  expect_null(rows$resultbad$after)
  expect_identical(rows$resultbad$fallback$after$version, "1.0")
  expect_identical(rows$resultblocked$outcome, "dependency_blocked")
  expect_match(rows$resultblocked$reason, "resultbad")
  expect_identical(rows$resultskip$outcome, "skipped")
  expect_identical(rows$resultskip$attempts, 0L)
  expect_identical(tools::md5sum(lock), original)
  expect_error(renvvv_restore(backend = NULL,
    args_restore = list(project = project, library = target, lockfile = paste0(lock, ".missing")),
    details = TRUE
  ), "Cannot read the requested renv lockfile")
})

test_that("combined results retain both phases, git changes, and failed updates", {
  skip_if_not_installed("testthat", "3.1.7")
  project <- .result_tempdir()
  target <- .result_tempdir()
  lock <- file.path(project, "renv.lock")
  old_lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA_character_)
  on.exit({
    if (is.na(old_lockfile)) Sys.unsetenv("RENV_PATHS_LOCKFILE") else
      Sys.setenv(RENV_PATHS_LOCKFILE = old_lockfile)
    unlink(c(project, target), recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_LOCKFILE = lock)
  old <- paste(rep("a", 40), collapse = "")
  new <- paste(rep("b", 40), collapse = "")
  packages <- c("resultbroken", "resultcurrent", "resultgone", "resultgit")
  records <- lapply(setNames(packages, packages), function(pkg) list(
    Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN"
  ))
  records$resultgit <- list(Package = "resultgit", Version = "1.0",
                            Source = "GitHub", RemoteUsername = "example",
                            RemoteRepo = "resultgit", RemoteSha = old)
  renv::lockfile_write(list(Packages = records), file = lock)
  original <- tools::md5sum(lock)
  testthat::local_mocked_bindings(.check_renv_activation = function() NULL)
  testthat::local_mocked_bindings(
    available.packages = function(...) matrix(
      c("2.0", "1.0"), ncol = 1,
      dimnames = list(c("resultbroken", "resultcurrent"), "Version")
    ),
    .package = "utils"
  )
  testthat::local_mocked_bindings(
    restore = function(packages, library, ...) {
      for (package in packages) {
        if (package == "resultgit") {
          .result_fixture(library, package, "1.0", RemoteType = "github",
                          RemoteUsername = "example", RemoteRepo = package,
                          RemoteSha = old)
        } else {
          .result_fixture(library, package, "1.0", Repository = "CRAN")
        }
      }
    },
    install = function(packages, library, ...) {
      if (identical(unname(packages), "resultgone")) return(invisible(NULL))
      if (!identical(packages, "example/resultgit")) stop("update failed")
      .result_fixture(library, "resultgit", "1.0", RemoteType = "github",
                      RemoteUsername = "example", RemoteRepo = "resultgit",
                      RemoteSha = new)
    },
    .package = "renv"
  )
  result <- suppressMessages(renvvv_restore_and_update(backend = NULL,
    args_restore = list(library = target), args_update = list(library = target),
    prefer_binaries = FALSE, details = TRUE
  ))
  rows <- .result_rows(result)
  expect_identical(result$status, "partial")
  expect_identical(result$phases$restore$status, "complete")
  expect_identical(.result_rows(result$phases$restore)$resultgit$after$commit, old)
  expect_identical(rows$resultgit$outcome, "updated")
  expect_identical(rows$resultgit$before$version, rows$resultgit$after$version)
  expect_identical(rows$resultgit$after$commit, new)
  expect_identical(rows$resultgit$lockfile_match, "different")
  expect_identical(rows$resultgone$repository_candidate, "unavailable")
  expect_identical(rows$resultgone$outcome, "failed_retained")
  expect_identical(rows$resultgone$reason, "update failed")
  expect_identical(rows$resultcurrent$outcome, "already_current")
  expect_identical(rows$resultbroken$repository_candidate, "available")
  expect_identical(rows$resultbroken$outcome, "failed_retained")
  expect_identical(rows$resultbroken$after, rows$resultbroken$before)
  expect_identical(rows$resultbroken$usability$dependencies, "compatible")
  expect_length(unique(vapply(result$attempt_log, `[[`, "", "id")), result$attempts)
  expect_identical(tools::md5sum(lock), original)

  unavailable <- suppressMessages(renvvv_update(backend = NULL,
    args_update = list(library = target), packages = "resultgone",
    prefer_binaries = FALSE, details = TRUE
  ))
  gone <- .result_rows(unavailable)$resultgone
  expect_identical(gone$outcome, "update_unavailable")
  expect_identical(gone$repository_candidate, "unavailable")
  expect_null(unavailable$attempt_log[[1L]]$error)
})

test_that("an explicit project selects the provisioned and inspected library", {
  skip_if_not_installed("testthat", "3.1.7")
  project <- .result_tempdir()
  override <- .result_tempdir()
  on.exit(unlink(c(project, override), recursive = TRUE), add = TRUE)
  library <- renv::paths$library(project = project)
  lock <- file.path(project, "renv.lock")
  renv::lockfile_write(list(Packages = list(resultproject = list(
    Package = "resultproject", Version = "1.0",
    Source = "Repository", Repository = "CRAN", Requirements = character()
  ))), file = lock)
  testthat::local_mocked_bindings(.check_renv_activation = function() NULL)
  testthat::local_mocked_bindings(
    available.packages = function(...) matrix(
      "2.0", ncol = 1, dimnames = list("resultproject", "Version")
    ),
    .package = "utils"
  )
  testthat::local_mocked_bindings(
    restore = function(packages, project, library, ...) {
      expect_identical(library, renv::paths$library(project = project))
      stop("fixture archive missing")
    },
    install = function(packages, project, library, ...) {
      expect_true(dir.exists(project))
      version <- if (dir.exists(file.path(library, "resultproject"))) "2.0" else "1.0"
      .result_fixture(library, "resultproject", version, Repository = "CRAN")
    },
    .package = "renv"
  )
  args <- list(project = project)
  install <- suppressMessages(renvvv_install(
    "resultproject", args_install = c(args, list(library = override)),
    details = TRUE, prefer_binaries = FALSE
  ))
  combined <- suppressMessages(renvvv_restore_and_update(backend = NULL,
    args_restore = args, args_update = args, details = TRUE, prefer_binaries = FALSE
  ))
  expect_identical(install$packages[[1L]]$library, normalizePath(override, winslash = "/"))
  expect_identical(combined$phases$restore$packages[[1L]]$after$version, "1.0")
  expect_identical(combined$packages[[1L]]$library, normalizePath(library, winslash = "/"))
  expect_identical(combined$packages[[1L]]$after$version, "2.0")
  expect_true(all(vapply(combined$attempt_log, `[[`, "", "library") ==
                    normalizePath(library, winslash = "/")))
})

test_that("a current or newer version from the wrong source cannot complete an update", {
  skip_if_not_installed("testthat", "3.1.7")
  project <- .result_tempdir()
  target <- .result_tempdir()
  on.exit(unlink(c(project, target), recursive = TRUE), add = TRUE)
  packages <- c("resultcurrent", "resultnewer", "resultupgraded", "resultcorrect")
  records <- lapply(setNames(packages, packages), function(package) list(
    Package = package, Version = "1.0", Source = "Repository",
    Repository = "CRAN", Requirements = character()
  ))
  renv::lockfile_write(list(Packages = records), file = file.path(project, "renv.lock"))
  # A repository label difference alone is not a different source (see below).
  github <- function(library, package, version) {
    .result_fixture(library, package, version, RemoteType = "github",
                    RemoteUsername = "other", RemoteRepo = package,
                    RemoteSha = paste(rep("d", 40), collapse = ""))
  }
  github(target, "resultcurrent", "2.0")
  github(target, "resultnewer", "3.0")
  .result_fixture(target, "resultupgraded", "1.0", Repository = "CRAN")
  .result_fixture(target, "resultcorrect", "3.0", Repository = "CRAN")

  testthat::local_mocked_bindings(.check_renv_activation = function() NULL)
  testthat::local_mocked_bindings(
    available.packages = function(...) matrix(
      "2.0", nrow = length(packages), dimnames = list(packages, "Version")
    ),
    .package = "utils"
  )
  testthat::local_mocked_bindings(
    install = function(packages, library, ...) {
      expect_identical(unname(packages), "resultupgraded")
      github(library, "resultupgraded", "2.0")
    },
    .package = "renv"
  )
  result <- suppressMessages(renvvv_update(backend = NULL,
    args_update = list(project = project, library = target),
    prefer_binaries = FALSE, details = TRUE
  ))
  rows <- .result_rows(result)
  expect_identical(result$status, "partial")
  expect_identical(rows$resultcorrect$outcome, "already_current")
  for (package in setdiff(packages, "resultcorrect")) {
    expect_identical(rows[[package]]$outcome, "failed")
    expect_match(rows[[package]]$reason, "source")
  }
})

test_that("an inspection error does not verify completion or invalidate other packages", {
  skip_if_not_installed("testthat", "3.1.7")
  target <- .result_tempdir()
  on.exit(unlink(target, recursive = TRUE), add = TRUE)
  original_dependencies <- renv::dependencies
  testthat::local_mocked_bindings(
    install = function(packages, library, ...) {
      for (package in packages) .result_fixture(library, package, "1.0")
    },
    dependencies = function(path, ...) {
      if (basename(dirname(path)) == "resultunknown") stop("fixture inspection error")
      original_dependencies(path, ...)
    },
    .package = "renv"
  )
  args <- list(library = target)
  mixed <- suppressMessages(renvvv_install(
    c("resultunknown", "resultgood"), args_install = args, details = TRUE
  ))
  rows <- .result_rows(mixed)
  expect_identical(mixed$status, "partial")
  expect_identical(rows$resultgood$usability$dependencies, "compatible")
  expect_identical(rows$resultunknown$outcome, "installed")
  expect_identical(rows$resultunknown$usability$dependencies, "unverified")
  expect_identical(rows$resultunknown$usability$reason, "fixture inspection error")
  testthat::local_mocked_bindings(.renv_install_cached = function(...) character())
  unknown <- suppressMessages(renvvv_install(
    "resultunknown", args_install = args, details = TRUE, prefer_cache = TRUE
  ))
  expect_identical(unknown$status, "failed")
  expect_identical(unknown$packages[[1L]]$usability$dependencies, "unverified")
})

test_that("the documented JSON encoding preserves arrays and null values", {
  skip_if_not_installed("testthat", "3.1.7")
  skip_if_not_installed("jsonlite")
  target <- .result_tempdir()
  on.exit(unlink(target, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(
    install = function(packages, library, ...) {
      .result_fixture(library, packages, "1.0")
      warning("fixture warning")
    },
    .package = "renv"
  )
  encode <- function(result) {
    jsonlite::toJSON(result, auto_unbox = TRUE, null = "null", na = "null")
  }
  empty <- suppressMessages(renvvv_install(
    character(), args_install = list(library = target), details = TRUE
  ))
  for (field in c("packages", "attempt_log", "effective_backends")) {
    expect_match(encode(empty), paste0('"', field, '":[]'), fixed = TRUE)
  }
  one <- suppressWarnings(suppressMessages(renvvv_install(
    "resultjson", args_install = list(library = target), details = TRUE
  )))
  parsed <- jsonlite::fromJSON(encode(one), simplifyVector = FALSE)
  expect_identical(parsed$status, "complete")
  expect_identical(parsed$effective_backends, list("renv"))
  expect_length(parsed$packages, 1L)
  expect_length(parsed$attempt_log, 1L)
  expect_identical(parsed$packages[[1L]]$backends, list("renv"))
  expect_identical(parsed$packages[[1L]]$attempt_ids, list("install:1"))
  expect_identical(parsed$attempt_log[[1L]]$packages, list("resultjson"))
  expect_identical(parsed$attempt_log[[1L]]$references, list("resultjson"))
  expect_identical(parsed$attempt_log[[1L]]$warnings, list("fixture warning"))
  expect_match(encode(one), '"before":null', fixed = TRUE)
  expect_match(encode(one), '"commit":null', fixed = TRUE)
})

test_that("updates ignore repository labels but still require the candidate version", {
  skip_if_not_installed("testthat", "3.1.7")
  project <- .result_tempdir()
  target <- .result_tempdir()
  lock <- file.path(project, "renv.lock")
  old_lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA_character_)
  on.exit({
    if (is.na(old_lockfile)) Sys.unsetenv("RENV_PATHS_LOCKFILE") else
      Sys.setenv(RENV_PATHS_LOCKFILE = old_lockfile)
    unlink(c(project, target), recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_LOCKFILE = lock)
  packages <- c("labelmoved", "labelstuck", "labelgithub", "labelgone")
  records <- lapply(setNames(packages, packages), function(pkg) list(
    Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN"
  ))
  renv::lockfile_write(list(Packages = records), file = lock)
  for (pkg in packages) .result_fixture(target, pkg, "1.0", Repository = "CRAN")
  # labelstuck was reinstalled from a mirror at the same version.
  .result_fixture(target, "labelstuck", "1.0", Repository = "RSPM")
  testthat::local_mocked_bindings(.check_renv_activation = function() NULL)
  testthat::local_mocked_bindings(
    available.packages = function(...) matrix(
      c("2.0", "2.0", "2.0"), ncol = 1,
      dimnames = list(c("labelmoved", "labelstuck", "labelgithub"), "Version")
    ),
    .package = "utils"
  )
  testthat::local_mocked_bindings(
    install = function(packages, library, ...) {
      for (pkg in vapply(packages, .extract_pkg_name, "")) {
        if (pkg == "labelmoved") {
          .result_fixture(library, pkg, "2.0", Repository = "RSPM")
        } else if (pkg == "labelgithub") {
          .result_fixture(library, pkg, "2.0", RemoteType = "github",
                          RemoteUsername = "example", RemoteRepo = pkg,
                          RemoteSha = paste(rep("c", 40), collapse = ""))
        }
        # labelstuck: the backend never attempts the candidate.
      }
      invisible(NULL)
    },
    .package = "renv"
  )
  # These legacy installer fixtures select roots. Hard skips require staging.
  update <- function(roots) suppressMessages(renvvv_update(backend = NULL,
    args_update = list(library = target), packages = roots,
    prefer_binaries = FALSE, details = TRUE
  ))

  # The requested version installed under another repository label, and a
  # package without a candidate in a readable index: both succeed.
  ok <- update(c("labelmoved", "labelgone"))
  rows <- .result_rows(ok)
  expect_identical(rows$labelmoved$outcome, "updated")
  expect_identical(rows$labelmoved$after$version, "2.0")
  expect_identical(rows$labelgone$outcome, "update_unavailable")
  expect_identical(rows$labelgone$reason, "No candidate in the queried repository index.")
  expect_identical(ok$status, "complete")

  # Same version under another label is not an update; another source fails.
  bad <- update(c("labelstuck", "labelgithub"))
  rows <- .result_rows(bad)
  expect_identical(rows$labelstuck$outcome, "failed")
  expect_identical(rows$labelstuck$reason,
                   "Installed version is older than the update candidate.")
  expect_identical(rows$labelgithub$outcome, "failed")
  expect_identical(rows$labelgithub$reason, "Installed source differs from the update request.")
  expect_identical(bad$status, "failed")

  # Without a known candidate, a same-version relabel is still not an update.
  testthat::local_mocked_bindings(
    available.packages = function(...) {
      warning("unable to access index for repository")
      matrix(character(), ncol = 1, dimnames = list(NULL, "Version"))
    },
    .package = "utils"
  )
  .result_fixture(target, "labelstuck", "1.0", Repository = "CRAN")
  testthat::local_mocked_bindings(
    install = function(packages, library, ...) {
      .result_fixture(library, "labelstuck", "1.0", Repository = "RSPM")
    },
    .package = "renv"
  )
  relabelled <- suppressWarnings(update("labelstuck"))
  row <- .result_rows(relabelled)$labelstuck
  expect_identical(row$after$source, "RSPM")
  expect_false(row$outcome %in% c("updated", "failed"))
  expect_false(identical(relabelled$status, "complete"))
})

test_that("an unreadable repository index does not count as no candidate", {
  skip_if_not_installed("testthat", "3.1.7")
  project <- .result_tempdir()
  target <- .result_tempdir()
  lock <- file.path(project, "renv.lock")
  old_lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA_character_)
  on.exit({
    if (is.na(old_lockfile)) Sys.unsetenv("RENV_PATHS_LOCKFILE") else
      Sys.setenv(RENV_PATHS_LOCKFILE = old_lockfile)
    unlink(c(project, target), recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_LOCKFILE = lock)
  renv::lockfile_write(list(Packages = list(indexdown = list(
    Package = "indexdown", Version = "1.0", Source = "Repository", Repository = "CRAN"
  ))), file = lock)
  .result_fixture(target, "indexdown", "1.0", Repository = "CRAN")
  testthat::local_mocked_bindings(.check_renv_activation = function() NULL)
  testthat::local_mocked_bindings(
    available.packages = function(...) {
      warning("unable to access index for repository")
      matrix(character(), ncol = 1, dimnames = list(NULL, "Version"))
    },
    .package = "utils"
  )
  testthat::local_mocked_bindings(install = function(...) invisible(NULL), .package = "renv")
  result <- suppressWarnings(suppressMessages(renvvv_update(backend = NULL,
    args_update = list(library = target), prefer_binaries = FALSE, details = TRUE
  )))
  row <- .result_rows(result)$indexdown
  expect_identical(row$repository_candidate, "unverified")
  expect_false(identical(row$outcome, "update_unavailable"))
  expect_false(identical(result$status, "complete"))
})

test_that("matching installed versions must load even after an installer error", {
  skip_on_cran()
  skip_if_not_installed("testthat", "3.1.7")
  sb <- .recovery_sandbox()
  packages <- c("dcStay", "dcUp")
  utils::install.packages(packages, lib = sb$library, repos = c(CRAN = .recovery_update_fixture()$old),
                          type = "source", quiet = TRUE)
  writeLines('stop("broken")', file.path(sb$library, "dcStay", "R", "dcStay"))
  testthat::local_mocked_bindings(.install_request = function(...) stop("installer output error"))
  result <- suppressMessages(renv3_install(paste0(packages, "@1.0.0"), backend = "native",
    details = TRUE, args_install = list(project = sb$project, library = sb$library)))
  rows <- .result_rows(result)
  expect_identical(rows$dcStay$outcome, "already_satisfied")
  expect_identical(rows$dcStay$usability$loadability, "unloadable")
  expect_identical(rows$dcUp$usability$loadability, "loadable")
  expect_identical(result$status, "partial")
  expect_identical(result$environment_status, "partial")
})
