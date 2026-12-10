test_that("update takes package requests from an explicit project or lockfile", {
  skip_on_cran()
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  lock <- function(packages) {
    value <- fx$cases$consistent
    value$Packages <- value$Packages[packages]
    value$Packages$dcDep$Version <- "1.0.0"
    value
  }
  # The working directory holds a different, inactive project.
  other <- file.path(sb$root, "other")
  dir.create(other)
  renv::lockfile_write(lock("dcZAfter"), file.path(other, "renv.lock"))
  old <- setwd(other)
  on.exit(setwd(old), add = TRUE)
  old_lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  Sys.unsetenv("RENV_PATHS_LOCKFILE")
  on.exit(if (!is.na(old_lockfile)) Sys.setenv(RENV_PATHS_LOCKFILE = old_lockfile), add = TRUE)
  old_libpaths <- .libPaths()
  on.exit(.libPaths(old_libpaths), add = TRUE)
  # renv redirects repositories to its own test repository under R CMD check.
  old_repos <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  on.exit(options(old_repos), add = TRUE)

  for (case in c("project", "lockfile", "backend")) {
    project <- file.path(sb$root, paste0("project-", case))
    dir.create(project)
    library <- renv::paths$library(project = project)
    dir.create(library, recursive = TRUE)
    utils::install.packages(
      file.path(fx$workspace, "repo", "src", "contrib", "Archive", "dcDep", "dcDep_1.0.0.tar.gz"),
      lib = library, repos = NULL, type = "source", quiet = TRUE
    )
    expect_identical(.pkg_installed_version("dcDep", library), "1.0.0")
    # A lockfile outside the project when supplied explicitly.
    lockfile <- if (case == "project") file.path(project, "renv.lock") else
      file.path(project, "elsewhere.lock")
    renv::lockfile_write(lock("dcDep"), lockfile)
    original <- readLines(lockfile)
    args_update <- switch(case,
      project = list(project = project),
      lockfile = list(lockfile = lockfile, library = library),
      backend = list(project = project, lockfile = lockfile)
    )
    details <- case == "backend"
    result <- suppressMessages(renvvv_update(
      args_update = args_update, prefer_binaries = FALSE, details = details,
      backend = if (details) "native" else NULL
    ))
    expect_identical(.pkg_installed_version("dcDep", library), "2.0.0")
    expect_true(is.na(.pkg_installed_version("dcZAfter", library)))
    expect_false(file.exists(file.path(other, "renv", "activate.R")))
    expect_identical(readLines(lockfile), original)
    if (details) {
      expect_identical(vapply(result$packages, `[[`, "", "package"), "dcDep")
      expect_identical(result$packages[[1]]$after$version, "2.0.0")
    }
  }
})

test_that("install and update with pak see pak from a tool library on .libPaths()", {
  skip_on_cran()
  skip_if_not_installed("pak")
  skip_if_not_installed("callr")
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  # Hide pak from subprocesses so renv has to expose it through the target
  # library search path.
  vars <- c("R_LIBS", "R_LIBS_USER", "R_LIBS_SITE")
  old_vars <- Sys.getenv(vars, unset = NA)
  Sys.setenv(R_LIBS = "", R_LIBS_USER = file.path(sb$root, "none"),
             R_LIBS_SITE = file.path(sb$root, "none"))
  on.exit({
    Sys.unsetenv(vars[is.na(old_vars)])
    if (any(!is.na(old_vars))) do.call(Sys.setenv, as.list(old_vars[!is.na(old_vars)]))
  }, add = TRUE)
  empty <- file.path(sb$root, "empty")
  dir.create(empty)
  skip_if(callr::r(function() requireNamespace("pak", quietly = TRUE),
                   libpath = empty, user_profile = FALSE),
          "pak is in the system library")
  old_repos <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  on.exit(options(old_repos), add = TRUE)
  # Released renv can exercise pak discovery without the cache integration.
  if (!is.null(.backend_pak_problem(renv_only = TRUE))) {
    testthat::local_mocked_bindings(.backend_pak_problem = function(renv_only = FALSE) NULL)
  }
  pak_attempts <- function(result) {
    Filter(function(e) identical(e$backend, "pak"), result$attempt_log)
  }
  # Inspect renv's library argument before the real call starts. Pak may reuse
  # its subprocess, which can hide a missing tool library on later attempts.
  install <- renv::install
  tool_libraries <- character()
  observe_install <- function(library = NULL, ...) {
    if (isTRUE(renv::config$pak.enabled())) {
      tools <- library[file.exists(file.path(library, "pak", "DESCRIPTION"))]
      tool_libraries <<- c(tool_libraries, as.character(tools)[1L])
    }
    do.call(install, as.list(match.call())[-1L], envir = parent.frame())
  }
  formals(observe_install) <- formals(install)
  testthat::local_mocked_bindings(install = observe_install, .package = "renv")

  library <- file.path(sb$root, "target")
  dir.create(library)
  result <- suppressMessages(renvvv_install(
    c("dcABefore", "dcZAfter"), args_install = list(library = library),
    backend = "pak", details = TRUE, prefer_binaries = FALSE
  ))
  expect_identical(result$selected_backend, "pak")
  attempts <- pak_attempts(result)
  expect_length(attempts, 1L)
  expect_identical(attempts[[1]]$state, "completed")
  expect_identical(.pkg_installed_version("dcABefore", library), "1.0.0")
  expect_identical(.pkg_installed_version("dcZAfter", library), "1.0.0")
  expect_true(is.na(.pkg_installed_version("pak", library)))

  # A missing package fails the whole pak request before either independent
  # package is installed. Bisected attempts still need the tool library.
  tool_libraries <- character()
  library <- file.path(sb$root, "target-bisect")
  result <- suppressMessages(renvvv_install(
    c("dcABefore", "dcMissing", "dcZAfter"), args_install = list(library = library),
    backend = "pak", details = TRUE, prefer_binaries = FALSE
  ))
  attempts <- pak_attempts(result)
  expect_identical(attempts[[1]]$state, "error")
  recovered <- Filter(function(e) e$strategy == "bisection" && e$state == "completed", attempts)
  expect_setequal(unlist(lapply(recovered, `[[`, "packages")), c("dcABefore", "dcZAfter"))
  expect_length(tool_libraries, length(attempts))
  expect_false(anyNA(tool_libraries))
  expect_identical(.recovery_run_fixture(library, "dcABefore"), "1.0.0")
  expect_identical(.recovery_run_fixture(library, "dcZAfter"), "1.0.0")
  expect_true(is.na(.pkg_installed_version("pak", library)))

  lock <- fx$cases$left
  lock$Packages$dcLeft <- NULL
  # The BiocManager option selects the standard path. Repository packages
  # in that path still use renv and need the same tool-library access.
  for (biocmanager_install in c(FALSE, TRUE)) {
    project <- file.path(sb$root, paste0("project-pak-", biocmanager_install))
    dir.create(project)
    library <- renv::paths$library(project = project)
    dir.create(library, recursive = TRUE)
    utils::install.packages(
      file.path(fx$workspace, "repo", "src", "contrib", "Archive", "dcDep", "dcDep_1.0.0.tar.gz"),
      lib = library, repos = NULL, type = "source", quiet = TRUE
    )
    renv::lockfile_write(lock, file.path(project, "renv.lock"))
    tool_libraries <- character()
    result <- suppressMessages(renvvv_update(
      args_update = list(project = project), backend = "pak", details = TRUE,
      biocmanager_install = biocmanager_install, prefer_binaries = FALSE
    ))
    expect_identical(result$selected_backend, "pak")
    attempts <- pak_attempts(result)
    expect_gte(length(attempts), 1L)
    expect_identical(attempts[[1]]$state, "completed")
    expect_identical(.pkg_installed_version("dcDep", library), "2.0.0")
    expect_true(is.na(.pkg_installed_version("pak", library)))
    if (biocmanager_install) {
      expect_length(tool_libraries, length(attempts))
      expect_false(anyNA(tool_libraries))
      expect_false(any(dir.exists(tool_libraries)))
    }
  }
})
