test_that("lockless setup verifies project renv for a discovered Git client", {
  skip_on_cran()
  skip_if_not("enrich" %in% names(formals(renv::record)))
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  dir.create(file.path(sb$root, "src/contrib"), recursive = TRUE)
  writeLines(c("Package: unrelated", "Version: 1.0", "NeedsCompilation: no"),
             file.path(sb$root, "src/contrib/PACKAGES"))
  repos <- c(CRAN = .recovery_file_url(sb$root))
  remote <- .recovery_git_fixture(imports = "renv (>= 0.17.0)",
                                  namespace = "importFrom(renv, project)")
  old <- Sys.getenv(c("GIT_ALLOW_PROTOCOL", "RENV_PATHS_LIBRARY"), unset = NA)
  on.exit({
    Sys.unsetenv(names(old))
    if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))
  }, add = TRUE)
  Sys.setenv(GIT_ALLOW_PROTOCOL = "file", RENV_PATHS_LIBRARY = sb$library)
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcRemote",
               paste0("Remotes: dcRemote=git::", remote$url, "@", remote$first)),
             file.path(sb$project, "DESCRIPTION"))
  run <- renv3_setup(sb$project, repos = repos, prefer_binaries = FALSE)
  pin <- run$phases$populate$renv_pin
  expect_identical(run$status, "complete", info = paste(unlist(run$phases$verify$unresolved)))
  expect_identical(run$phases$verify$status, "complete")
  expect_identical(pin$action, "present")
  expect_true(is.na(pin$locked))
  expect_match(pin$reason, "unpinned")
  expect_identical(pin$installed, .pkg_installed_version("renv", run$library))
  expect_identical(pin$dependents, "dcRemote")
  expect_identical(.recovery_run_fixture(run$library, "dcRemote"), "A")
  expect_identical(.provision_installed("dcRemote", run$library)$commit, remote$first)
  path <- renv::paths$lockfile(project = sb$project)
  expect_false(file.exists(path))

  desc <- file.path(sb$project, "DESCRIPTION")
  writeLines(sub("Imports: dcRemote", "Imports: dcRemote, renv (>= 999.0)", readLines(desc)), desc)
  failed <- renv3_setup(sb$project, repos = repos, prefer_binaries = FALSE)
  expect_false(failed$status == "complete")
  expect_match(failed$phases$verify$unresolved$renv, "999.0")
  expect_false(file.exists(path))
  expect_error(renv3_restore_exact(sb$project), "lockfile")

  # A different client can fail its own bound even with no project-level bound.
  bad <- .recovery_git_fixture(imports = "renv (>= 999.0)")
  project <- file.path(sb$root, "incompatible")
  dir.create(project)
  Sys.setenv(RENV_PATHS_LIBRARY = file.path(sb$root, "other-library"))
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcRemote",
               paste0("Remotes: dcRemote=git::", bad$url, "@", bad$first)),
             file.path(project, "DESCRIPTION"))
  blocked <- renv3_setup(project, repos = repos, prefer_binaries = FALSE)
  expect_false(blocked$status == "complete")
  expect_true("dcRemote" %in% names(blocked$phases$verify$unresolved))
  expect_false(dir.exists(file.path(blocked$library, "dcRemote")))
  expect_false(file.exists(renv::paths$lockfile(project = project)))
})

test_that("an unpinned runtime must be installed and loadable in the target itself", {
  sb <- .recovery_sandbox()
  lock <- list(Packages = list(client = list(Requirements = "renv")))
  attr(lock, "renvvv.lockless") <- TRUE
  check <- function() .populate_renv(lock, sb$library, sb$project)
  expect_identical(check()$action, "blocked")
  path <- file.path(sb$library, "renv")
  expect_false(file.exists(path))
  expect_true(file.copy(normalizePath(find.package("renv")), sb$library, recursive = TRUE))
  expect_identical(check()$action, "present")
  expect_identical(.populate_renv(lock, sb$library, sb$project, recover = FALSE)$action, "blocked")
  attr(lock, "renvvv.lockless") <- NULL
  expect_identical(check()$action, "blocked")
  lock$Packages$renv <- list(Package = "renv", Version = "invalid")
  expect_identical(check()$action, "blocked")
  lock$Packages$renv <- NULL
  attr(lock, "renvvv.lockless") <- TRUE
  desc <- file.path(path, "DESCRIPTION")
  original <- readLines(desc)
  writeLines(sub("^Version: .*", "Version: 999.0", original), desc)
  expect_identical(check()$action, "blocked")
  writeLines(original, desc)
  unlink(file.path(path, "Meta", "nsInfo.rds"))
  writeLines("import(renvvvNonexistentDependency)", file.path(path, "NAMESPACE"))
  expect_identical(check()$action, "blocked")
})
