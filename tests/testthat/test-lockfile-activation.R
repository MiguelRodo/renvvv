test_that("an external lockfile activates only a local project", {
  skip_if_not_installed("callr")
  root <- tempfile("renvvv-lockfile-activation-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  lockfile <- file.path(root, "external.lock")
  renv::lockfile_write(list(
    R = list(Version = as.character(getRversion())),
    Packages = list(digest = list(
      Package = "digest", Version = "0.6.37", Source = "Repository",
      Repository = "CRAN", Requirements = c("R", "utils")
    ))
  ), lockfile)

  for (operation in c("restore", "update")) {
    for (profile in c("", "default")) {
      workspace <- tempfile(paste0(operation, "-"), tmpdir = root)
      dir.create(workspace)
      paths <- lockfile
      if (nzchar(profile)) {
        local_lockfile <- file.path(workspace, "renv.lock")
        renv::lockfile_write(list(R = list(Version = as.character(getRversion())),
                                  Packages = list()), local_lockfile)
        paths <- c(paths, local_lockfile)
      }
      before <- tools::md5sum(paths)
      result <- callr::r(function(workspace, lockfile, operation, profile) {
        setwd(workspace)
        Sys.unsetenv("RENV_PROJECT")
        Sys.setenv(RENV_PROFILE = profile, RENV_PATHS_LOCKFILE = lockfile,
                   RENV_PATHS_ROOT = tempfile(tmpdir = dirname(workspace)),
                   RENV_PATHS_CACHE = tempfile(tmpdir = dirname(workspace)),
                   RENV_PATHS_LIBRARY = tempfile(tmpdir = dirname(workspace)),
                   RENV_PATHS_SANDBOX = tempfile(tmpdir = dirname(workspace)),
                   RENV_PATHS_RENV = "renv")
        provision <- getExportedValue("renvvv", paste0("renvvv_", operation))
        report <- provision(github = FALSE, non_github = FALSE, details = TRUE,
                            prefer_binaries = FALSE)
        list(
          packages = vapply(report$packages, `[[`, "", "package"),
          project = renv::project(default = NULL)
        )
      }, args = list(workspace = workspace, lockfile = lockfile, operation = operation,
                     profile = profile), user_profile = FALSE)
      expect_identical(result$packages, "digest")
      expect_identical(tools::md5sum(paths), before)
      if (nzchar(profile)) {
        expect_true(all(file.exists(file.path(workspace, c(".Rprofile", "renv/activate.R")))))
      } else {
        expect_null(result$project)
        expect_length(list.files(workspace, all.files = TRUE, no.. = TRUE), 0L)
      }
    }
  }
})
