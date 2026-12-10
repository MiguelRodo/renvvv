test_that("an external lockfile is used without activating the working directory", {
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
    workspace <- file.path(root, operation)
    dir.create(workspace)
    result <- callr::r(function(workspace, lockfile, operation) {
      setwd(workspace)
      Sys.unsetenv(c("RENV_PROJECT", "RENV_PROFILE"))
      Sys.setenv(RENV_PATHS_LOCKFILE = lockfile,
                 RENV_PATHS_ROOT = tempfile(tmpdir = dirname(workspace)),
                 RENV_PATHS_CACHE = tempfile(tmpdir = dirname(workspace)))
      provision <- getExportedValue("renvvv", paste0("renvvv_", operation))
      report <- provision(github = FALSE, non_github = FALSE, details = TRUE,
                          prefer_binaries = FALSE)
      list(
        packages = vapply(report$packages, `[[`, "", "package"),
        project = renv::project(default = NULL),
        files = list.files(all.files = TRUE, no.. = TRUE)
      )
    }, args = list(workspace = workspace, lockfile = lockfile, operation = operation),
    user_profile = FALSE)
    expect_identical(result$packages, "digest")
    expect_null(result$project)
    expect_length(result$files, 0L)
  }
})
