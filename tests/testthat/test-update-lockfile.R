test_that("preview and update protect an explicit lockfile in the merged target", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  on.exit(options(old), add = TRUE)
  utils::install.packages("dcUp", lib = sb$library, repos = c(CRAN = fx$old),
                          type = "source", quiet = TRUE)
  path <- file.path(sb$library, "dcUp", "other.lock")
  renv::lockfile_write(list(Packages = list(dcUp = list(
    Package = "dcUp", Version = "1.0.0", Source = "Repository", Repository = "CRAN"
  ))), path)
  bytes <- readBin(path, "raw", file.size(path))
  for (check in c(TRUE, FALSE)) {
    expect_error(
      renv3_update(check = check, backend = "native", prefer_binaries = FALSE,
                   args_update = list(project = sb$project, lockfile = path),
                   args_install = list(library = sb$library)),
      "target library must not contain project metadata or a lockfile"
    )
    expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "1.0.0")
    expect_identical(readBin(path, "raw", file.size(path)), bytes)
  }
})
