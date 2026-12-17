test_that("exact restore scopes the saved profile for policy, lock and library", {
  skip_if_not(all(c("strict", "retry") %in% names(formals(renv::restore))))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  project <- sb$project
  old <- options(renvvv.provision_renv = FALSE, renv.config.pak.enabled = FALSE,
                 repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  previous <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit({
    options(old)
    if (is.na(previous)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = previous)
  })
  Sys.setenv(RENV_PROFILE = "")
  root <- renv::paths$library(project = project)
  main <- renv::paths$lockfile(project = project)
  renv::lockfile_write(fx$cases$unavailable, main)
  Sys.setenv(RENV_PROFILE = "dev")
  library <- renv::paths$library(project = project)
  dev <- renv::paths$lockfile(project = project)
  dir.create(dirname(dev), recursive = TRUE)
  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  renv::lockfile_write(lock, dev)
  writeLines("dev", file.path(project, "renv/profile"))
  writeLines('{"profiles":{"dev":{"pins":{"dcABefore":{"version":"locked"}}}}}',
             file.path(project, "renvvv.json"))
  before <- tools::md5sum(c(main, dev))
  Sys.unsetenv("RENV_PROFILE")
  expect_error(renv3_restore_exact(project, packages = "absent"), "absent from the lockfile")
  expect_true(is.na(Sys.getenv("RENV_PROFILE", unset = NA)))
  result <- renv3_restore_exact(project, prefer_binaries = FALSE)
  expect_true(is.na(Sys.getenv("RENV_PROFILE", unset = NA)))
  expect_identical(result$status, "complete")
  expect_identical(result$policy_sources$pins$dcABefore$version, "renvvv.json.profiles.dev")
  expect_identical(.recovery_run_fixture(library, "dcABefore"), "1.0.0")
  expect_false(dir.exists(root))
  expect_identical(tools::md5sum(c(main, dev)), before)

  Sys.setenv(RENV_PROFILE = "")
  expect_identical(renv3_status(project)$lockfile, main)
  expect_length(renv3_policy(project)$pins, 0L)
  expect_identical(Sys.getenv("RENV_PROFILE", unset = NA), "")
})
