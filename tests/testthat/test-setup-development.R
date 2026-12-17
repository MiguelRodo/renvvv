test_that("setup verifies personal tools but records project dependencies in the selected profile", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  profile <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit(if (is.na(profile)) Sys.unsetenv("RENV_PROFILE") else
    Sys.setenv(RENV_PROFILE = profile), add = TRUE)
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  for (name in c("prod", "dev")) {
    Sys.setenv(RENV_PROFILE = name)
    path <- renv::paths$lockfile(project = sb$project)
    dir.create(dirname(path), recursive = TRUE)
    renv::lockfile_write(lock, path)
    if (name == "prod") production <- tools::md5sum(path)
  }
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcRight", "Suggests: dcZAfter"),
             file.path(sb$project, "DESCRIPTION"))
  writeLines("library(dcPakIndependent)", file.path(sb$project, "analysis.R"))
  result <- renv3_setup(sb$project, dev = TRUE, extra = c("dcProbeUser", "dcDep", "dcPakIndependent"),
                         prefer_binaries = FALSE)
  expect_identical(result$status, "complete")
  expect_identical(result$lockfile, path)
  packages <- c("dcABefore", "dcRight", "dcDep", "dcPakIndependent")
  tools <- c("dcProbeUser", "dcProbe", "dcZAfter")
  for (pkg in tools) {
    expect_true(pkg %in% result$phases$verify$packages_verified)
    expect_identical(.recovery_run_fixture(result$library, pkg), "1.0.0")
  }
  expect_setequal(names(renv::lockfile_read(path)$Packages), packages)
  expect_identical(tools::md5sum(names(production)), production)
  restored <- renv3_restore(args_restore = list(project = sb$project, library = sb$library),
                            prefer_binaries = FALSE, details = TRUE)
  expect_setequal(vapply(restored$packages, `[[`, "", "package"), packages)
  expect_false(any(dir.exists(file.path(sb$library, tools))))
  expect_identical(.recovery_run_fixture(sb$library, "dcRight"), "1.0.0")

  renv::settings$snapshot.type("all", project = sb$project)
  all <- renv3_setup(sb$project, dev = TRUE, extra = "dcProbeUser", prefer_binaries = FALSE)
  expect_identical(all$status, "complete")
  expect_setequal(names(renv::lockfile_read(path)$Packages), c(packages, tools))
  expect_identical(tools::md5sum(names(production)), production)
})
