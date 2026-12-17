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
  before <- tools::md5sum(path)
  checked <- renv3_setup(sb$project, snapshot = FALSE, prefer_binaries = FALSE)
  expect_true(all(tools %in% checked$phases$verify$packages_verified))
  expect_identical(tools::md5sum(path), before)
  all <- renv3_setup(sb$project, prefer_binaries = FALSE)
  expect_setequal(as.character(all$phases$verify$packages_verified),
                  as.character(checked$phases$verify$packages_verified))
  expect_identical(all$status, "complete")
  expect_setequal(names(renv::lockfile_read(path)$Packages), c(packages, tools))
  expect_identical(tools::md5sum(names(production)), production)
})

test_that("explicit setup snapshots keep script-only dependencies out of the lock", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  renv::settings$snapshot.type("explicit", project = sb$project)
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcRight"),
             file.path(sb$project, "DESCRIPTION"))
  writeLines("library(dcZAfter)", file.path(sb$project, "analysis.R"))
  result <- renv3_setup(sb$project, sb$library, extra = "dcZAfter", prefer_binaries = FALSE)
  expect_identical(result$status, "complete")
  expect_true("dcZAfter" %in% result$phases$verify$packages_verified)
  packages <- c("dcABefore", "dcRight", "dcDep")
  expect_setequal(names(renv::lockfile_read(path)$Packages), packages)

  renv::settings$snapshot.type("all", project = sb$project)
  dir.create(file.path(sb$library, "brokenTool"))
  writeLines(c("Package: brokenTool", "Version: 1.0", "Repository: CRAN"),
             file.path(sb$library, "brokenTool", "DESCRIPTION"))
  dir.create(file.path(sb$library, "unreadableTool"))
  writeLines("malformed DCF", file.path(sb$library, "unreadableTool", "DESCRIPTION"))
  for (snapshot in c(FALSE, TRUE)) {
    partial <- renv3_setup(sb$project, sb$library, prefer_binaries = FALSE, snapshot = snapshot)
    expect_true(all(c("brokenTool", "unreadableTool") %in% names(partial$phases$verify$unresolved)))
    expect_true("dcZAfter" %in% partial$phases$verify$packages_verified)
    expect_identical(partial$environment_status, "partial")
    expect_identical(partial$snapshot_outcome, if (snapshot) "partial" else "skipped")
    if (!snapshot) expect_setequal(names(renv::lockfile_read(path)$Packages), packages)
  }
  expect_setequal(names(renv::lockfile_read(path)$Packages), c(packages, "dcZAfter"))
})

test_that("implicit setup snapshots ignore scripts in the target library", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  target <- file.path(sb$project, "target")
  dir.create(target)
  writeLines("library(dcZAfter)", file.path(target, "template.R"))
  run <- function() renv3_setup(sb$project, target, extra = "dcZAfter", prefer_binaries = FALSE)
  personal <- run()
  expect_identical(personal$status, "complete")
  expect_identical(.recovery_run_fixture(target, "dcZAfter"), "1.0.0")
  expect_identical(tools::md5sum(path), before)

  writeLines("library(dcZAfter)", file.path(sb$project, "analysis.R"))
  expect_identical(run()$status, "complete")
  expect_setequal(names(renv::lockfile_read(path)$Packages), c("dcABefore", "dcZAfter"))
})

test_that("snapshot.dev verifies and records installed suggestions without requesting installs", {
  skip_on_cran()
  skip_if_not(is.function(renv::settings$snapshot.dev), "renv lacks snapshot.dev")
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  renv::settings$snapshot.type("explicit", project = sb$project)
  renv::settings$snapshot.dev(FALSE, project = sb$project)
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcABefore", "Suggests: dcZAfter"),
             file.path(sb$project, "DESCRIPTION"))
  run <- function(...) renv3_setup(sb$project, sb$library, prefer_binaries = FALSE, ...)
  expect_identical(run(extra = "dcZAfter")$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")
  expect_identical(names(renv::lockfile_read(path)$Packages), "dcABefore")
  before <- tools::md5sum(path)
  renv::settings$snapshot.dev(TRUE, project = sb$project)
  for (snapshot in c(FALSE, TRUE)) {
    result <- run(snapshot = snapshot)
    expect_identical(result$status, "complete")
    expect_identical(result$phases$populate$attempts, 0L)
    expect_true("dcZAfter" %in% result$phases$verify$packages_verified)
    if (!snapshot) expect_identical(tools::md5sum(path), before)
  }
  expect_setequal(names(renv::lockfile_read(path)$Packages), c("dcABefore", "dcZAfter"))
})

test_that("a failing custom snapshot selector does not prevent setup verification", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE,
                 renv.snapshot.filter = function(project) stop("cannot discover"))
  on.exit(options(old), add = TRUE)
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  renv::settings$snapshot.type("custom", project = sb$project)
  for (snapshot in c(FALSE, TRUE)) {
    result <- renv3_setup(sb$project, sb$library, prefer_binaries = FALSE,
                          snapshot = snapshot, details = TRUE)
    expect_identical(result$phases$verify$status, "complete")
    expect_true("dcABefore" %in% result$phases$verify$packages_verified)
    if (snapshot) expect_identical(result$phases$snapshot$status, "failed")
    else expect_identical(result$status, "complete")
    expect_identical(tools::md5sum(path), before)
  }
})
