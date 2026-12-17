test_that("profile, development and dynamic dependencies explain their selection", {
  sb <- .recovery_sandbox()
  p <- sb$project
  old <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = old), add = TRUE)
  Sys.setenv(RENV_PROFILE = "prod")
  writeLines(c("Package: App", "Version: 1.0", "Imports: runtime", "Suggests: testing (>= 2.0)",
               "Config/renv/profiles/prod/dependencies: deployed",
               "Config/renv/profiles/report/dependencies: reporting"), file.path(p, "DESCRIPTION"))
  for (app in c("sibling", "dev", "app")) {
    dir.create(file.path(p, app))
    writeLines(sprintf("library(%s)", app), file.path(p, app, "main.R"))
  }
  writeLines(c("sibling/", "dev/"), file.path(p, ".renvignore"))
  writeLines("bad <-", file.path(p, "broken.R"))
  scan <- .discover_dependencies(p, extra = "dynamic")
  expect_match(scan$issue, "incomplete")
  expect_setequal(names(scan$selected), c("app", "runtime", "deployed", "dynamic"))
  expect_identical(scan$selected$dynamic, "extra")
  expect_identical(scan$selected$app, "main.R")
  expect_identical(scan$selected$runtime, "Imports")
  expect_identical(scan$selected$deployed, "Config/renv/profiles/prod/dependencies")
  expect_false("testing" %in% .populate_requirements(p, NULL)$direct$package)

  renv::settings$snapshot.type("explicit", project = p)
  scan <- .discover_dependencies(p, dev = TRUE)
  expect_null(scan$issue)
  expect_setequal(names(scan$selected), c("runtime", "testing", "deployed"))
  expect_identical(scan$selected$testing, "Suggests")
  expect_true("testing" %in% .populate_requirements(p, NULL, TRUE)$direct$package)
  cat("Config/renv/snapshot/include-self: true\n", file = file.path(p, "DESCRIPTION"), append = TRUE)
  expect_true("App" %in% .project_dependencies(p)$Package)
  options_old <- options(renv.snapshot.ignore.self = TRUE)
  on.exit(options(options_old), add = TRUE)
  expect_false("App" %in% .project_dependencies(p)$Package)
})

test_that("invalid discovery requests fail before changing the project", {
  sb <- .recovery_sandbox()
  expect_error(renv3_setup(sb$project, extra = "owner/pkg"), "plain package names")
  expect_error(renv3_populate(sb$project, dev = NA), "dev must")
  expect_error(renv3_populate(sb$project, scan = FALSE, extra = "pkg"), "require dependency discovery")
  expect_error(renv3_restore_exact(sb$project, dev = TRUE), "unused argument")
  expect_length(list.files(sb$project), 0L)
})

test_that("new and locked projects opt in to development and extra packages", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  writeLines(c("Package: App", "Version: 1.0", "Imports: dcABefore", "Suggests: dcZAfter"),
             file.path(sb$project, "DESCRIPTION"))
  previous <- Sys.getenv("RENV_PATHS_LIBRARY", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_PATHS_LIBRARY") else
    Sys.setenv(RENV_PATHS_LIBRARY = previous), add = TRUE)
  Sys.setenv(RENV_PATHS_LIBRARY = file.path(sb$root, "new-library"))
  runtime <- renv3_setup(sb$project, repos = c(CRAN = fx$repo), extra = "dcProbe",
                         prefer_binaries = FALSE)
  expect_identical(runtime$status, "complete")
  saved <- names(renv::lockfile_read(runtime$lockfile)$Packages)
  expect_true("dcABefore" %in% saved)
  expect_false("dcProbe" %in% saved)
  expect_true("dcProbe" %in% runtime$phases$verify$packages_verified)
  expect_false(dir.exists(file.path(runtime$library, "dcZAfter")))
  expect_identical(runtime$phases$populate$scan$selected$dcProbe, "extra")
  expect_identical(.recovery_run_fixture(runtime$library, "dcProbe"), "1.0.0")

  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  renv::lockfile_write(lock, runtime$lockfile)
  before <- tools::md5sum(runtime$lockfile)
  dev <- renv3_populate(sb$project, sb$library, dev = TRUE, extra = "dcProbe",
                        prefer_binaries = FALSE)
  expect_identical(dev$status, "complete")
  expect_setequal(dev$scan$requested, c("dcProbe", "dcZAfter"))
  expect_identical(dev$scan$selected$dcZAfter, "Suggests")
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcProbe"), "1.0.0")
  expect_identical(tools::md5sum(runtime$lockfile), before)
})

test_that("malformed bounds do not become unconstrained installation requests", {
  sb <- .recovery_sandbox()
  renv::settings$snapshot.type("explicit", project = sb$project)
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcMissing (=> 2.0), dcProbe"),
             file.path(sb$project, "DESCRIPTION"))
  scan <- .discover_dependencies(sb$project, extra = "dcMissing")
  expect_identical(scan$rejected, "dcMissing")
  expect_false("dcMissing" %in% scan$deps$Package)
  expect_true("dcProbe" %in% scan$deps$Package)
  expect_match(scan$issue, "incomplete")
  renv::settings$snapshot.type("implicit", project = sb$project)
  writeLines("library(dcMissing)", file.path(sb$project, "script.R"))
  scan <- .discover_dependencies(sb$project)
  expect_false("dcMissing" %in% names(scan$selected))
  expect_true("dcProbe" %in% names(scan$selected))
})

test_that("a client cannot reintroduce a rejected version requirement during population", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  previous <- Sys.getenv("RENV_PATHS_LIBRARY", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_PATHS_LIBRARY") else
    Sys.setenv(RENV_PATHS_LIBRARY = previous), add = TRUE)
  Sys.setenv(RENV_PATHS_LIBRARY = file.path(sb$root, "new-library"))
  old <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = c(CRAN = fx$repo))
  on.exit(options(old), add = TRUE)
  writeLines(c("Package: demo", "Version: 1.0",
               "Imports: dcProbe (=> 2.0), dcProbeUser, dcZAfter"),
             file.path(sb$project, "DESCRIPTION"))
  path <- renv::paths$lockfile(project = sb$project)
  for (locked in c(FALSE, TRUE)) {
    if (locked) {
      lock <- fx$cases$consistent
      lock$Packages <- lock$Packages["dcABefore"]
      renv::lockfile_write(lock, path)
      before <- tools::md5sum(path)
    }
    run <- renv3_populate(sb$project, if (locked) sb$library, prefer_binaries = FALSE)
    library <- if (locked) sb$library else renv::paths$library(project = sb$project)
    expect_identical(run$status, "partial")
    expect_identical(run$scan$planned, "dcZAfter")
    expect_match(run$scan$unresolved[["dcProbe"]], "Invalid version requirement")
    rows <- stats::setNames(run$packages, vapply(run$packages, `[[`, "", "package"))
    expect_identical(rows$dcProbe$outcome, "failed")
    expect_identical(rows$dcProbeUser$outcome, "dependency_blocked")
    expect_false(any(dir.exists(file.path(library, c("dcProbe", "dcProbeUser")))))
    expect_identical(.recovery_run_fixture(library, "dcZAfter"), "1.0.0")
    if (locked) expect_identical(tools::md5sum(path), before) else expect_false(file.exists(path))
  }
})
