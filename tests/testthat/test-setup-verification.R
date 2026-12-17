test_that("setup reuses published probes only through read-only discovery", {
  skip_on_cran()
  skip_if_not_installed("fs")
  skip_if_not(all(c("strict", "retry") %in% names(formals(renv::restore))))
  sb <- .recovery_sandbox()
  progress <- file.path(sb$root, "progress")
  old <- options(renvvv.cli.progress = progress, renv.config.pak.enabled = FALSE,
                 renv.config.cache.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  lock <- .recovery_fixture()$cases$right
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  original <- .recovery_loadable
  calls <- character()
  env <- c("PKG_CRAN_MIRROR", "RENV_CONFIG_PAK_ENABLED")
  marker <- Sys.getenv(env, unset = NA_character_)
  testthat::local_mocked_bindings(.recovery_loadable = function(pkg, lib, script, ...) {
    if (identical(lib, sb$library)) {
      expect_identical(Sys.getenv(env, unset = NA_character_), marker)
    }
    calls <<- c(calls, lib)
    original(pkg, lib, script, ...)
  })
  run <- renv3_setup(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(run$status, "complete")
  expect_identical(run$phases$verify$reused, 2L)
  expect_identical(sum(calls == sb$library), 2L)
  expect_true(any(calls != sb$library))
  expect_null(attr(run$phases$restore, "target_checks"))
  expect_true(run$phases$verify$elapsed >= 0)
  messages <- readLines(progress)
  expect_true(any(grepl("Checked 2 of 2 final packages, reused 2 .*s elapsed", messages)))
  timings <- run$phases$restore$timings
  expect_gt(timings$verification, 0)
  expect_gt(timings$backend, 0)
  expect_identical(.recovery_run_fixture(sb$library, "dcRight"), "1.0.0")

  before <- tools::md5sum(run$lockfile)
  calls <- character()
  again <- renv3_setup(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(again$status, "complete")
  expect_identical(again$phases$restore$attempts, 0L)
  expect_identical(again$phases$verify$reused, 2L)
  expect_identical(sum(calls == sb$library), 2L)
  expect_identical(again$snapshot_outcome, "unchanged")
  expect_identical(tools::md5sum(run$lockfile), before)

  requirements <- .populate_requirements(sb$project, lock, FALSE)
  evidence <- list(identity = .setup_identity(sb$library, .recovery_base_packages()),
                   packages = names(lock$Packages))
  verify <- function(phases = run$phases) .setup_verify(phases, sb$library, requirements, evidence)
  expect_identical(verify(c(run$phases, list(update = list())))$reused, 0L)
  nested <- file.path(sb$library, "dcDep", "extdata", "input")
  dir.create(dirname(nested), recursive = TRUE)
  writeLines("working", nested)
  evidence$identity <- .setup_identity(sb$library, .recovery_base_packages())
  expect_identical(verify()$reused, 2L)
  writeLines("now broken", nested)
  expect_identical(verify()$reused, 0L)
  evidence$identity <- .setup_identity(sb$library, .recovery_base_packages())
  path <- file.path(sb$library, "dcDep", "DESCRIPTION")
  cat("RemoteSha: changed\n", file = path, append = TRUE)
  calls <- character()
  expect_identical(verify()$reused, 0L)
  expect_identical(length(calls), 2L)
  evidence$identity <- .setup_identity(sb$library, .recovery_base_packages())
  writeLines('stop("broken")', file.path(sb$library, "dcDep", "R", "dcDep"))
  expect_true("dcRight" %in% names(verify()$unresolved))
})

test_that("a changed runtime context invalidates setup probes", {
  previous <- Sys.getenv("RENVVV_VERIFY_PROBE", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENVVV_VERIFY_PROBE") else
    Sys.setenv(RENVVV_VERIFY_PROBE = previous))
  same <- .setup_context()
  expect_true(same())
  Sys.setenv(RENVVV_VERIFY_PROBE = tempfile())
  expect_false(same())
})

test_that("snapshot choice leaves setup's runtime checks unchanged", {
  skip_on_cran()
  skip_if_not("MASS" %in% .snapshot_recommended())
  repos <- c(CRAN = .recovery_fixture()$repo)
  old <- options(renv.config.pak.enabled = FALSE, repos = repos)
  on.exit(options(old), add = TRUE)
  check <- function(snapshot) {
    sb <- .recovery_sandbox()
    writeLines(c("Package: demo", "Version: 1.0", "Imports: MASS, dcProbeUser"),
               file.path(sb$project, "DESCRIPTION"))
    lib <- renv::paths$library(project = sb$project)
    dir.create(lib, recursive = TRUE)
    utils::install.packages("dcProbeUser", lib = lib, repos = repos, type = "source", quiet = TRUE)
    expect_identical(.recovery_run_fixture(lib, "dcProbeUser"), "1.0.0")
    writeLines('stop("broken")', file.path(lib, "dcProbe", "R", "dcProbe"))
    run <- renv3_setup(sb$project, repos = repos, prefer_binaries = FALSE, snapshot = snapshot)
    verify <- run$phases$verify
    expect_true("MASS" %in% verify$system)
    expect_true("renv" %in% verify$packages_verified)
    expect_true("dcProbe" %in% names(verify$unresolved))
    if (!snapshot) expect_false(file.exists(run$lockfile))
    c(run[c("environment_status", "policy_compliance", "lockfile_fidelity")],
      verify[c("packages_verified", "system", "unresolved")])
  }
  expect_identical(check(FALSE), check(TRUE))
})

test_that("setup verifies a broken recommendation in an explicit library", {
  skip_on_cran()
  skip_if_not("MASS" %in% .snapshot_recommended())
  sb <- .recovery_sandbox()
  repos <- c(CRAN = .empty_repo())
  writeLines(c("Package: demo", "Version: 1.0", "Imports: MASS"),
             file.path(sb$project, "DESCRIPTION"))
  dir.create(file.path(sb$library, "MASS"))
  writeLines(c("Package: MASS", "Version: 1.0", "Repository: CRAN"),
             file.path(sb$library, "MASS", "DESCRIPTION"))
  renv::lockfile_write(list(
    R = list(Version = as.character(getRversion()), Repositories = as.list(repos)),
    Packages = list()
  ), file.path(sb$project, "renv.lock"))
  for (ignored in c(FALSE, TRUE)) {
    if (ignored) renv::settings$ignored.packages("MASS", project = sb$project)
    for (snapshot in c(FALSE, TRUE)) {
      run <- renv3_setup(sb$project, sb$library, repos = repos, snapshot = snapshot,
                         prefer_binaries = FALSE)
      if (ignored) expect_null(run$phases$populate$scan$selected$MASS)
      expect_identical(run$environment_status, "failed")
      expect_length(run$phases$verify$system, 0L)
      expect_true("MASS" %in% names(run$phases$verify$unresolved))
    }
  }
})

test_that("explicit setup requires a tool's recommended dependency in the target", {
  skip_on_cran()
  skip_if_not("MASS" %in% .snapshot_recommended())
  sb <- .recovery_sandbox()
  repos <- c(CRAN = .recovery_update_fixture()$old)
  old <- options(renv.config.pak.enabled = FALSE, repos = repos)
  on.exit(options(old), add = TRUE)
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(list(
    R = list(Version = as.character(getRversion()), Repositories = as.list(repos)),
    Packages = list()
  ), path)
  renv::settings$snapshot.type("all", project = sb$project)
  utils::install.packages("dcStay", lib = sb$library, repos = repos, type = "source", quiet = TRUE)
  desc <- file.path(sb$library, "dcStay", "DESCRIPTION")
  metadata <- cbind(read.dcf(desc), Imports = "MASS")
  write.dcf(metadata, desc)
  expect_identical(.recovery_dep_names(dirname(desc)), "MASS")
  expect_identical(.recovery_run_fixture(sb$library, "dcStay"), "1.0.0")
  for (present in c(FALSE, TRUE)) {
    if (present) stopifnot(file.copy(file.path(.Library, "MASS"), sb$library, recursive = TRUE))
    for (snapshot in c(FALSE, TRUE)) {
      run <- renv3_setup(sb$project, sb$library, repos = repos, snapshot = snapshot,
                         prefer_binaries = FALSE)
      verify <- run$phases$verify
      expect_length(verify$system, 0L)
      expect_identical(run$environment_status, if (present) "complete" else "failed")
      expect_setequal(if (present) as.character(verify$packages_verified) else names(verify$unresolved),
                      c("MASS", "dcStay"))
      if (!present || !snapshot) expect_length(renv::lockfile_read(path)$Packages, 0L)
    }
  }
})
