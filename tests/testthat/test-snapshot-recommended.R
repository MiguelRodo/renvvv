.snapshot_library_root <- function(sb, env = parent.frame()) {
  old_root <- Sys.getenv("RENV_PATHS_LIBRARY_ROOT", unset = NA)
  restore <- function() {
    if (is.na(old_root)) Sys.unsetenv("RENV_PATHS_LIBRARY_ROOT") else
      Sys.setenv(RENV_PATHS_LIBRARY_ROOT = old_root)
  }
  do.call(on.exit, list(as.call(list(restore)), add = TRUE), envir = env)
  Sys.setenv(RENV_PATHS_LIBRARY_ROOT = file.path(sb$root, "libs"))
}

test_that("managed snapshots use required system recommendations after the project library", {
  skip_if_not("MASS" %in% .snapshot_recommended())
  sb <- .recovery_sandbox()
  .snapshot_library_root(sb)
  old <- options(repos = c(CRAN = .empty_repo()))
  on.exit(options(old), add = TRUE)
  renv::settings$snapshot.type("explicit", project = sb$project)
  desc <- file.path(sb$project, "DESCRIPTION")
  imports <- function(value) writeLines(c("Package: demo", "Version: 1.0", paste("Imports:", value)), desc)
  imports("MASS")
  lib <- renv::paths$library(project = sb$project)
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  version <- .pkg_installed_version("MASS", .Library)
  first <- renv3_snapshot(sb$project)
  expect_identical(first$status, "complete", info = first$snapshot_error)
  expect_identical(first$packages$MASS$Version, version)
  expect_identical(first$locations$MASS$library, .Library)
  expect_false(dir.exists(file.path(lib, "MASS")))
  # Keep snapshot queries local while modelling a lock from a known CRAN mirror.
  mark_cran <- function() {
    lock <- renv::lockfile_read(first$lockfile)
    lock$R$Repositories <- list(CRAN = "https://cloud.r-project.org")
    renv::lockfile_write(lock, first$lockfile)
  }
  mark_cran()
  pin <- strrep("a", 40L)
  dir.create(file.path(lib, "client"))
  writeLines(c("Package: client", "Version: 1.0", "Imports: MASS", "RemoteType: github",
               "RemoteUsername: user", "RemoteRepo: client", "RemoteHost: api.github.com",
               paste("RemoteSha:", pin)), file.path(lib, "client", "DESCRIPTION"))
  imports("client")
  second <- renvvv_snapshot(sb$project)
  expect_identical(second$status, "complete", info = second$snapshot_error)
  expect_identical(second$packages$MASS, first$packages$MASS)
  expect_identical(second$packages$client$RemoteSha, pin)
  renv::settings$snapshot.type("all", project = sb$project)
  mark_cran()
  all <- renv3_snapshot(sb$project)
  expect_setequal(names(all$packages), c("client", "MASS"))
  expect_identical(all$packages$client, second$packages$client)
  expect_length(list.files(sb$project, "^renv-incomplete-"), 0L)

  renv::settings$snapshot.type("explicit", project = sb$project)
  mark_cran()
  before <- tools::md5sum(first$lockfile)
  restricted <- renv3_snapshot(sb$project, library = lib)
  expect_identical(restricted$status, "partial")
  expect_true("MASS" %in% restricted$unresolved$client)
  for (requirement in c("MASS (>= 999.0)", "missingFixture")) {
    imports(paste("client,", requirement))
    result <- renv3_snapshot(sb$project)
    expect_identical(result$status, "partial")
    expect_true(length(result$unresolved$DESCRIPTION) > 0L)
    expect_identical(tools::md5sum(first$lockfile), before)
  }
  for (spec in c("MASS=user/private", paste0("owner/MASS@", strrep("a", 40)))) {
    imports("MASS")
    cat("Remotes: ", spec, "\n", file = desc, append = TRUE, sep = "")
    protected <- renv3_snapshot(sb$project)
    expect_true("MASS" %in% names(protected$omitted))
    expect_identical(tools::md5sum(first$lockfile), before)
  }
  imports("MASS")
  private <- renv::lockfile_read(first$lockfile)
  private$R$Repositories <- list(MyOrg = "https://packages.example.org")
  private$Packages$MASS$Repository <- "MyOrg"
  renv::lockfile_write(private, first$lockfile)
  before <- tools::md5sum(first$lockfile)
  protected <- renv3_snapshot(sb$project)
  expect_true("MASS" %in% names(protected$omitted))
  expect_identical(tools::md5sum(first$lockfile), before)

  dir.create(file.path(lib, "MASS"))
  writeLines(c("Package: MASS", "Version: 88.1", "Repository: CRAN"), file.path(lib, "MASS", "DESCRIPTION"))
  local <- renv3_snapshot(sb$project)
  expect_identical(local$packages$MASS$Version, "88.1")
  expect_identical(local$locations$MASS$library, lib)
})

test_that("setup verifies bundled recommended packages before snapshotting", {
  skip_on_cran()
  skip_if_not("MASS" %in% .snapshot_recommended())
  sb <- .recovery_sandbox()
  .snapshot_library_root(sb)
  writeLines(c("Package: demo", "Version: 1.0", "Imports: MASS"), file.path(sb$project, "DESCRIPTION"))
  run <- renv3_setup(sb$project, repos = c(CRAN = .empty_repo()), prefer_binaries = FALSE)
  expect_identical(run$status, "complete", info = run$phases$snapshot$reason)
  expect_true("MASS" %in% run$phases$verify$system)
  expect_false(dir.exists(file.path(run$library, "MASS")))
  expect_identical(renv::lockfile_read(run$lockfile)$Packages$MASS$Version,
                   .pkg_installed_version("MASS", .Library))
  expect_null(getOption("renvvv.setup.recommended"))
})
