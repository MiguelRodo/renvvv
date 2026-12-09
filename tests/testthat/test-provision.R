.provision_test_engine <- function(root) {
  platform <- paste(R.version$platform, R.version$major,
                    strsplit(R.version$minor, ".", fixed = TRUE)[[1L]][1L], sep = "-")
  path <- file.path(root, platform, "engine-test")
  dir.create(path, recursive = TRUE)
  expect_true(file.copy(find.package("renv"), path, recursive = TRUE))
  saveRDS(list(version = as.character(packageVersion("renv")),
               ref = "stable", commit = strrep("a", 40), source = "test fixture",
               pak_cache = FALSE, pak_checked = TRUE),
          file.path(path, "engine.rds"))
  path
}

.provision_test_package <- function(repo, version) {
  source <- file.path(repo, "ProvisionFixture")
  dir.create(file.path(source, "R"), recursive = TRUE, showWarnings = FALSE)
  writeLines(c("Package: ProvisionFixture", paste("Version:", version),
               "Title: Test Fixture", "Description: A local package for tests.",
               "Author: Test Author", "Maintainer: Test Author <test@example.org>",
               "License: MIT"), file.path(source, "DESCRIPTION"))
  writeLines("export(fixture_version)", file.path(source, "NAMESPACE"))
  writeLines(sprintf("fixture_version <- function() '%s'", version),
             file.path(source, "R", "fixture.R"))
  contrib <- file.path(repo, "src", "contrib")
  dir.create(contrib, recursive = TRUE, showWarnings = FALSE)
  old <- setwd(repo)
  on.exit(setwd(old))
  archive <- file.path(contrib, paste0("ProvisionFixture_", version, ".tar.gz"))
  utils::tar(archive, "ProvisionFixture", compression = "gzip", tar = "internal")
  tools::write_PACKAGES(contrib, latestOnly = TRUE)
  invisible(archive)
}

test_that("an offline lookup uses only a completed, verified provisioner", {
  skip_if_not_installed("callr")
  root <- tempfile("provisioner-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  expect_error(renvvv_provisioner(root, offline = TRUE), "No verified compatible")
  expect_false(dir.exists(root))
  path <- .provision_test_engine(root)
  engine <- renvvv_provisioner(root, offline = TRUE)
  expect_identical(engine$version, as.character(packageVersion("renv")))
  expect_identical(engine$backend, "native")

  stamp <- file.path(path, "engine.rds")
  record <- readRDS(stamp)
  record$version <- "99.0.0"
  saveRDS(record, stamp)
  expect_error(renvvv_provisioner(root, offline = TRUE), "No verified compatible")
  expect_error(renvvv_provisioner(root, ref = "main"), "exact release")
  expect_false(.provision_supports_r(c(Depends = "R (>= 4.1.0)"), "4.0.0"))
  expect_true(.provision_supports_r(c(Depends = "R (>= 4.0.0), utils"), "4.0.0"))
})

test_that("the worker provisions all four modes without sourcing project startup", {
  skip_if_not_installed("callr")
  skip_if_not_installed("fs")
  installed <- find.package("renvvv", lib.loc = .libPaths(), quiet = TRUE)
  if (!length(installed)) skip("The worker requires an installed copy of renvvv")
  root <- tempfile("renvvv-provision-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  tools <- file.path(root, "tools")
  .provision_test_engine(tools)
  engine <- renvvv_provisioner(tools, offline = TRUE)
  project <- file.path(root, "project")
  dir.create(file.path(project, "renv", "profiles", "test"), recursive = TRUE)
  writeLines("test", file.path(project, "renv", "profile"))
  lock <- file.path(project, "renv", "profiles", "test", "renv.lock")
  startup <- file.path(project, ".Rprofile")
  writeLines("stop('The provisioning worker must not source .Rprofile')", startup)
  library <- file.path(project, "library")
  dir.create(library)
  expect_true(file.copy(find.package("renv"), library, recursive = TRUE))
  repo <- file.path(root, "repo")
  repos <- c(CRAN = paste0("file://", if (.Platform$OS.type == "windows") "/",
                            normalizePath(root, winslash = "/"), "/repo"))
  cache <- file.path(root, "cache")
  .provision_test_package(repo, "1.0.0")
  pin <- as.character(packageVersion("renv"))
  renv::lockfile_write(list(
    R = list(Version = as.character(getRversion()), Repositories = repos),
    Packages = list(
      renv = list(Package = "renv", Version = pin, Source = "Repository", Repository = "CRAN"),
      ProvisionFixture = list(Package = "ProvisionFixture", Version = "1.0.0",
                              Source = "Repository", Repository = "CRAN")
    )
  ), lock)
  files <- c(lock, startup, file.path(library, "renv", "DESCRIPTION"))
  before <- tools::md5sum(files)
  environment_before <- Sys.getenv()
  paths_before <- .libPaths()
  run <- function(operation, target = library, ...) {
    renvvv_provision(engine, operation, project, target, ...,
                     cache = cache, repos = repos, prefer_binaries = FALSE)
  }
  check <- function(target, version) {
    actual <- callr::r(function(lib) {
      library("ProvisionFixture", lib.loc = lib)
      ProvisionFixture::fixture_version()
    }, list(target))
    expect_identical(actual, version)
  }

  expect_error(run("install", packages = "renv@1.0.3"), "project renv pin")
  expect_error(run("restore", args_restore = list(clean = TRUE)), "worker-controlled")
  expect_error(run("restore", args_restore = list(cle = TRUE)), "worker-controlled")
  expect_error(run("restore", backend = "pak"), "not selected with a verified pak backend")
  expect_error(run("restore", file.path(cache, "library")), "cache roots must not overlap")
  result <- run("install", packages = "ProvisionFixture")
  expect_identical(result$engine$commit, engine$commit)
  expect_identical(result$engine$attempt_backend, "native")
  check(library, "1.0.0")
  .provision_test_package(repo, "2.0.0")
  run("update")
  check(library, "2.0.0")
  run("restore_and_update")
  check(library, "2.0.0")

  # The exact restore must succeed without any source repository.
  unlink(repo, recursive = TRUE)
  offline <- file.path(project, "offline-library")
  run("restore", offline)
  check(offline, "1.0.0")
  expect_identical(tools::md5sum(files), before)
  expect_identical(.libPaths(), paths_before)
  expect_identical(Sys.getenv(), environment_before)
})

test_that("an indirect change to the project renv is rolled back", {
  skip_if_not_installed("fs")
  library <- tempfile("renvvv-pin-")
  package <- file.path(library, "renv")
  dir.create(package, recursive = TRUE)
  on.exit(unlink(library, recursive = TRUE), add = TRUE)
  description <- file.path(package, "DESCRIPTION")
  writeLines(c("Package: renv", "Version: 1.0.3"), description)
  failure <- tryCatch(.provision_keep_renv(library, NULL, {
    writeLines(c("Package: renv", "Version: 1.3.1"), description)
    stop("failure after resolving dependencies")
  }), error = identity)
  expect_match(conditionMessage(failure), "rolled back")
  expect_identical(readLines(description), c("Package: renv", "Version: 1.0.3"))
})

test_that("pin rollback restores the link without writing to its cache entry", {
  skip_if_not_installed("fs")
  root <- tempfile("renvvv-linked-pin-")
  library <- file.path(root, "library")
  cache <- file.path(root, "cache")
  dir.create(library, recursive = TRUE)
  dir.create(cache)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  package <- file.path(library, "renv")
  description <- file.path(cache, "DESCRIPTION")
  writeLines(c("Package: renv", "Version: 1.0.3"), description)
  if (!suppressWarnings(file.symlink(cache, package))) skip("Directory links are unavailable")
  before <- tools::md5sum(description)
  expect_error(.provision_keep_renv(library, NULL, {
    stopifnot(file.rename(package, file.path(library, "previous-link")))
    dir.create(package)
    writeLines("Version: 1.3.1", file.path(package, "DESCRIPTION"))
  }), "rolled back")
  expect_true(fs::is_link(package))
  expect_identical(fs::path_real(package), fs::path_real(cache))
  expect_identical(tools::md5sum(description), before)
})

test_that("the released pak worker survives renv's target-only library scope", {
  skip_if_not_installed("callr")
  path <- .provision_r(.provision_load_pak)
  if (is.null(path)) skip("Released pak 0.11.2 is not installed")
  installed <- find.package("renvvv", lib.loc = .libPaths(), quiet = TRUE)
  if (!length(installed)) skip("The worker requires an installed copy of renvvv")

  expect_true(.provision_r(function(path, installed) {
    ns <- loadNamespace("renvvv", lib.loc = dirname(installed))
    library <- tempfile("pak-target-")
    dir.create(library)
    .libPaths(c(library, .Library))
    reason <- get(".provision_start_pak", ns)(path, library)
    if (!is.null(reason)) stop(reason)
    getExportedValue("pak", "lib_status")(lib = library)
    TRUE
  }, list(path, installed)))
})
