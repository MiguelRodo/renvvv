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

.provision_test_package <- function(repo, version, package = "ProvisionFixture", broken = FALSE) {
  source <- file.path(repo, package)
  dir.create(file.path(source, "R"), recursive = TRUE, showWarnings = FALSE)
  writeLines(c(paste("Package:", package), paste("Version:", version),
               "Title: Test Fixture", "Description: A local package for tests.",
               "Author: Test Author", "Maintainer: Test Author <test@example.org>",
               "License: MIT", if (broken) "Imports: renv (>= 99.0.0)"),
             file.path(source, "DESCRIPTION"))
  writeLines("export(fixture_version)", file.path(source, "NAMESPACE"))
  writeLines(if (broken) "stop('fixture fails during installation')" else
    sprintf("fixture_version <- function() '%s'", version),
             file.path(source, "R", "fixture.R"))
  contrib <- file.path(repo, "src", "contrib")
  dir.create(contrib, recursive = TRUE, showWarnings = FALSE)
  source <- normalizePath(source, winslash = "/", mustWork = TRUE)
  archive <- file.path(contrib, paste0(package, "_", version, ".tar.gz"))
  old <- setwd(contrib)
  on.exit(setwd(old))
  r <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "R.exe" else "R")
  output <- system2(r, c("CMD", "build", "--no-build-vignettes", shQuote(source)),
                    stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(output, "status"))) stop(paste(output, collapse = "\n"))
  tools::write_PACKAGES(contrib, type = "source", latestOnly = TRUE)
  if (!file.exists(file.path(contrib, "PACKAGES"))) stop("Could not index the fixture repository.")
  invisible(archive)
}

.provision_test_link <- function(from, to) {
  link <- if (.Platform$OS.type == "windows") Sys.junction else file.symlink
  isTRUE(suppressWarnings(link(from, to)))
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

test_that("upstream selection checks stable releases, exact refs and pak evidence", {
  skip_if_not_installed("callr")
  skip_if_not_installed("jsonlite")
  root <- tempfile("renv-selection-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  sha <- stats::setNames(strrep(c("a", "b", "c", "d"), 40),
                        c("1.3.1", "1.4.0", "1.5.0", "1.3.1.9000"))
  tag <- function(version, prerelease = FALSE) {
    list(tag_name = paste0("v", version), draft = FALSE, prerelease = prerelease)
  }
  requests <- character()
  fail_install <- FALSE
  testthat::local_mocked_bindings(
    .provision_github = function(path) {
      requests <<- c(requests, path)
      if (startsWith(path, "releases?")) {
        return(list(tag("1.3.1"), tag("1.7.0", TRUE), tag("1.5.0"), tag("1.4.0")))
      }
      if (startsWith(path, "releases/tags/v")) return(tag(sub("^releases/tags/v", "", path)))
      if (startsWith(path, "commits/v")) return(list(sha = sha[[sub("^commits/v", "", path)]]))
      list(status = if (endsWith(path, sha[["1.4.0"]])) "diverged" else "ahead")
    },
    .provision_download = function(url, path) {
      revision <- basename(url)
      version <- names(sha)[match(revision, sha)]
      member <- paste0("renv-", revision)
      dir.create(file.path(root, member), showWarnings = FALSE)
      writeLines(c("Package: renv", paste("Version:", version),
                   if (version == "1.5.0") "Depends: R (>= 99.0.0)"),
                 file.path(root, member, "DESCRIPTION"))
      old <- setwd(root)
      on.exit(setwd(old))
      utils::tar(path, member, compression = "gzip", tar = "internal")
    },
    .provision_install_engine = function(archive, library) {
      if (fail_install) stop("fixture bootstrap failure")
    },
    .provision_r = function(fun, ...) {
      if (identical(fun, .provision_load_pak)) return("test-pak")
      TRUE
    }
  )
  engine <- renvvv_provisioner(root)
  expect_identical(engine$version, "1.4.0")
  expect_identical(engine$commit, sha[["1.4.0"]])
  expect_false("commits/v1.7.0" %in% requests)
  expect_error(renvvv_provisioner(root, backend = "pak"), "with the pak cache fix")
  fallback <- renvvv_provisioner(root, backend = "pak", fallback_native = TRUE)
  expect_identical(fallback$backend, "native")
  expect_match(fallback$fallback_reason, "lacks|does not contain")
  requests <- character()
  expect_identical(renvvv_provisioner(root, backend = "pak", fallback_native = TRUE), fallback)
  expect_length(requests, 0L)
  exact <- renvvv_provisioner(root, ref = "v1.3.1")
  expect_identical(exact$version, "1.3.1")
  expect_true("releases/tags/v1.3.1" %in% requests)
  expect_error(renvvv_provisioner(root, ref = "1.5.0"), "No compatible")
  dev <- renvvv_provisioner(root, ref = sha[["1.3.1.9000"]], backend = "pak")
  expect_identical(dev$backend, "pak")
  expect_identical(dev$commit, sha[["1.3.1.9000"]])
  requests <- character()
  expect_identical(renvvv_provisioner(root, ref = dev$commit, backend = "pak", offline = TRUE), dev)
  expect_length(requests, 0L)

  fail_install <- TRUE
  store <- dirname(engine$library)
  before <- list.files(store, all.files = TRUE, no.. = TRUE)
  expect_error(renvvv_provisioner(root, refresh = TRUE), "fixture bootstrap failure")
  expect_identical(list.files(store, all.files = TRUE, no.. = TRUE), before)
})

test_that("parallel publications do not expose incomplete installations", {
  skip_if_not_installed("callr")
  root <- tempfile("renv-parallel-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  existing <- .provision_test_engine(root)
  store <- dirname(existing)
  pending <- file.path(store, c(".stage-one", ".stage-two"))
  stamp <- readRDS(file.path(existing, "engine.rds"))
  stamp$ref <- "1.3.1"
  for (stage in pending) {
    dir.create(stage)
    expect_true(file.copy(file.path(existing, "renv"), stage, recursive = TRUE))
    saveRDS(stamp, file.path(stage, "engine.rds"))
  }
  expect_error(renvvv_provisioner(root, ref = "1.3.1", offline = TRUE), "No verified compatible")
  publish <- .provision_publish
  environment(publish) <- baseenv()
  workers <- lapply(pending, function(stage) {
    callr::r_bg(function(publish, stage, store, stamp) publish(stage, store, stamp),
                list(publish, stage, store, stamp), supervise = TRUE)
  })
  on.exit(for (worker in workers) if (worker$is_alive()) worker$kill(), add = TRUE)
  published <- vapply(workers, function(worker) {
    worker$wait(10000)
    worker$get_result()
  }, "")
  expect_length(unique(published), 2L)
  expect_true(all(file.exists(file.path(published, "engine.rds"))))
  expect_true(renvvv_provisioner(root, ref = "1.3.1", offline = TRUE)$library %in% published)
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
  pin_cache <- file.path(root, "pin-cache")
  dir.create(pin_cache)
  expect_true(file.copy(find.package("renv"), pin_cache, recursive = TRUE))
  pin_path <- file.path(pin_cache, "renv")
  project_pin <- file.path(library, "renv")
  linked <- .provision_test_link(pin_path, project_pin)
  if (!linked) expect_true(file.copy(pin_path, library, recursive = TRUE))
  repo <- file.path(root, "repo")
  repos <- c(CRAN = paste0("file://", if (.Platform$OS.type == "windows") "/",
                            normalizePath(root, winslash = "/"), "/repo"))
  cache <- file.path(root, "cache")
  shared <- file.path(root, "shared")
  dir.create(shared)
  sentinel <- file.path(shared, "sentinel")
  writeLines("unchanged", sentinel)
  env <- c(
    RENV_CONFIG_REPOS_OVERRIDE = "file:///nonexistent-CI-repo",
    RENV_PPM_ENABLED = "TRUE",
    RENV_PATHS_CACHE = cache,
    RENV_PATHS_LIBRARY_STAGING = shared,
    RENV_PATHS_SOURCE = shared,
    RENV_LOG_FILE = file.path(shared, "renv.log"),
    RENV_CONFIG_EXTERNAL_LIBRARIES = shared,
    RENV_PATHS_LOCKFILE = NA
  )
  old_env <- Sys.getenv(names(env), unset = NA)
  on.exit({
    Sys.unsetenv(names(old_env)[is.na(old_env)])
    if (any(!is.na(old_env))) do.call(Sys.setenv, as.list(old_env[!is.na(old_env)]))
  }, add = TRUE)
  Sys.unsetenv(names(env)[is.na(env)])
  do.call(Sys.setenv, as.list(env[!is.na(env)]))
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
  # Detect a rewrite even if the records serialize to the same JSON.
  cat("  \n", file = lock, append = TRUE)
  files <- c(lock, startup, file.path(library, "renv", "DESCRIPTION"))
  before <- tools::md5sum(files)
  environment_before <- Sys.getenv()
  paths_before <- .libPaths()
  run <- function(operation, target = library, ...) {
    renvvv_provision(engine, operation, project, target, ..., cache = cache)
  }
  check <- function(target, version) {
    actual <- callr::r(function(lib, package) {
      loadNamespace(package, lib.loc = lib)
      getExportedValue(package, "fixture_version")()
    }, list(target, "ProvisionFixture"))
    expect_identical(actual, version)
  }

  expect_error(run("install", packages = "renv@1.0.3"), "project renv pin")
  expect_error(run("restore", args_restore = list(clean = TRUE)), "worker-controlled")
  expect_error(run("restore", args_restore = list(cle = TRUE)), "worker-controlled")
  expect_error(run("restore", args_restore = list(rebuild = TRUE)), "worker-controlled")
  expect_error(run("restore", backend = "pak"), "not selected with a verified pak backend")
  expect_error(run("restore", file.path(cache, "library")), "Cache roots must not overlap")
  expect_error(run("restore", shared), "must not overlap")
  expect_error(renvvv_provision(engine, "restore", project, library, cache = shared),
               "Cache roots must not overlap")
  local <- renv::lockfile_read(lock)
  local$Packages$ProvisionFixture$Source <- "Local"
  local$Packages$ProvisionFixture$Path <- "./ProvisionFixture"
  local_lock <- file.path(project, "local.lock")
  renv::lockfile_write(local, local_lock)
  Sys.setenv(RENV_PATHS_LOCKFILE = local_lock)
  expect_error(run("restore"), "Local or project-relative lockfile sources")
  Sys.unsetenv("RENV_PATHS_LOCKFILE")

  .provision_test_package(repo, "1.0.0", "ProvisionBroken", broken = TRUE)
  run("install", packages = "ProvisionBroken", repos = repos, prefer_binaries = FALSE)
  expect_length(find.package("ProvisionBroken", lib.loc = library, quiet = TRUE), 0L)
  load_pin <- function() callr::r(function(lib) {
    as.character(getNamespaceVersion(loadNamespace("renv", lib.loc = lib)))
  }, list(library))
  expect_identical(load_pin(), pin)

  decoy <- renv::lockfile_read(lock)
  decoy$R$Repositories <- c(CRAN = "file:///nonexistent-lockfile-repo")
  decoy_lock <- file.path(project, "decoy.lock")
  renv::lockfile_write(decoy, decoy_lock)
  Sys.setenv(RENV_PATHS_LOCKFILE = "decoy.lock")
  result <- run("install", packages = "ProvisionFixture", repos = repos, details = TRUE)
  Sys.unsetenv("RENV_PATHS_LOCKFILE")
  expect_identical(result$engine$commit, engine$commit)
  expect_identical(result$engine$attempt_backend, "native")
  expect_identical(result$result$versions$renv, engine$version)
  expect_identical(as.character(result$result$effective_backends), "renv")
  check(library, "1.0.0")
  .provision_test_package(repo, "2.0.0")
  run("update", prefer_binaries = FALSE)
  check(library, "2.0.0")
  run("restore_and_update")
  check(library, "2.0.0")

  # The exact restore must succeed without any source repository.
  unlink(repo, recursive = TRUE)
  offline <- file.path(project, "offline-library")
  renvvv_provision(engine, "restore", project, offline)
  check(offline, "1.0.0")
  if (all(c("strict", "retry") %in% names(formals(renv::restore)))) {
    # Even with a Bioconductor section the isolated worker must reach the
    # cache before trying to bootstrap BiocManager or consult a repository.
    mixed <- renv::lockfile_read(lock)
    mixed$Bioconductor <- list(Version = "3.20")
    mixed_lock <- file.path(project, "mixed.lock")
    renv::lockfile_write(mixed, mixed_lock)
    checksum <- tools::md5sum(mixed_lock)
    Sys.setenv(RENV_PATHS_LOCKFILE = mixed_lock)
    fresh <- file.path(project, "policy-library")
    policy <- run("restore", fresh, staged = TRUE, details = TRUE, binary_policy = "exact_or_newer")
    expect_identical(policy$result$packages[[1L]]$acquisition, "cache")
    check(fresh, "1.0.0")
    expect_error(run("restore", fresh, staged = TRUE, binary_policy = "exact",
                     repos = c(CRAN = "file:///other-origin")), "exclude a locked package origin")
    expect_identical(tools::md5sum(mixed_lock), checksum)
    Sys.unsetenv("RENV_PATHS_LOCKFILE")
  }
  expect_identical(tools::md5sum(files), before)
  expect_identical(load_pin(), pin)
  if (linked) expect_identical(fs::path_real(project_pin), fs::path_real(pin_path))
  expect_identical(list.files(shared, all.files = TRUE, no.. = TRUE), "sentinel")
  expect_identical(readLines(sentinel), "unchanged")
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
  expect_match(conditionMessage(failure), "failure after resolving dependencies")
  expect_identical(readLines(description), c("Package: renv", "Version: 1.0.3"))

  failure <- tryCatch(suppressWarnings(.provision_keep_renv(library, NULL, {
    backup <- list.files(library, "^\\.renvvv-pin-", all.files = TRUE, full.names = TRUE)
    blocked <- file.path(backup, "unexpected")
    dir.create(blocked)
    writeLines("keep", file.path(blocked, "sentinel"))
    writeLines("Version: 1.3.1", description)
    stop("original failure")
  })), error = identity)
  expect_match(conditionMessage(failure), "Unable to quarantine")
  expect_match(conditionMessage(failure), "original failure")
  saved <- file.path(list.files(library, "^\\.renvvv-pin-", all.files = TRUE, full.names = TRUE),
                     "copy", "renv", "DESCRIPTION")
  expect_identical(readLines(saved), c("Package: renv", "Version: 1.0.3"))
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
  if (!.provision_test_link(cache, package)) skip("Directory links are unavailable")
  before <- tools::md5sum(description)
  expect_error(.provision_keep_renv(library, NULL, {
    stopifnot(!fs::is_link(package))
    writeLines("Version: 1.3.1", file.path(package, "DESCRIPTION"))
  }), "rolled back")
  expect_true(fs::is_link(package))
  expect_identical(fs::path_real(package), fs::path_real(cache))
  expect_identical(tools::md5sum(description), before)

  failure <- tryCatch(.provision_keep_renv(library, NULL, {
    writeLines("Version: 1.3.1", description)
    stop("original dependency error")
  }), error = identity)
  expect_match(conditionMessage(failure), "shared cache entry changed and was not repaired")
  expect_match(conditionMessage(failure), "original dependency error")
  expect_false(fs::is_link(package))
  expect_identical(readLines(file.path(package, "DESCRIPTION")),
                   c("Package: renv", "Version: 1.0.3"))
  expect_identical(readLines(description), "Version: 1.3.1")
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

test_that("a failed pak startup refuses or reports the native fallback", {
  testthat::local_mocked_bindings(.provision_start_pak = function(...) "fixture pak failure")
  engine <- list(version = "1.3.1.9000", commit = strrep("a", 40),
                 backend = "pak", attempt_backend = "pak", pak_version = "0.11.2")
  expect_error(.provision_activate_backend(engine, "unused", NULL), "fixture pak failure")
  engine$fallback_native <- TRUE
  fallback <- suppressMessages(.provision_activate_backend(engine, "unused", NULL))
  expect_identical(fallback$backend, "native")
  expect_identical(fallback$attempt_backend, "pak")
  expect_identical(fallback$commit, engine$commit)
  expect_identical(fallback$fallback_reason, "fixture pak failure")
  expect_null(fallback$pak_version)
})

test_that("upstream pak and native link the same exact cache entry", {
  store <- Sys.getenv("RENVVV_TEST_PAK_ENGINE")
  skip_if(!nzchar(store), "No verified upstream pak engine was supplied")
  ref <- "1ca554e79ff7d075de9742ad777ce3f698098f6e"
  engine <- renvvv_provisioner(store, ref = ref, backend = "pak", offline = TRUE)
  root <- tempfile("renvvv-pak-cache-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  project <- file.path(root, "project")
  dir.create(project)
  repo <- file.path(root, "repo")
  repos <- c(CRAN = paste0("file://", if (.Platform$OS.type == "windows") "/",
                            normalizePath(root, winslash = "/"), "/repo"))
  cache <- file.path(root, "cache")
  ambient <- file.path(root, "ambient-pak-cache")
  dir.create(ambient)
  writeLines("unchanged", file.path(ambient, "sentinel"))
  vars <- c("R_PKG_CACHE_DIR", "PKG_CACHE_DIR", "PKG_METADATA_CACHE_DIR",
            "PKG_PACKAGE_CACHE_DIR", "PKG_USE_BIOCONDUCTOR")
  old <- Sys.getenv(vars, unset = NA)
  on.exit({
    Sys.unsetenv(names(old)[is.na(old)])
    if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))
  }, add = TRUE)
  Sys.setenv(R_PKG_CACHE_DIR = ambient, PKG_CACHE_DIR = ambient,
             PKG_METADATA_CACHE_DIR = ambient, PKG_PACKAGE_CACHE_DIR = ambient,
             PKG_USE_BIOCONDUCTOR = "FALSE")
  .provision_test_package(repo, "1.0.0")
  renv::lockfile_write(list(
    R = list(Version = as.character(getRversion()), Repositories = repos),
    Packages = list(ProvisionFixture = list(
      Package = "ProvisionFixture", Version = "1.0.0", Source = "Repository", Repository = "CRAN"
    ))
  ), file.path(project, "renv.lock"))
  warm <- file.path(project, "warm")
  result <- renvvv_provision(engine, "install", project, warm,
                             packages = "ProvisionFixture", cache = cache, details = TRUE)
  expect_identical(result$engine$backend, "pak")
  expect_identical(result$result$versions, list(renv = engine$version, pak = engine$pak_version))
  expect_identical(as.character(result$result$effective_backends), "pak")
  warmed <- fs::path_real(file.path(warm, "ProvisionFixture"))
  expect_true(startsWith(as.character(warmed), paste0(fs::path_real(cache), "/")))
  unlink(repo, recursive = TRUE)
  for (backend in c("pak", "native")) {
    target <- file.path(project, backend)
    result <- renvvv_provision(engine, "restore", project, target,
                               cache = cache, backend = backend)
    expect_identical(result$engine$backend, backend)
    expect_identical(result$engine$commit, ref)
    path <- file.path(target, "ProvisionFixture")
    expect_identical(fs::path_real(path), warmed)
    expect_identical(callr::r(function(lib, package) {
      loadNamespace(package, lib.loc = lib)
      getExportedValue(package, "fixture_version")()
    }, list(target, "ProvisionFixture")), "1.0.0")
  }
  expect_identical(list.files(ambient, all.files = TRUE, no.. = TRUE), "sentinel")
})

test_that("site-only tools can provision without exposing ambient packages", {
  skip_if_not_installed("callr")
  skip_if_not_installed("fs")
  installed_renvvv <- find.package("renvvv", lib.loc = .libPaths(), quiet = TRUE)
  if (!length(installed_renvvv)) skip("The worker requires an installed copy of renvvv")
  root <- tempfile("renvvv-site-tools-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  tool_lib <- file.path(root, "tools")
  site <- file.path(root, "site")
  dir.create(tool_lib)
  dir.create(site)
  site_packages <- c("cli", "fs")
  packages <- c("renvvv", "renv", "callr", site_packages)
  # The callr child also runs covr's startup hook during coverage runs.
  if (identical(Sys.getenv("R_COVR"), "true")) packages <- c(packages, "covr")
  installed <- utils::installed.packages()
  deps <- tools::package_dependencies(
    packages, installed, which = c("Depends", "Imports"), recursive = TRUE
  )
  packages <- intersect(unique(c(packages, unlist(deps))), rownames(installed))
  packages <- setdiff(packages, rownames(utils::installed.packages(priority = "base")))
  tool_packages <- setdiff(packages, site_packages)
  expect_true(all(file.copy(find.package(tool_packages, lib.loc = .libPaths()),
                            tool_lib, recursive = TRUE)))
  expect_true(all(file.copy(find.package(site_packages, lib.loc = .libPaths()),
                            site, recursive = TRUE)))

  ambient <- .provision_test_package(file.path(root, "ambient"), "9.0.0", "ProvisionAmbient")
  utils::install.packages(ambient, repos = NULL, lib = site, type = "source", quiet = TRUE)
  repo <- file.path(root, "repo")
  target_package <- "ProvisionSiteTarget"
  .provision_test_package(repo, "1.0.0", target_package)
  engines <- file.path(root, "engines")
  .provision_test_engine(engines)
  site_env <- c(callr::rcmd_safe_env(), R_LIBS_SITE = site)
  result <- callr::r(function(root, repo, engines, tool_lib, site, target_package) {
    packages <- c("cli", "fs", "ProvisionAmbient")
    stopifnot(all(dirname(find.package(packages)) == site))

    engine <- renvvv::renvvv_provisioner(engines, offline = TRUE)
    dir.create(caller <- file.path(root, "caller"))
    dir.create(project <- file.path(root, "project"))
    target <- file.path(project, "library")
    cache <- file.path(root, "cache")
    writeLines("stop('must not source the target startup')", file.path(project, ".Rprofile"))
    startup <- tools::md5sum(file.path(project, ".Rprofile"))
    options(renv.config.sandbox.enabled = FALSE, renv.config.user.profile = FALSE,
            renv.config.user.environ = FALSE)
    renv::load(project = caller, quiet = TRUE)
    .libPaths(c(tool_lib, .libPaths()))
    stopifnot(!site %in% .libPaths(), !length(.Library.site))

    repos <- c(CRAN = paste0("file://", if (.Platform$OS.type == "windows") "/", repo))
    run <- function(pkg) renvvv::renvvv_provision(
      engine, "install", project, target, packages = pkg, repos = repos,
      cache = cache, staged = TRUE, details = TRUE, prefer_binaries = FALSE
    )$result$status
    kept <- run(target_package)
    denied <- run("ProvisionAmbient")
    target_ns <- loadNamespace(target_package, lib.loc = target)
    stopifnot(identical(tools::md5sum(file.path(project, ".Rprofile")), startup),
              !length(find.package("ProvisionAmbient", lib.loc = target, quiet = TRUE)))
    c(target = kept, ambient = denied,
      version = getExportedValue(getNamespaceName(target_ns), "fixture_version")())
  }, list(normalizePath(root, winslash = "/"), normalizePath(repo, winslash = "/"),
          engines, tool_lib, normalizePath(site, winslash = "/"), target_package),
  libpath = tool_lib, env = site_env, user_profile = FALSE, cmdargs = "--vanilla")
  expect_identical(result, c(target = "complete", ambient = "failed", version = "1.0.0"))
})

test_that("the pinned worker checks archive bytes without GitHub compare requests", {
  skip_if_not_installed("jsonlite")
  root <- tempfile()
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(
    .provision_github = function(...) stop("unexpected GitHub API request"),
    .provision_download = function(url, path) writeLines("wrong archive", path)
  )
  expect_error(.provision_bootstrap(root, .renvvv_pak_renv_ref, TRUE, FALSE), "SHA-256")
  expect_length(list.files(root, all.files = TRUE, no.. = TRUE), 0L)
})
