.pin_lock <- function() {
  list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = "https://cloud.r-project.org")),
       Packages = list(
         renv = list(Package = "renv", Version = as.character(utils::packageVersion("renv")),
                     Source = "GitHub", RemoteHost = "api.github.com", RemoteUsername = "rstudio",
                     RemoteRepo = "renv", RemoteType = "github", RemoteSha = strrep("a", 40L)),
         pinClient = list(Package = "pinClient", Version = "1.0.0", Source = "Repository",
                          Repository = "fixture", Imports = "renv (>= 0.17.0)")
       ))
}

.pin_copy <- function(library, pin) {
  stopifnot(file.copy(normalizePath(find.package("renv")), library, recursive = TRUE))
  file <- file.path(library, "renv", "DESCRIPTION")
  desc <- read.dcf(file)[1L, ]
  if (identical(pin$Source, "Repository")) {
    desc <- desc[!startsWith(names(desc), "Remote")]
    desc["Repository"] <- pin$Repository
  } else {
    fields <- grep("^Remote", names(pin), value = TRUE)
    desc[fields] <- unlist(pin[fields])
  }
  write.dcf(t(desc), file)
  file
}

test_that("population privately copies the exact cached renv pin for a runtime dependency", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  lock <- .pin_lock()
  pin <- lock$Packages$renv
  cache <- file.path(renv::paths$cache(), "renv", pin$Version, strrep("b", 32L))
  dir.create(cache, recursive = TRUE)
  desc <- .pin_copy(cache, pin)
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  dir.create("pinClient/R", recursive = TRUE)
  writeLines(c("Package: pinClient", "Version: 1.0.0", "Title: Local Pin",
               "Description: Exercise the runtime dependency.", "Imports: renv (>= 0.17.0)",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: MIT"),
             "pinClient/DESCRIPTION")
  writeLines(c("importFrom(renv, project)", "export(fixture)"), "pinClient/NAMESPACE")
  writeLines("fixture <- function() as.character(utils::packageVersion('renv'))", "pinClient/R/f.R")
  repo <- file.path(sb$root, "repo", "src", "contrib")
  dir.create(repo, recursive = TRUE)
  utils::tar(file.path(repo, "pinClient_1.0.0.tar.gz"), "pinClient", compression = "gzip", tar = "internal")
  tools::write_PACKAGES(repo, type = "source")
  lock$R$Repositories$fixture <- .recovery_file_url(file.path(sb$root, "repo"))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(c(path, desc))
  renv3_populate(sb$project, sb$library, scan = FALSE, skip = "pinClient")
  expect_length(list.files(sb$library), 0L)
  strict <- renv3_restore_exact(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(strict$renv_pin$action, "blocked")
  expect_true("renv" %in% strict$packages[[1L]]$recovery$blocked_by)
  expect_false(dir.exists(file.path(sb$library, "renv")))
  populate <- function(commit) {
    renv3_populate(sb$project, sb$library, prefer_binaries = FALSE, scan = FALSE,
                   pins = list(renv = list(commit = commit)))
  }
  conflict <- populate(strrep("c", 40L))
  expect_identical(conflict$renv_pin$action, "blocked")
  expect_false(conflict$renv_pin$native_attempted)
  expect_length(list.files(sb$library, all.files = TRUE, no.. = TRUE), 0L)
  result <- populate(pin$RemoteSha)
  expect_identical(result$renv_pin$action, "copied")
  expect_false(result$renv_pin$native_attempted)
  expect_identical(result$renv_pin$dependents, "pinClient")
  expect_false(.recovery_is_link(file.path(sb$library, "renv")))
  expect_identical(.recovery_run_fixture(sb$library, "pinClient"), pin$Version)
  expect_identical(tools::md5sum(c(path, desc)), before)
  expect_identical(.populate_renv(lock, sb$library, sb$project)$action, "present")
  # A newly selected root reaches a locked client through Imports alone.
  dir.create("pinRoot/R", recursive = TRUE)
  writeLines(c("Package: pinRoot", "Version: 1.0.0", "Title: Root",
               "Description: Use the locked client.", "Imports: pinClient",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: MIT"),
             "pinRoot/DESCRIPTION")
  writeLines("export(fixture)", "pinRoot/NAMESPACE")
  writeLines("fixture <- function() pinClient::fixture()", "pinRoot/R/f.R")
  utils::tar(file.path(repo, "pinRoot_1.0.0.tar.gz"), "pinRoot", compression = "gzip", tar = "internal")
  tools::write_PACKAGES(repo, type = "source")
  scoped <- lock
  scoped$R$Repositories$CRAN <- NULL
  target <- file.path(sb$root, "scoped")
  added <- renv3_populate(sb$project, target, scoped, packages = "pinRoot", extra = "pinRoot",
                          prefer_binaries = FALSE)
  expect_identical(added$renv_pin$action, "copied")
  expect_identical(added$renv_pin$dependents, "pinClient")
  expect_identical(.recovery_run_fixture(target, "pinClient"), pin$Version)
  expect_identical(.recovery_run_fixture(target, "pinRoot"), pin$Version)
  expect_identical(tools::md5sum(c(path, desc)), before)

  # A dependency found only by the development scan can be the first client of renv.
  scanned <- lock
  scanned$Packages$pinClient <- NULL
  scanned$R$Repositories$CRAN <- NULL
  renv::lockfile_write(scanned, path)
  writeLines("library(pinClient)", file.path(sb$project, "analysis.R"))
  before <- tools::md5sum(c(path, desc))
  for (setup in c(FALSE, TRUE)) {
    target <- file.path(sb$root, if (setup) "setup" else "populate")
    if (setup) {
      run <- renv3_setup(sb$project, target, prefer_binaries = FALSE)
      expect_identical(run$phases$verify$status, "complete")
      added <- run$phases$populate
    } else {
      added <- renv3_populate(sb$project, target, prefer_binaries = FALSE)
    }
    expect_identical(added$renv_pin$action, "copied")
    expect_identical(added$renv_pin$dependents, "pinClient")
    expect_identical(.recovery_run_fixture(target, "pinClient"), pin$Version)
    if (setup) {
      records <- renv::lockfile_read(path)$Packages
      expect_identical(records$renv, scanned$Packages$renv)
      expect_identical(records$pinClient$Version, "1.0.0")
      expect_identical(tools::md5sum(desc), before[desc])
    } else expect_identical(tools::md5sum(c(path, desc)), before)
  }
  lock$Packages$renv$RemoteSha <- strrep("c", 40L)
  expect_identical(.populate_renv(lock, sb$library, sb$project)$action, "blocked")
  expect_identical(unname(read.dcf(file.path(sb$library, "renv", "DESCRIPTION"), "RemoteSha")[1L, 1L]),
                   pin$RemoteSha)
})

test_that("population can copy an exact loaded tool pin outside .libPaths()", {
  skip_if_not_installed("callr")
  root <- getNamespaceInfo(asNamespace("renvvv"), "path")
  sb <- .recovery_sandbox()
  lock <- .pin_lock()
  lock$Packages$renv$RemoteUsername <- "fixture" # No native download for this origin.
  tool <- file.path(sb$root, "tools")
  dir.create(tool)
  desc <- .pin_copy(tool, lock$Packages$renv)
  before <- tools::md5sum(desc)
  result <- callr::r(function(root, tool, sb, lock) {
    loadNamespace("renv", lib.loc = tool)
    if (length(list.files(file.path(root, "R"), pattern = "[.]R$"))) {
      pkgload::load_all(root, quiet = TRUE, helpers = FALSE)
    } else {
      loadNamespace("renvvv", lib.loc = dirname(root))
    }
    populate <- get(".populate_renv", asNamespace("renvvv"))
    loaded <- dirname(getNamespaceInfo("renv", "path"))
    stopifnot(!tool %in% .libPaths(), normalizePath(loaded, winslash = "/") == tool)
    unsafe <- file.path(tool, "renv", "nested")
    error <- tryCatch(populate(lock, unsafe, sb$project), error = conditionMessage)
    stopifnot(grepl("Unsafe project renv destination", error), !dir.exists(unsafe))
    populate(lock, sb$library, sb$project)
  }, list(root, tool, sb, lock), user_profile = FALSE)
  expect_identical(result$action, "copied")
  expect_false(result$native_attempted)
  expect_true(.populate_renv_usable(sb$library))
  expect_identical(tools::md5sum(desc), before)
  expect_identical(unname(tools::md5sum(file.path(sb$library, "renv", "DESCRIPTION"))),
                   unname(before))
})

test_that("restore and unrelated requests never acquire a project pin", {
  sb <- .recovery_sandbox()
  lock <- .pin_lock()
  lock$Packages$pinClient$Imports <- NULL
  expect_null(.populate_renv(lock, sb$library, sb$project))
  lock$Packages$pinClient$Requirements <- "renv"
  expect_null(.populate_renv(lock, sb$library, sb$project, skip = "pinClient"))
  blocked <- .populate_renv(lock, sb$library, sb$project, recover = FALSE)
  expect_identical(blocked$action, "blocked")
  expect_match(blocked$reason, lock$Packages$renv$RemoteSha)
  expect_false(blocked$native_attempted)
  lock$Packages$renv <- NULL
  expect_match(.populate_renv(lock, sb$library, sb$project)$reason, "explicit renv pin")
  expect_length(list.files(sb$library, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("native acquisition checks exact origin, isolates failures and restores settings", {
  sb <- .recovery_sandbox()
  lock <- .pin_lock()
  pin <- lock$Packages$renv
  seen <- NULL
  fail <- TRUE
  local_mocked_bindings(install = function(packages, project, library, prompt, dependencies, repos) {
    seen <<- list(packages, project, library, dependencies, renv::config$cache.enabled(),
                  renv::config$pak.enabled())
    if (fail) stop("HTTP 404 token=private")
    .pin_copy(library, pin)
  }, .package = "renv")
  before <- options()[grep("^renv[.]config", names(options()))]
  result <- .populate_renv(lock, sb$library, sb$project)
  expect_true(result$native_attempted)
  expect_identical(result$action, "blocked")
  expect_false(grepl("private", result$reason))
  expect_match(result$reason, "HTTP 404")
  expect_identical(seen[[1L]], paste0("rstudio/renv@", pin$RemoteSha))
  expect_false(any(dir.exists(unlist(seen[2:3]))))
  expect_false(any(unlist(seen[4:6])))
  expect_identical(options()[grep("^renv[.]config", names(options()))], before)
  fail <- FALSE
  lock$Packages$renv$RemoteSha <- strrep("b", 40L)
  expect_identical(.populate_renv(lock, sb$library, sb$project)$action, "blocked")
  expect_false(dir.exists(file.path(sb$library, "renv")))
  lock$Packages$renv <- pin
  source <- pin[c("Source", "RemoteHost", "RemoteUsername", "RemoteRepo")]
  source$RemoteRef <- "required-branch"
  rules <- .operation_policy("populate", sb$project, sb$library, lock,
                             pins = list(renv = list(source = source)))
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old), add = TRUE)
  missing_ref <- .populate_renv(lock, sb$library, sb$project)
  expect_true(missing_ref$native_attempted)
  expect_identical(missing_ref$action, "blocked")
  expect_false(dir.exists(file.path(sb$library, "renv")))
  options(old)
  expect_identical(.populate_renv(lock, sb$library, sb$project)$action, "installed")
})

test_that("pin recovery refuses a cache destination or existing library guard", {
  sb <- .recovery_sandbox()
  lock <- .pin_lock()
  root <- renv::paths$cache()
  cache <- file.path(dirname(root), ".", basename(root), "destination")
  expect_error(.populate_renv(lock, cache, sb$project), "Unsafe")
  traversal <- file.path(root, "missing", "..", "destination")
  expect_error(.populate_renv(lock, traversal, sb$project), "Cannot resolve")
  expect_false(dir.exists(file.path(root, "missing")))
  expect_false(dir.exists(cache))
  guard <- file.path(sb$library, ".renvvv-recovery")
  dir.create(guard)
  expect_error(.populate_renv(lock, sb$library, sb$project), "Cannot lock")
  expect_true(dir.exists(guard))
})

test_that("only a development scan acquires a pin required solely by the project", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  lock <- .recovery_fixture()$cases$left
  pin <- .pin_lock()$Packages$renv
  cache <- file.path(renv::paths$cache(), "renv", pin$Version, strrep("b", 32L))
  dir.create(cache, recursive = TRUE)
  desc <- .pin_copy(cache, pin)
  writeLines(c("Package: Example", "Version: 1.0", "Imports: renv (>= 1.0.0)"),
             file.path(sb$project, "DESCRIPTION"))
  missing <- renv3_populate(sb$project, sb$library, lock, prefer_binaries = FALSE)
  expect_identical(missing$status, "partial")
  expect_match(missing$scan$unresolved[["renv"]], "explicit renv pin")
  expect_identical(.recovery_run_fixture(sb$library, "dcLeft"), "1.0.0")

  lock$Packages$renv <- pin
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(c(path, desc))
  strict <- renv3_restore_exact(sb$project, sb$library, prefer_binaries = FALSE)
  expect_null(strict$renv_pin)
  blind <- renv3_populate(sb$project, sb$library, prefer_binaries = FALSE, scan = FALSE)
  expect_null(blind$renv_pin)
  expect_false(dir.exists(file.path(sb$library, "renv")))
  run <- renv3_populate(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(run$status, "complete")
  expect_identical(run$renv_pin$action, "copied")
  expect_identical(.pkg_installed_version("renv", sb$library), pin$Version)
  lock$Packages$renv$RemoteSha <- strrep("c", 40L)
  blocked <- renv3_populate(sb$project, sb$library, lock, prefer_binaries = FALSE)
  expect_identical(blocked$status, "partial")
  expect_match(blocked$scan$unresolved[["renv"]], "Existing renv left unchanged")
  expect_identical(tools::md5sum(c(path, desc)), before)
})

test_that("a direct renv import accepts only a verified CRAN alias for the project pin", {
  skip_if_not(all(c("strict", "retry") %in% names(formals(renv::restore))))
  sb <- .recovery_sandbox()
  writeLines(c("Package: Example", "Version: 1.0", "Imports: renv"),
             file.path(sb$project, "DESCRIPTION"))
  cloud <- "https://cloud.r-project.org"
  pin <- list(Package = "renv", Version = as.character(utils::packageVersion("renv")),
              Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(REPO_NAME = cloud)),
               Packages = list(renv = pin))
  cache <- file.path(renv::paths$cache(), "renv", pin$Version, strrep("b", 32L))
  dir.create(cache, recursive = TRUE)
  desc <- .pin_copy(cache, pin)
  before <- tools::md5sum(desc)
  seen <- NULL
  local_mocked_bindings(install = function(packages, project, library, prompt, dependencies, repos) {
    seen <<- list(packages, repos)
    stop("HTTP 404")
  }, .package = "renv")

  run <- renv3_populate(sb$project, sb$library, lock, prefer_binaries = FALSE)
  expect_identical(run$status, "complete")
  expect_identical(run$renv_pin$action, "copied")
  expect_identical(.pkg_installed_version("renv", sb$library), pin$Version)
  expect_identical(tools::md5sum(desc), before)
  expect_null(seen)

  verify <- function(lib = sb$library) .populate_renv(lock, lib, sb$project, project_requires = TRUE)
  expect_identical(verify()$action, "present")
  lock$R$Repositories$other <- "https://elsewhere.invalid"
  expect_identical(verify()$action, "blocked")
  lock$R$Repositories <- list(REPO_NAME = "https://elsewhere.invalid")
  expect_identical(verify()$action, "blocked")

  empty <- file.path(sb$root, "empty")
  lock$R$Repositories <- list(CRAN = cloud)
  lock$Packages$renv$RemoteRepos <- "https://elsewhere.invalid"
  expect_identical(verify()$action, "blocked")
  expect_identical(verify(empty)$action, "blocked")
  expect_false(file.exists(file.path(empty, "renv")))
  expect_null(seen)

  lock$Packages$renv$RemoteRepos <- NULL
  lock$R$Repositories <- list(REPO_NAME = cloud)
  lock$Packages$renv$Version <- "0.0.0"
  expect_true(verify(file.path(sb$root, "unnamed"))$native_attempted)
  expect_identical(seen, list("renv@0.0.0", c(CRAN = cloud)))

  seen <- NULL
  lock$R$Repositories <- list(CRAN = cloud)
  lock$Packages$renv$Repository <- "RSPM"
  expect_true(verify(file.path(sb$root, "cold"))$native_attempted)
  expect_identical(seen, list("renv@0.0.0", c(CRAN = cloud)))
})

test_that("a direct renv import must load from the project library", {
  sb <- .recovery_sandbox()
  writeLines(c("Package: Example", "Version: 1.0", "Imports: renv"),
             file.path(sb$project, "DESCRIPTION"))
  dir.create(file.path(sb$project, "renv"))
  activate <- file.path(sb$project, "renv/activate.R")
  writeLines("# existing project", activate)
  before <- tools::md5sum(activate)
  missing <- renv3_populate(sb$project, prefer_binaries = FALSE)
  expect_identical(missing$status, "partial")
  expect_match(missing$scan$unresolved[["renv"]], "Missing or unusable")
  expect_null(missing$scan$version_only)
  expect_identical(missing$scan$discovery_issues$renv, missing$scan$unresolved[["renv"]])
  expect_identical(tools::md5sum(activate), before)
  expect_false(file.exists(file.path(sb$project, "renv.lock")))
})

test_that("matching metadata alone does not satisfy a required renv pin", {
  skip_if_not(all(c("strict", "retry") %in% names(formals(renv::restore))))
  sb <- .recovery_sandbox()
  writeLines(c("Package: Example", "Version: 1.0", "Imports: renv"),
             file.path(sb$project, "DESCRIPTION"))
  lock <- .pin_lock()
  lock$Packages$pinClient <- NULL
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  target <- file.path(sb$library, "renv")
  dir.create(target)
  desc <- file.path(target, "DESCRIPTION")
  expect_true(file.copy(.pin_copy(sb$root, lock$Packages$renv), desc))
  before <- tools::md5sum(c(path, desc))
  run <- renv3_populate(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(run$status, "partial")
  expect_identical(run$renv_pin$action, "blocked")
  expect_match(run$scan$unresolved[["renv"]], "unusable")
  expect_null(run$scan$version_only)
  expect_identical(tools::md5sum(c(path, desc)), before)
  expect_identical(list.files(target), "DESCRIPTION")
})

test_that("a hard skip allows a working project renv but prevents copying a matching tool", {
  sb <- .recovery_sandbox()
  lock <- .pin_lock()
  tool <- file.path(sb$root, "tool")
  dir.create(tool)
  .pin_copy(tool, lock$Packages$renv)
  original <- .libPaths()
  on.exit(.libPaths(original), add = TRUE)
  .libPaths(c(tool, original))
  old <- options(renvvv.package.policy = list(skip = "renv"))
  on.exit(options(old), add = TRUE)
  check <- function() .populate_renv(lock, sb$library, sb$project)
  denied <- check()
  expect_identical(denied$action, "blocked")
  expect_false(denied$native_attempted)
  expect_match(denied$reason, "policy")
  expect_false(dir.exists(file.path(sb$library, "renv")))
  .pin_copy(sb$library, lock$Packages$renv)
  expect_identical(check()$action, "present")
})

test_that("bare initialisation respects a skipped project renv before writing startup files", {
  skip_if_not_installed("callr")
  root <- getNamespaceInfo(asNamespace("renvvv"), "path")
  sb <- .recovery_sandbox()
  result <- callr::r(function(root, project, repo) {
    Sys.unsetenv(c("RENV_PROJECT", "RENV_PROFILE", "RENV_PATHS_LIBRARY", "RENV_PATHS_LIBRARY_ROOT",
                   "RENV_PATHS_LOCKFILE", "RENV_PATHS_RENV"))
    if (length(list.files(file.path(root, "R"), pattern = "[.]R$"))) {
      pkgload::load_all(root, quiet = TRUE, helpers = FALSE)
    } else {
      loadNamespace("renvvv", lib.loc = dirname(root))
    }
    options(repos = c(CRAN = repo), renv.config.pak.enabled = FALSE)
    library <- renv::paths$library(project = project)
    stopifnot(startsWith(library, paste0(project, "/")))
    setup <- function() renvvv::renv3_setup(project, skip = "renv", snapshot = FALSE)
    calls <- list(setup, function() renvvv::renv3_populate(project, skip = "renv"),
                  function() renvvv::renv3_init(project, packages = character(), skip = "renv"))
    errors <- vapply(calls, function(run) {
      error <- tryCatch(run(), error = conditionMessage)
      stopifnot(!length(list.files(project, all.files = TRUE, no.. = TRUE)))
      error
    }, "")

    dir.create(library, recursive = TRUE)
    stopifnot(file.copy(find.package("renv"), library, recursive = TRUE))
    desc <- file.path(library, "renv/DESCRIPTION")
    cat("X-Fixture: preserve the project copy\n", file = desc, append = TRUE)
    before <- tools::md5sum(desc)
    run <- setup()
    list(errors = errors, status = run$status, unchanged = identical(before, tools::md5sum(desc)),
         activated = file.exists(file.path(project, "renv/activate.R")))
  }, list(root, sb$project, .empty_repo()), wd = sb$root, user_profile = FALSE)
  expect_match(result$errors, "policy prohibits installing")
  expect_identical(result$status, "complete")
  expect_true(result$unchanged)
  expect_true(result$activated)
})

test_that("bare init checks only the selected renv identity before activation", {
  sb <- .recovery_sandbox()
  project <- sb$project
  library <- renv::paths$library(project = project)
  stopifnot(startsWith(library, paste0(project, "/")))
  old <- options(repos = c(local = .empty_repo()), renv.config.cache.enabled = FALSE,
                 renv.config.pak.enabled = FALSE, renv.tests.running = FALSE)
  on.exit(options(old), add = TRUE)
  init <- function(pin) {
    renv3_init(project, packages = character(), snapshot = FALSE, details = TRUE,
               pins = list(renv = pin, unused = list(version = "99.0.0")))
  }
  expect_error(init(list(version = "99.0.0")), "Cannot verify the renv pin")
  expect_error(init(list(sha256 = strrep("a", 64L))), "Cannot verify the renv pin")
  config <- file.path(project, "renvvv.json")
  writeLines('{"operations":{"init":{"pins":{"renv":{"version":"99.0.0"}}}}}', config)
  expect_error(renv3_setup(project, snapshot = FALSE), "Cannot verify the renv pin")
  unlink(config)
  expect_length(list.files(project, all.files = TRUE, no.. = TRUE), 0L)

  version <- as.character(getNamespaceVersion("renv"))
  run <- init(list(version = version))
  expect_identical(run$status, "complete")
  expect_identical(.pkg_installed_version("renv", library), version)
  expect_true(.populate_renv_usable(library))
})

test_that("bare setup validates the retained project copy's origin and checksum", {
  sb <- .recovery_sandbox()
  project <- sb$project
  library <- renv::paths$library(project = project)
  stopifnot(startsWith(library, paste0(project, "/")))
  dir.create(library, recursive = TRUE)
  repo <- .empty_repo()
  old <- options(repos = c(local = repo), renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  file <- .pin_copy(library, list(Source = "Repository", Repository = "local"))
  desc <- read.dcf(file)[1L, ]
  desc["RemoteRepos"] <- repo
  desc["RemoteArchiveSHA256"] <- strrep("b", 64L)
  write.dcf(t(desc), file)
  before <- tools::md5sum(file)
  pin <- list(version = unname(desc["Version"]), sha256 = strrep("b", 64L),
              source = list(Source = "Repository", Repository = "local"))
  setup <- function(pin) renv3_setup(project, pins = list(renv = pin), snapshot = FALSE)
  bad <- pin
  bad$sha256 <- strrep("a", 64L)
  expect_error(setup(bad), "Cannot verify the renv pin")
  options(repos = c(local = .recovery_file_url(sb$root)))
  expect_error(setup(pin), "Cannot verify the renv pin")
  expect_false(any(file.exists(file.path(project, c("renv/activate.R", ".Rprofile")))))
  options(repos = c(local = repo))
  expect_identical(setup(pin)$status, "complete")
  expect_identical(tools::md5sum(file), before)
})
