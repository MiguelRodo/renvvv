.snapshot_fixture <- function(env = parent.frame()) {
  sb <- .recovery_sandbox(env)
  old <- options(repos = c(CRAN = .empty_repo()))
  do.call(on.exit, list(substitute(options(x), list(x = old)), add = TRUE), envir = env)
  stopifnot(file.copy(find.package("cli"), sb$library, recursive = TRUE))
  writeLines("library(cli)", file.path(sb$project, "analysis.R"))
  sb
}

test_that("implicit snapshots inspect the selected library and profile offline", {
  sb <- .snapshot_fixture()
  previous <- Sys.getenv("RENV_PROFILE", unset = NA)
  dir.create(file.path(sb$project, "renv", "profiles", "work"), recursive = TRUE)
  lock <- file.path(sb$project, "renv", "profiles", "work", "renv.lock")
  result <- renv3_snapshot(sb$project, sb$library, profile = "work")
  expect_identical(result$status, "complete", info = result$snapshot_error)
  expect_identical(normalizePath(result$candidate), normalizePath(lock))
  expect_identical(renv::lockfile_read(lock)$Packages$cli$Version,
                   as.character(utils::packageVersion("cli", lib.loc = sb$library)))
  expect_false(file.exists(file.path(sb$project, "renv.lock")))
  expect_identical(Sys.getenv("RENV_PROFILE", unset = NA), previous)
})

test_that("snapshot and status exclude inspected libraries before parsing scripts", {
  sb <- .snapshot_fixture()
  targets <- file.path(sb$project, c("target", "target.two"))
  for (target in targets) dir.create(target)
  libraries <- c(targets, sb$library)
  writeLines("library(personalTool)", file.path(targets[1L], "template.R"))
  writeLines("library(", file.path(targets[2L], "template.R"))
  ignore <- structure("/ignored[.]R$", asis = TRUE)
  old <- options(renv.renvignore.exclude = ignore)
  on.exit(options(old), add = TRUE)
  writeLines("library(", file.path(sb$project, "ignored.R"))

  snapshot <- renv3_snapshot(sb$project, libraries)
  expect_identical(snapshot$status, "complete", info = snapshot$snapshot_error)
  expect_named(snapshot$packages, "cli")
  status <- renv3_status(sb$project, libraries)
  discovered <- Filter(function(row) row$discovered, status$packages)
  expect_identical(vapply(discovered, `[[`, "", "package"), "cli")
  expect_identical(getOption("renv.renvignore.exclude"), ignore)

  before <- tools::md5sum(snapshot$lockfile)
  writeLines("library(", file.path(sb$project, "target-analysis.R"))
  expect_error(renv3_status(sb$project, libraries))
  expect_identical(renv3_snapshot(sb$project, libraries)$status, "failed")
  expect_identical(tools::md5sum(snapshot$lockfile), before)
  expect_identical(getOption("renv.renvignore.exclude"), ignore)
})

test_that("omissions and missing transitive dependencies preserve the good lock", {
  sb <- .snapshot_fixture()
  lock <- file.path(sb$project, "renv.lock")
  writeLines('{"R":{"Version":"4.0.0"},"Packages":{}}', lock)
  before <- tools::md5sum(lock)
  old <- list(getwd(), .libPaths(), Sys.getenv("RENV_PROFILE", unset = NA))
  result <- renvvv_snapshot(sb$project, sb$library, c("cli", "absentPkg"))
  expect_identical(result$status, "partial", info = result$snapshot_error)
  expect_named(result$omitted, "absentPkg")
  expect_named(renv::lockfile_read(result$candidate)$Packages, "cli")
  expect_identical(tools::md5sum(lock), before)

  dir.create(file.path(sb$library, "brokenPkg"))
  desc <- file.path(sb$library, "brokenPkg", "DESCRIPTION")
  writeLines(c("Package: brokenPkg", "Version: 1.2.3", "Repository: CRAN",
               "Imports: absentPkg"), desc)
  files <- c(lock, desc, file.path(sb$library, "cli", "DESCRIPTION"))
  before <- tools::md5sum(files)
  result <- renv3_snapshot(sb$project, sb$library, c("cli", "brokenPkg"))
  expect_identical(result$status, "partial", info = result$snapshot_error)
  expect_identical(result$unresolved$brokenPkg, "absentPkg")
  expect_match(result$candidate, "incomplete")
  expect_named(renv::lockfile_read(result$candidate)$Packages, c("brokenPkg", "cli"),
               ignore.order = TRUE)
  expect_identical(tools::md5sum(files), before)
  expect_true(.recovery_loadable("cli", sb$library, .recovery_probe_script(sb$root)))
  expect_identical(list(getwd(), .libPaths(), Sys.getenv("RENV_PROFILE", unset = NA)), old)
})

test_that("failed discovery and failed publication cannot empty the lockfile", {
  sb <- .snapshot_fixture()
  lock <- file.path(sb$project, "renv.lock")
  writeLines('{"R":{"Version":"4.0.0"},"Packages":{}}', lock)
  before <- tools::md5sum(lock)
  writeLines("library(privateSentinel", file.path(sb$project, "analysis.R"))
  # Repeat with a warm dependency cache so a cached parse error cannot look like an empty scan.
  for (attempt in 1:2) {
    output <- capture.output(messages <- capture.output(
      result <- renv3_snapshot(sb$project, sb$library), type = "message"
    ))
    expect_identical(result$status, "failed")
    expect_null(result$candidate)
    expect_true(nzchar(result$snapshot_error))
    expect_false(any(grepl("privateSentinel", c(output, messages, result$snapshot_error))))
    expect_identical(tools::md5sum(lock), before)
  }

  snapshot <- renv3_snapshot
  environment(snapshot) <- list2env(list(file.rename = function(...) FALSE),
                                    parent = environment(snapshot))
  result <- snapshot(sb$project, sb$library, "cli")
  expect_identical(result$status, "failed")
  expect_match(result$snapshot_error, "Cannot replace")
  expect_identical(result$policy_compliance, "compliant")
  expect_length(result$policy_failures, 0L)
  expect_identical(tools::md5sum(lock), before)
  expect_length(list.files(sb$project, pattern = "incomplete"), 0L)
})

test_that("an unreadable package does not hide an independent installed package", {
  sb <- .snapshot_fixture()
  dir.create(file.path(sb$library, "bad"))
  writeLines("Package: bad", file.path(sb$library, "bad", "DESCRIPTION"))
  renv::settings$snapshot.type("all", project = sb$project)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "partial", info = result$snapshot_error)
  expect_named(result$omitted, "bad")
  expect_named(result$packages, "cli")
  expect_false(file.exists(result$lockfile))
})

test_that("explicit snapshots ignore scripts and use the project library", {
  sb <- .snapshot_fixture()
  library <- renv::paths$library(project = sb$project)
  dir.create(library, recursive = TRUE)
  stopifnot(file.copy(file.path(sb$library, "cli"), library, recursive = TRUE))
  writeLines("Imports: cli",
             file.path(sb$project, "DESCRIPTION"))
  writeLines("library(absentPkg)", file.path(sb$project, "analysis.R"))
  renv::settings$snapshot.type("explicit", project = sb$project)
  result <- renv3_snapshot(sb$project)
  expect_identical(result$status, "complete", info = result$snapshot_error)
  expect_named(result$packages, "cli")
  expect_identical(renv3_snapshot(sb$project)$status, "complete")
})

test_that("a custom filter may select nothing but cannot fail silently", {
  sb <- .snapshot_fixture()
  renv::settings$snapshot.type("custom", project = sb$project)
  old <- options(renv.snapshot.filter = 'function(project) "cli"')
  on.exit(options(old), add = TRUE)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "complete")
  before <- tools::md5sum(result$lockfile)
  options(renv.snapshot.filter = c("function(project) {", "'cli'", "}"))
  expect_identical(renv3_snapshot(sb$project, sb$library)$status, "complete")
  options(renv.snapshot.filter = function(project) stop("cannot discover"))
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "failed")
  expect_match(result$snapshot_error, "cannot discover")
  expect_identical(tools::md5sum(result$lockfile), before)
  options(renv.snapshot.filter = function(project) character())
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "complete", info = result$snapshot_error)
  expect_length(result$packages, 0L)
})

test_that("an interrupted candidate write preserves the original bytes", {
  sb <- .snapshot_fixture()
  lock <- file.path(sb$project, "renv.lock")
  writeLines('{"R":{"Version":"4.0.0"},"Packages":{}}', lock)
  before <- tools::md5sum(lock)
  local_mocked_bindings(snapshot = function(lockfile, ...) {
    writeLines("{", lockfile)
    stop(structure(list(message = "interrupted"), class = c("interrupt", "condition")))
  }, .package = "renv")
  interrupted <- tryCatch(renv3_snapshot(sb$project, sb$library), interrupt = identity)
  expect_s3_class(interrupted, "interrupt")
  expect_identical(tools::md5sum(lock), before)
  expect_length(list.files(sb$project, pattern = "incomplete"), 0L)
})

test_that("invalid records and incompatible versions never replace a good lock", {
  sb <- .snapshot_fixture()
  old <- options(renv.config.snapshot.validate = FALSE)
  on.exit(options(old), add = TRUE)
  lock <- renv3_snapshot(sb$project, sb$library)$lockfile
  before <- tools::md5sum(lock)
  for (pkg in c("badName", "badVersion", "badImport")) {
    dir.create(file.path(sb$library, pkg))
    writeLines(c(paste("Package:", if (pkg == "badName") "other" else pkg),
                 paste("Version:", if (pkg == "badVersion") "garbage" else "1.0.0"),
                 "Repository: CRAN", if (pkg == "badImport") "Imports: cli (>= 99.0)"),
               file.path(sb$library, pkg, "DESCRIPTION"))
  }
  result <- renv3_snapshot(sb$project, sb$library, c("cli", "badName", "badVersion", "badImport"))
  expect_identical(result$status, "partial", info = result$snapshot_error)
  expect_named(result$omitted, c("badName", "badVersion"), ignore.order = TRUE)
  expect_match(result$unresolved$badImport, "cli >= 99.0")
  expect_named(renv::lockfile_read(result$candidate)$Packages, c("cli", "badImport"),
               ignore.order = TRUE)
  expect_identical(tools::md5sum(lock), before)
})

test_that("broken DCF and unknown sources preserve the previous lock", {
  sb <- .snapshot_fixture()
  old <- options(renv.config.snapshot.validate = FALSE)
  on.exit(options(old), add = TRUE)
  lock <- renv3_snapshot(sb$project, sb$library)$lockfile
  before <- tools::md5sum(lock)
  for (pkg in c("brokenDcf", "unknownOrigin")) {
    dir.create(file.path(sb$library, pkg))
    writeLines(c(paste("Package:", pkg), "Version: 1.0",
                 if (pkg == "brokenDcf") c("Repository: CRAN", "bad DCF")),
               file.path(sb$library, pkg, "DESCRIPTION"))
    result <- renv3_snapshot(sb$project, sb$library, c("cli", pkg))
    expect_identical(result$status, "partial", info = result$snapshot_error)
    expect_true("cli" %in% names(renv::lockfile_read(result$candidate)$Packages))
    if (pkg == "brokenDcf") expect_named(result$omitted, pkg)
    expect_identical(tools::md5sum(lock), before)
    expect_false(getOption("renv.config.snapshot.validate"))
  }
})

test_that("malformed explicit metadata cannot publish an empty lockfile", {
  sb <- .snapshot_fixture()
  desc <- file.path(sb$project, "DESCRIPTION")
  renv::settings$snapshot.type("explicit", project = sb$project)
  writeLines("Imports: cli", desc)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "complete")
  before <- tools::md5sum(result$lockfile)
  writeLines(c("Package: demo", "Version: 1.0", "Imports cli"), desc)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "failed")
  expect_true(nzchar(result$snapshot_error))
  expect_identical(tools::md5sum(result$lockfile), before)
})

test_that("implicit snapshots honour renv self exclusion and opt-in", {
  sb <- .snapshot_fixture()
  writeLines(c("Package: demo", "Version: 1.0", "Imports: cli"),
             file.path(sb$project, "DESCRIPTION"))
  dir.create(file.path(sb$project, "tests"))
  writeLines("library(demo)", file.path(sb$project, "tests", "testthat.R"))
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "complete", info = result$snapshot_error)
  expect_named(result$packages, "cli")
  expect_identical(renv3_snapshot(sb$project, sb$library)$status, "complete")
  old <- options(renv.snapshot.ignore.self = FALSE)
  on.exit(options(old), add = TRUE)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "partial")
  expect_named(result$omitted, "demo")
})

test_that("project requirements are checked even when renv drops them", {
  sb <- .snapshot_fixture()
  desc <- file.path(sb$project, "DESCRIPTION")
  renv::settings$snapshot.type("explicit", project = sb$project)
  writeLines("Imports: cli", desc)
  lock <- renv3_snapshot(sb$project, sb$library)$lockfile
  before <- tools::md5sum(lock)

  writeLines(c("Imports: cli", "Depends: R (>= 99.0)"), desc)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "partial")
  expect_match(result$unresolved$DESCRIPTION, "R >= 99.0")
  expect_identical(tools::md5sum(lock), before)

  writeLines(c("Imports: stats", "    cli"), desc)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_false(identical(result$status, "complete"))
  expect_match(result$unresolved$DESCRIPTION, "Invalid dependency")
  expect_identical(tools::md5sum(lock), before)
})

test_that("implicit snapshots leave ignored project requirements out", {
  sb <- .snapshot_fixture()
  writeLines("DESCRIPTION", file.path(sb$project, ".renvignore"))
  writeLines(c("Package: demoPkg", "Version: 1.0", "Imports: missingPkg"),
             file.path(sb$project, "DESCRIPTION"))
  writeLines(c("library(demoPkg)", "library(cli)"), file.path(sb$project, "analysis.R"))
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "complete", info = result$snapshot_error)
  expect_named(result$packages, "cli")
})

test_that("whitespace around a dependency constraint preserves the bound", {
  sb <- .snapshot_fixture()
  desc <- file.path(sb$project, "DESCRIPTION")
  renv::settings$snapshot.type("explicit", project = sb$project)
  writeLines("Imports: cli ( >= 1.0)", desc)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "complete", info = result$snapshot_error)
  before <- tools::md5sum(result$lockfile)
  writeLines("Imports: cli ( >= 99.0)", desc)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "partial")
  expect_match(result$unresolved$DESCRIPTION, "cli >= 99.0")
  expect_identical(tools::md5sum(result$lockfile), before)
})

test_that("implicit discovery distinguishes R-only and ignored descriptions", {
  sb <- .snapshot_fixture()
  desc <- file.path(sb$project, "DESCRIPTION")
  ignore <- file.path(sb$project, ".renvignore")
  writeLines("other.R", ignore)
  lock <- renv3_snapshot(sb$project, sb$library)$lockfile
  before <- tools::md5sum(lock)
  writeLines("Depends: R (>= 99.0)", desc)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "partial")
  expect_match(result$unresolved$DESCRIPTION, "R >= 99.0")
  expect_identical(tools::md5sum(lock), before)

  other <- .snapshot_fixture()
  writeLines("DESCRIPTION", file.path(other$project, ".renvignore"))
  writeLines("Imports cli", file.path(other$project, "DESCRIPTION"))
  expect_identical(renv3_snapshot(other$project, other$library)$status, "complete")
})

test_that("trailing zero components do not change project version bounds", {
  sb <- .snapshot_fixture()
  renv::settings$snapshot.type("explicit", project = sb$project)
  desc <- file.path(sb$project, "DESCRIPTION")
  bound <- paste0(getRversion(), ".0")
  writeLines(c("Imports: cli", paste0("Depends: R (>= ", bound, ")")), desc)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "complete", info = result$snapshot_error)
  before <- tools::md5sum(result$lockfile)
  writeLines(c("Imports: cli", paste0("Depends: R (< ", bound, ")")), desc)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "partial")
  expect_match(result$unresolved$DESCRIPTION, "R <")
  expect_identical(tools::md5sum(result$lockfile), before)
})

test_that("development bounds apply only when selected", {
  skip_if_not(is.function(renv::settings$snapshot.dev), "renv lacks snapshot.dev")
  sb <- .snapshot_fixture()
  renv::settings$snapshot.type("explicit", project = sb$project)
  writeLines("Suggests: cli (>= 99.0)", file.path(sb$project, "DESCRIPTION"))
  renv::settings$snapshot.dev(FALSE, project = sb$project)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "complete")
  before <- tools::md5sum(result$lockfile)
  renv::settings$snapshot.dev(TRUE, project = sb$project)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "partial")
  expect_match(result$unresolved$DESCRIPTION, "cli >= 99.0")
  expect_identical(tools::md5sum(result$lockfile), before)
})

test_that("all-package snapshots preserve pins behind dangling links", {
  sb <- .snapshot_fixture()
  link <- file.path(sb$library, "lostPkg")
  target <- file.path(sb$cache, "lostPkg")
  if (!suppressWarnings(file.symlink(target, link))) skip("Symlinks unavailable")
  original <- Sys.readlink(link)
  renv::settings$snapshot.type("all", project = sb$project)
  lock <- file.path(sb$project, "renv.lock")
  writeLines(paste0('{"R":{"Version":"4.0.0"},"Packages":{"lostPkg":',
                    '{"Package":"lostPkg","Version":"1.0","Source":"Repository",',
                    '"Repository":"CRAN"}}}'), lock)
  before <- tools::md5sum(lock)
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "partial", info = result$snapshot_error)
  expect_named(result$omitted, "lostPkg")
  expect_named(result$packages, "cli")
  expect_identical(tools::md5sum(lock), before)
  expect_identical(Sys.readlink(link), original)
  expect_true("lostPkg" %in% list.files(sb$library))
})

test_that("an unreadable library cannot produce a complete empty snapshot", {
  skip_on_os("windows")
  sb <- .snapshot_fixture()
  renv::settings$snapshot.type("all", project = sb$project)
  lock <- renv3_snapshot(sb$project, sb$library)$lockfile
  before <- tools::md5sum(lock)
  on.exit(Sys.chmod(sb$library, "0700"), add = TRUE, after = FALSE)
  Sys.chmod(sb$library, "0111")
  if (file.access(sb$library, 4L) == 0L) skip("User can still read the directory")
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "failed")
  expect_match(result$snapshot_error, "Cannot read")
  expect_identical(tools::md5sum(lock), before)
})

test_that("all-package snapshots report installations missing DESCRIPTION", {
  sb <- .snapshot_fixture()
  renv::settings$snapshot.type("all", project = sb$project)
  lock <- renv3_snapshot(sb$project, sb$library)$lockfile
  before <- tools::md5sum(lock)
  stopifnot(file.copy(find.package("rlang"), sb$library, recursive = TRUE))
  unlink(file.path(sb$library, "cli", "DESCRIPTION"))
  result <- renv3_snapshot(sb$project, sb$library)
  expect_identical(result$status, "partial", info = result$snapshot_error)
  expect_named(result$omitted, "cli")
  expect_true("rlang" %in% names(result$packages))
  expect_identical(tools::md5sum(lock), before)
})

test_that("ordinary packages snapshot the library search path without adopting renv", {
  sb <- .snapshot_fixture()
  second <- file.path(sb$root, "second")
  dir.create(second)
  stopifnot(file.copy(find.package("rlang"), second, recursive = TRUE))
  writeLines(c("Package: demo", "Version: 1.0", "Imports: rlang"),
             file.path(sb$project, "DESCRIPTION"))
  ignore <- file.path(sb$project, ".Rbuildignore")
  writeLines("^notes$", ignore)
  before <- tools::md5sum(ignore)
  previous <- .libPaths()
  on.exit(.libPaths(previous), add = TRUE)
  .libPaths(c(sb$library, second, previous))
  paths <- .libPaths()
  wd <- setwd(sb$project)
  on.exit(setwd(wd), add = TRUE, after = FALSE)
  files <- list.files(all.files = TRUE)
  for (i in 1:2) {
    result <- renv3_snapshot()
    expect_identical(result$status, "complete", info = result$snapshot_error)
    expect_named(result$packages, c("cli", "rlang"), ignore.order = TRUE)
    expect_identical(result$locations$cli$library, paths[1L])
    expect_identical(result$locations$rlang$library, paths[2L])
    expect_identical(result$packages$rlang$Version,
                     as.character(utils::packageVersion("rlang", lib.loc = second)))
    expect_identical(result$packages$rlang$Source, "Repository")
    expect_identical(.libPaths(), paths)
    expect_identical(tools::md5sum(ignore), before)
    expect_setequal(list.files(all.files = TRUE), c(files, "renv.lock"))
  }
  lock <- tools::md5sum(result$lockfile)
  limited <- renv3_snapshot(library = sb$library)
  expect_identical(limited$status, "partial")
  expect_named(limited$omitted, "rlang")
  expect_identical(tools::md5sum(result$lockfile), lock)
  expect_identical(.libPaths(), paths)
  expect_identical(tools::md5sum(ignore), before)
})

test_that("selected and loaded versions are reported separately", {
  sb <- .snapshot_fixture()
  if (!"package:cli" %in% search()) {
    library("cli", character.only = TRUE)
    on.exit(detach("package:cli"), add = TRUE)
  }
  loaded <- as.character(getNamespaceVersion("cli"))
  original <- getNamespaceInfo("cli", "path")
  desc <- file.path(sb$library, "cli", "DESCRIPTION")
  writeLines(sub("^Version: .*", "Version: 88.0.1", readLines(desc)), desc)
  old <- .libPaths()
  on.exit(.libPaths(old), add = TRUE)
  .libPaths(c(sb$library, old))
  result <- renv3_snapshot(sb$project)
  expect_identical(result$status, "complete", info = result$snapshot_error)
  expect_identical(result$packages$cli$Version, "88.0.1")
  expect_identical(result$locations$cli$library, .libPaths()[1L])
  expect_identical(result$locations$cli$version, "88.0.1")
  expect_true(result$locations$cli$attached)
  expect_identical(result$locations$cli$loaded_version, loaded)
  expect_identical(result$locations$cli$loaded_path, original)
  expect_identical(as.character(getNamespaceVersion("cli")), loaded)
  result <- renv3_snapshot(sb$project, library = c(dirname(original), sb$library))
  expect_identical(result$packages$cli$Version, loaded)
  other <- renv3_snapshot(sb$project, packages = "rlang")
  expect_named(other$packages, "rlang")
  expect_identical(other$locations$cli$loaded_version, loaded)
  expect_true(other$locations$cli$attached)
})

test_that("missing managed libraries never fall back to the session", {
  sb <- .snapshot_fixture()
  dir.create(file.path(sb$project, "renv"))
  writeLines("# existing project", file.path(sb$project, "renv", "activate.R"))
  expect_error(renv3_snapshot(sb$project), "existing snapshot libraries")
  expect_error(renv3_snapshot(sb$project, profile = "work"), "existing snapshot libraries")
  expect_error(renv3_snapshot(sb$project, library = file.path(sb$root, "missing")),
               "existing snapshot libraries")
  expect_false(file.exists(file.path(sb$project, "renv.lock")))
})

test_that("relocated renv settings keep missing project libraries isolated", {
  sb <- .snapshot_fixture()
  old <- Sys.getenv("RENV_PATHS_RENV", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("RENV_PATHS_RENV") else Sys.setenv(RENV_PATHS_RENV = old),
          add = TRUE)
  Sys.setenv(RENV_PATHS_RENV = "local-renv")
  renv::settings$snapshot.type("explicit", project = sb$project)
  writeLines("Imports: cli", file.path(sb$project, "DESCRIPTION"))
  lock <- renv::paths$lockfile(project = sb$project)
  writeLines('{"R":{"Version":"4.0.0"},"Packages":{}}', lock)
  before <- tools::md5sum(lock)
  expect_true(file.exists(file.path(sb$project, "local-renv", "settings.json")))
  expect_error(renv3_snapshot(sb$project), "existing snapshot libraries")
  expect_identical(tools::md5sum(lock), before)
})

test_that("a broken earlier link does not obscure an attached package", {
  sb <- .snapshot_fixture()
  if (!"package:cli" %in% search()) {
    library("cli", character.only = TRUE)
    on.exit(detach("package:cli"), add = TRUE)
  }
  first <- file.path(sb$root, "first")
  dir.create(first)
  link <- file.path(first, "cli")
  if (!suppressWarnings(file.symlink(file.path(sb$cache, "missing"), link))) {
    skip("Symlinks unavailable")
  }
  paths <- c(first, sb$library, .libPaths())
  result <- renv3_snapshot(sb$project, library = paths, packages = "rlang")
  expect_identical(result$status, "complete", info = result$snapshot_error)
  expect_named(result$packages, "rlang")
  expect_identical(result$locations$cli$library, normalizePath(sb$library, winslash = "/"))
  expect_identical(result$locations$cli$version, as.character(utils::packageVersion("cli")))
  expect_true(result$locations$cli$attached)
})

test_that("ordinary packages exclude installed copies reached through imports", {
  sb <- .snapshot_fixture()
  writeLines(c("Package: cli", "Version: 99.0", "Imports: consumer"),
             file.path(sb$project, "DESCRIPTION"))
  dir.create(file.path(sb$library, "consumer"))
  writeLines(c("Package: consumer", "Version: 1.0", "Repository: CRAN", "Imports: cli"),
             file.path(sb$library, "consumer", "DESCRIPTION"))
  old <- .libPaths()
  on.exit(.libPaths(old), add = TRUE)
  .libPaths(c(sb$library, old))
  result <- renv3_snapshot(sb$project)
  expect_identical(result$status, "complete", info = result$snapshot_error)
  expect_named(result$packages, "consumer")
  expect_false(file.exists(file.path(sb$project, ".Rbuildignore")))
  expect_false(dir.exists(file.path(sb$project, "renv")))
})

test_that("an activation hook protects the lock even if the renv directory is lost", {
  sb <- .snapshot_fixture()
  profile <- file.path(sb$project, ".Rprofile")
  lock <- file.path(sb$project, "renv.lock")
  writeLines('{"R":{"Version":"4.0.0"},"Packages":{}}', lock)
  for (hook in c('source("renv/activate.R")',
                 'if (file.exists("renv/activate.R")) source("renv/activate.R")',
                 'base::source(\n  file = "renv/activate.R")',
                 'sys.source(file.path("renv", "activate.R"), envir = globalenv())',
                 'source(file.path(".", "renv", "activate.R"))',
                 'if (interactive()) source(file.path(getwd(), "renv", "activate.R"))',
                 'hook <- file.path(getwd(), "renv", "activate.R"); source(hook)',
                 '(function() source("renv/activate.R"))()',
                 'source(file.path("renv", "activate.R", fsep = "/"))',
                 'activate <- function(path = "renv/activate.R") source(path); activate()',
                 'renv::load()')) {
    writeLines(c('stop("must not run")', hook), profile)
    before <- tools::md5sum(c(profile, lock))
    expect_error(renv3_snapshot(sb$project), "existing snapshot libraries")
    expect_identical(tools::md5sum(c(profile, lock)), before)
  }
  writeLines('# source("renv/activate.R")', profile)
  expect_identical(renv3_snapshot(sb$project, packages = "cli")$status, "complete")
})

test_that("a newer lock wins if it appears or changes while snapshot is staging", {
  sb <- .snapshot_fixture()
  path <- file.path(sb$project, "renv.lock")
  validate <- .snapshot_validate
  writer <- function(version) {
    lock <- list(R = list(Version = as.character(getRversion())),
                 Packages = list(other = list(Package = "other", Version = version,
                                               Source = "Repository", Repository = "CRAN")))
    renv::lockfile_write(lock, path)
  }
  local_mocked_bindings(.snapshot_validate = function(file, records) {
    result <- validate(file, records)
    writer("3.0.0")
    result
  })
  for (existing in c(FALSE, TRUE)) {
    if (existing) writer("1.0.0")
    result <- renv3_snapshot(sb$project, sb$library, packages = "cli")
    expect_identical(result$status, "failed")
    expect_match(result$snapshot_error, "changed during snapshot")
    expect_identical(renv::lockfile_read(path)$Packages$other$Version, "3.0.0")
    expect_false(dir.exists(paste0(path, ".renvvv-stage")))
    expect_length(list.files(sb$project, pattern = "incomplete"), 0L)
  }
})

test_that("snapshot reports the applied pin independently of publication errors", {
  sb <- .recovery_sandbox()
  old <- options(repos = c(CRAN = .empty_repo()))
  on.exit(options(old), add = TRUE)
  dir.create(file.path(sb$library, "demo"))
  writeLines(c("Package: demo", "Version: 2.0.0", "Repository: CRAN"),
             file.path(sb$library, "demo", "DESCRIPTION"))
  snapshot <- function(version) {
    result <- renv3_snapshot(sb$project, sb$library, "demo", pins = list(demo = list(version = version)))
    expect_identical(result$policy_sources$pins$demo$version, "argument")
    expect_identical(result$policy_sources$effective$pins$demo$version, version)
    result
  }
  rejected <- snapshot("1.2.0")
  expect_identical(rejected$policy_compliance, "violated")
  expect_identical(rejected$policy_failures$demo, rejected$omitted[["demo"]])
  expect_false(file.exists(rejected$lockfile))
  matched <- snapshot("2.0.0")
  expect_identical(matched$status, "complete")
  expect_identical(matched$policy_compliance, "compliant")
  expect_length(matched$policy_failures, 0L)
})
