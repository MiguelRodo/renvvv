test_that("offline status distinguishes exact versions, stale pins and failed loads", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  project <- sb$project
  library <- sb$library
  pkgs <- c("dcABefore", "dcZAfter", "dcProbe")
  utils::install.packages(pkgs, lib = library, repos = c(CRAN = fx$repo),
                          type = "source", quiet = TRUE)
  lock <- fx$cases$failures
  lock$Packages <- lock$Packages[c("dcABefore", "dcMissing", "dcZAfter")]
  lock$Packages$dcABefore <- list(Package = "dcABefore", Version = "1.0.0",
    Source = "GitHub", RemoteUsername = "example", RemoteRepo = "one",
    RemoteSha = strrep("a", 40))
  lock$Packages$dcProbe <- list(Package = "dcProbe", Version = "2.0.0",
                                Source = "Repository", Repository = "CRAN")
  lock$Packages$dcZAfter$Version <- "0.9.0"
  path <- file.path(project, "renv.lock")
  renv::lockfile_write(lock, path)
  cat("RemoteType: github\nRemoteUsername: example\nRemoteRepo: one\nRemoteSha: ",
      strrep("b", 40), "\n", file = file.path(library, "dcABefore", "DESCRIPTION"),
      sep = "", append = TRUE)
  cat("Imports: dcMissing\n", file = file.path(library, "dcProbe", "DESCRIPTION"), append = TRUE)
  writeLines(c("Package: project", "Version: 1.0.0", "Imports: dcABefore (>= 2.0.0)"),
             file.path(project, "DESCRIPTION"))
  writeLines("stop('never run startup')", file.path(project, ".Rprofile"))
  contents <- list.files(project, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  before <- tools::md5sum(contents)
  inspect <- function(load) {
    report <- renv3_status(project, library, check_load = load)
    expect_identical(report$comparison, "incomplete")
    stats::setNames(report$packages, vapply(report$packages, `[[`, "", "package"))
  }
  rows <- inspect(FALSE)
  expect_identical(rows$dcABefore$version_match, "match")
  expect_identical(rows$dcABefore$source_match, "different")
  other <- lock$Packages$dcABefore
  other$RemoteSha <- strrep("b", 40)
  other$RemoteRepo <- "other"
  expect_identical(.status_source(file.path(library, "dcABefore"), other, lock), "different")
  expect_identical(rows$dcABefore$stale$required, "2.0.0")
  expect_identical(rows$dcMissing$version_match, "missing")
  expect_identical(rows$dcZAfter$version_match, "newer")
  expect_identical(rows$dcProbe$version_match, "older")
  expect_identical(rows$dcProbe$requirements, "blocked")
  expect_identical(as.character(rows$dcProbe$blocked_by), "dcMissing")
  expect_identical(rows$dcZAfter$loadability, "not_checked")
  expect_identical(rows$dcZAfter$source_availability, "not_checked")
  for (status in c(0L, 3L)) {
    writeLines(sprintf('quit(save = "no", status = %d)', status),
               file.path(library, "dcABefore", "R", "dcABefore"))
    loaded <- inspect(TRUE)
    expect_identical(loaded$dcABefore$loadability, "failed")
    expect_identical(loaded$dcZAfter$loadability, "loadable")
  }
  # Require a runtime library that does not exist in this disposable build.
  writeLines('dyn.load("missing-dcZAfter-library")', file.path(library, "dcZAfter", "R", "dcZAfter"))
  expect_identical(inspect(TRUE)$dcZAfter$loadability, "failed")
  expect_identical(tools::md5sum(contents), before)
  expect_identical(list.files(project, all.files = TRUE, no.. = TRUE, full.names = TRUE), contents)
})

test_that("status reports an empty project and preserves caller settings", {
  sb <- .recovery_sandbox()
  old <- Sys.getenv("RENV_PROFILE", unset = NA)
  result <- renvvv_status(sb$project, sb$library, profile = "test")
  expect_identical(result$comparison, "no_lock")
  expect_length(result$packages, 0L)
  expect_identical(Sys.getenv("RENV_PROFILE", unset = NA), old)
})

test_that("status checks DESCRIPTION requirements independently of discovery", {
  sb <- .recovery_sandbox()
  lock <- list(R = list(Version = as.character(getRversion())), Packages = list())
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  desc <- file.path(sb$project, "DESCRIPTION")
  writeLines(c("Package: project", "Version: 1.0.0", "Depends: R (>= 99.0)"), desc)
  target <- renv::paths$library(project = sb$project)
  expect_identical(as.character(renv3_status(sb$project)$libraries), target)
  result <- renv3_status(sb$project)
  expect_identical(result$comparison, "incomplete")
  expect_match(result$issues[["R"]], "requires R >= 99.0", fixed = TRUE)
  expect_length(result$packages, 0L)
  renv::settings$ignored.packages("dcIgnored", project = sb$project)
  cat("Imports: dcIgnored\n", file = desc, append = TRUE)
  row <- renv3_status(sb$project, sb$library)$packages[[1L]]
  expect_identical(row$package, "dcIgnored")
  expect_identical(row$version_match, "missing")
})

test_that("status follows library order through transitive dependencies", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old_lib <- file.path(sb$root, "old_lib")
  dir.create(old_lib)
  new_lib <- sb$library
  utils::install.packages(c("dcDep", "dcRight"), lib = new_lib, repos = c(CRAN = fx$repo),
                          type = "source", quiet = TRUE)
  old <- file.path(fx$workspace, "repo/src/contrib/Archive/dcDep/dcDep_1.0.0.tar.gz")
  utils::install.packages(old, lib = old_lib, repos = NULL, type = "source", quiet = TRUE)
  renv::lockfile_write(fx$cases$right, file.path(sb$project, "renv.lock"))
  inspect <- function(libraries) {
    rows <- renv3_status(sb$project, libraries, check_load = TRUE)$packages
    stats::setNames(rows, vapply(rows, `[[`, "", "package"))
  }
  rows <- inspect(c(old_lib, new_lib))
  expect_identical(rows$dcDep$installed, "1.0.0")
  expect_identical(rows$dcRight$requirements, "blocked")
  expect_identical(rows$dcRight$loadability, "not_checked")
  expect_true(file.rename(file.path(new_lib, "dcRight"), file.path(old_lib, "dcRight")))
  rows <- inspect(c(new_lib, old_lib))
  expect_identical(rows$dcDep$installed, "2.0.0")
  expect_identical(rows$dcRight$requirements, "satisfied")
  expect_identical(rows$dcRight$loadability, "loadable")
  cat("Imports: dcMissing\n", file = file.path(new_lib, "dcDep", "DESCRIPTION"), append = TRUE)
  expect_identical(as.character(inspect(c(new_lib, old_lib))$dcRight$blocked_by), "dcMissing")
})

test_that("status distinguishes conflicting sources from missing evidence", {
  sb <- .recovery_sandbox()
  desc <- file.path(sb$library, "DESCRIPTION")
  rec <- list(Package = "fixture", Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  fields <- c("Package: fixture", "Version: 1.0.0")
  writeLines(fields, desc)
  expect_identical(.status_source(sb$library, rec, NULL), "unverified")
  writeLines(c(fields, "RemoteType: github", paste("RemoteSha:", strrep("b", 40))), desc)
  expect_identical(.status_source(sb$library, rec, NULL), "different")
  rec$Source <- "URL"
  rec$RemoteType <- "url"
  rec$RemoteUrl <- "https://example.invalid/one.tar.gz"
  writeLines(c(fields, "RemoteType: url", "RemoteUrl: https://example.invalid/two.tar.gz"), desc)
  expect_identical(.status_source(sb$library, rec, NULL), "different")
})

test_that("different spellings of equal versions have no upgrade direction", {
  expect_identical(.status_version("1.0-1", "1.0.1"), "equivalent")
  expect_identical(.status_version("1.0.1", "1.0-1"), "equivalent")
  expect_identical(.status_version("1.0", "1.0.0"), "equivalent")
  expect_identical(.status_version("1.0.0", "1.0"), "equivalent")
  expect_identical(.status_version("1.0", "bad"), "invalid")
  expect_identical(.status_version("bad", "bad"), "invalid")
  expect_identical(.status_version("1.0", NULL, pinned = TRUE), "invalid")
})

test_that("standalone locks do not imply a project import of renv", {
  sb <- .recovery_sandbox()
  renv::lockfile_write(list(Packages = list()), file.path(sb$project, "renv.lock"))
  result <- renv3_status(sb$project, sb$library)
  expect_identical(result$comparison, "unverified")
  expect_length(result$packages, 0L)
  writeLines("library(renv)", file.path(sb$project, "analysis.R"))
  result <- renv3_status(sb$project, sb$library)
  expect_identical(result$comparison, "incomplete")
  expect_identical(result$packages[[1L]]$package, "renv")
  expect_true(result$packages[[1L]]$discovered)
})

test_that("a warm library cannot hide a missing lockfile dependency", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  utils::install.packages(c("dcProbe", "dcProbeUser"), lib = sb$library,
                          repos = c(CRAN = fx$repo), type = "source", quiet = TRUE)
  lock <- fx$cases$policy
  lock$Packages <- lock$Packages["dcProbeUser"]
  lock$Packages$dcProbeUser$Requirements <- c("R", "stats", "dcProbe")
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  inspect <- function() {
    result <- renv3_status(sb$project, sb$library)
    expect_identical(result$comparison, "incomplete")
    expect_match(result$issues[["dcProbeUser"]], "for dcProbe$")
    Filter(function(row) row$package == "dcProbeUser", result$packages)[[1L]]
  }
  expect_identical(inspect()$requirements, "satisfied")
  lock$Packages$dcProbeUser$Requirements <- NULL
  for (field in c("Imports", "Depends", "LinkingTo")) {
    full <- lock
    full$Packages$dcProbeUser[[field]] <- "dcProbe (>= 1.0.0)"
    full$Packages$dcProbeUser$Suggests <- "dcOptional"
    renv::lockfile_write(full, file.path(sb$project, "renv.lock"))
    expect_identical(inspect()$requirements, "satisfied")
  }
  full$Packages$dcProbeUser$Requirements <- "dcProbe"
  full$Packages$dcProbeUser$Imports <- "broken (>= )"
  renv::lockfile_write(full, file.path(sb$project, "renv.lock"))
  result <- renv3_status(sb$project, sb$library)
  expect_match(result$issues[["dcProbeUser"]], "invalid lockfile dependency.*for dcProbe$")
  check_bounds <- function(version, imports, depends = "R (>= 3.0)") {
    bounded <- fx$cases$policy
    bounded$Packages <- bounded$Packages[c("dcProbe", "dcProbeUser")]
    bounded$Packages$dcProbe$Version <- version
    bounded$Packages$dcProbeUser$Imports <- imports
    bounded$Packages$dcProbeUser$Depends <- depends
    renv::lockfile_write(bounded, file.path(sb$project, "renv.lock"))
    renv3_status(sb$project, sb$library)
  }
  valid <- check_bounds("1.0.0", "dcProbe (== 1.0)")
  expect_identical(valid$comparison, "unverified")
  expect_length(valid$issues, 0L)
  both <- check_bounds("1.0.0", "dcProbe (>= 2.0.0)")
  expect_identical(both$comparison, "incomplete")
  expect_match(both$issues[["dcProbeUser"]], "requires dcProbe >= 2.0.0 (locked 1.0.0)", fixed = TRUE)
  expect_match(both$issues[["dcProbeUser"]], "installed 1.0.0", fixed = TRUE)
  installed <- check_bounds("2.0.0", "dcProbe (>= 2.0.0)")$issues[["dcProbeUser"]]
  expect_match(installed, "installed 1.0.0", fixed = TRUE)
  expect_false(grepl("locked", installed))
  locked <- check_bounds("2.0.0", "dcProbe (< 2.0.0)")$issues[["dcProbeUser"]]
  expect_match(locked, "locked 2.0.0", fixed = TRUE)
  expect_false(grepl("installed", locked))
  runtime <- check_bounds("1.0.0", "stats (>= 99.0)", "R (>= 99.0)")$issues[["dcProbeUser"]]
  expect_match(runtime, "requires R >= 99.0 (installed", fixed = TRUE)
  expect_match(runtime, "requires R >= 99.0 (locked", fixed = TRUE)
  expect_match(runtime, "requires stats >= 99.0 (installed", fixed = TRUE)
  renv::lockfile_write(full, file.path(sb$project, "renv.lock"))
  expect_true(file.rename(file.path(sb$library, "dcProbe"), file.path(sb$root, "dcProbe")))
  expect_identical(inspect()$requirements, "blocked")
})

test_that("status normalizes custom repository URLs and checks the type of Git pins", {
  sb <- .recovery_sandbox()
  desc <- file.path(sb$library, "DESCRIPTION")
  built <- paste(paste("R", getRversion()), R.version$platform, "today", .Platform$OS.type, sep = "; ")
  fields <- c("Package: fixture", "Version: 1.0.0", paste("Built:", built))
  rec <- list(Package = "fixture", Version = "1.0.0", Source = "Repository", Repository = "Team")
  url <- "https://example.invalid/team"
  for (lock_url in c(url, paste0(url, "/"))) {
    lock <- list(R = list(Repositories = list(Team = lock_url)))
    writeLines(c(fields, paste("RemoteRepos:", url)), desc)
    expect_identical(.status_source(sb$library, rec, lock), "match")
  }
  writeLines(c(fields, "Repository: Team"), desc)
  expect_identical(.status_source(sb$library, rec, lock), "unverified")
  writeLines(c(fields, "Repository: https://example.invalid/other"), desc)
  expect_identical(.status_source(sb$library, rec, lock), "different")
  writeLines(c(fields, paste("Repository:", url)), desc)
  expect_identical(.status_source(sb$library, rec, lock), "match")
  git <- list(Package = "fixture", Version = "1.0.0", Source = "GitHub",
              RemoteUsername = "org", RemoteRepo = "fixture", RemoteSha = strrep("a", 40))
  writeLines(fields, desc)
  expect_identical(.status_source(sb$library, git, NULL), "unverified")
  writeLines(c(fields, "RemoteType: url", "RemoteUrl: https://example.invalid/fixture.tar.gz"), desc)
  expect_identical(.status_source(sb$library, git, NULL), "different")
  cat("RemoteUsername: org\nRemoteRepo: fixture\nRemoteSha: ", git$RemoteSha, "\n",
      file = desc, append = TRUE, sep = "")
  expect_identical(.status_source(sb$library, git, NULL), "different")
  pinned <- c(fields, "RemoteUsername: org", "RemoteRepo: fixture", paste("RemoteSha:", git$RemoteSha))
  writeLines(c(pinned, "RemoteType: gitlab"), desc)
  expect_identical(.status_source(sb$library, git, NULL), "different")
  writeLines(c(pinned, "RemoteType: github"), desc)
  expect_identical(.status_source(sb$library, git, NULL), "match")
  cat("RemoteSubdir: subpkg\n", file = desc, append = TRUE)
  expect_identical(.status_source(sb$library, git, NULL), "different")
})

test_that("a leftover DESCRIPTION does not satisfy installed dependencies", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  utils::install.packages(c("dcProbe", "dcProbeUser"), lib = sb$library,
                          repos = c(CRAN = fx$repo), type = "source", quiet = TRUE)
  lock <- fx$cases$policy
  lock$Packages <- lock$Packages[c("dcProbe", "dcProbeUser")]
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  expect_true(file.remove(file.path(sb$library, "dcProbe", "Meta", "package.rds")))
  report <- renv3_status(sb$project, sb$library, check_load = TRUE)
  rows <- stats::setNames(report$packages, vapply(report$packages, `[[`, "", "package"))
  expect_identical(rows$dcProbe$version_match, "missing")
  expect_identical(rows$dcProbeUser$requirements, "blocked")
  expect_identical(as.character(rows$dcProbeUser$blocked_by), "dcProbe")
  expect_identical(rows$dcProbeUser$loadability, "not_checked")
})

test_that("status distinguishes conflicting binary provenance from missing evidence", {
  sb <- .recovery_sandbox()
  url <- paste0("https://github.com/example/builds/releases/download/",
                "fixture-1.0.0/fixture_1.0.0-target.tar.gz")
  rec <- list(Package = "fixture", Version = "1.0.0", Source = "URL", RemoteType = "url",
              RemoteUrl = url, RemotePkgRef = paste0("url::", url),
              "X-Binary-Source" = "CRAN", "X-Binary-Revision" = "1.0.0",
              "X-Binary-Source-SHA256" = strrep("a", 64))
  desc <- rec
  desc$Built <- paste(paste("R", getRversion()), R.version$platform, "today", .Platform$OS.type, sep = "; ")
  inspect <- function(installed, pin = rec) {
    write.dcf(as.data.frame(installed, check.names = FALSE), file.path(sb$library, "DESCRIPTION"))
    .status_source(sb$library, pin, NULL)
  }
  expect_identical(inspect(desc), "match")
  for (key in c("X-Binary-Source", "X-Binary-Revision", "X-Binary-Source-SHA256", "RemotePkgRef")) {
    other <- desc
    other[[key]] <- "other"
    expect_identical(inspect(other), "different", info = key)
    other[[key]] <- NULL
    expect_identical(inspect(other), "unverified", info = key)
    expect_identical(inspect(desc, rec[names(rec) != key]), "unverified", info = key)
  }
})

test_that("status checks Bioconductor revisions on ordinary release branches", {
  sb <- .recovery_sandbox()
  lock <- list(Bioconductor = list(Version = "3.20"))
  rec <- list(Package = "abc", Version = "1.0", Source = "Bioconductor",
              git_branch = "RELEASE_3_20", git_last_commit = "43c716a")
  built <- paste(paste("R", getRversion()), R.version$platform, "today", .Platform$OS.type, sep = "; ")
  inspect <- function(commit, repository = "Bioconductor 3.20") {
    writeLines(c("Package: abc", "Version: 1.0", paste("Built:", built),
                 paste("Repository:", repository), "git_branch: RELEASE_3_20",
                 if (!is.null(commit)) paste("git_last_commit:", commit)),
               file.path(sb$library, "DESCRIPTION"))
    .status_source(sb$library, rec, lock)
  }
  full <- paste0("43c716a", strrep("b", 33))
  expect_identical(inspect("abcdef0"), "different")
  expect_identical(inspect(full), "match")
  expect_identical(inspect(NULL), "unverified")
  expect_identical(inspect(NULL, "Bioconductor 3.19"), "different")
  expect_identical(inspect("43c"), "unverified")
  rec$git_last_commit <- full
  expect_identical(inspect("43c716a"), "match")
  rec$git_branch <- "RELEASE_3_19"
  expect_identical(inspect(full), "different")
})

test_that("status uses the locked Bioconductor mirror for origin and revision checks", {
  sb <- .recovery_sandbox()
  mirror <- "https://mirror.invalid/packages/3.20/bioc"
  lock <- list(R = list(Repositories = list(BioCsoft = mirror)), Bioconductor = list(Version = "3.20"))
  rec <- list(Package = "abc", Version = "1.0", Source = "Bioconductor", Repository = "BioCsoft",
              git_last_commit = "43c716a")
  built <- paste(paste("R", getRversion()), R.version$platform, "today", .Platform$OS.type, sep = "; ")
  writeLines(c("Package: abc", "Version: 1.0", paste("Built:", built),
               "Repository: Bioconductor 3.20", "git_branch: RELEASE_3_20",
               "git_last_commit: 43c716a", paste("RemoteRepos:", mirror)),
             file.path(sb$library, "DESCRIPTION"))
  expect_identical(.status_source(sb$library, rec, lock), "match")
  rec$Source <- "Repository"
  rec$git_last_commit <- "abcdef0"
  expect_identical(.status_source(sb$library, rec, lock), "different")
})

test_that("a standalone snapshot distinguishes the current library from a restore target", {
  sb <- .recovery_sandbox()
  old <- .libPaths()
  on.exit(.libPaths(old), add = TRUE)
  sb$library <- file.path(sb$project, "ordinary")
  stopifnot(dir.create(sb$library), file.copy(find.package("cli"), sb$library, recursive = TRUE))
  template <- file.path(sb$library, "template.R")
  writeLines("library(", template)
  .libPaths(c(sb$library, old))
  writeLines("library(cli)", file.path(sb$project, "analysis.R"))
  snap <- renv3_snapshot(sb$project)
  expect_identical(snap$status, "complete")
  lock <- tools::md5sum(snap$lockfile)
  status <- renv3_status(sb$project)
  row <- status$packages[[match("cli", vapply(status$packages, `[[`, "", "package"))]]
  expect_identical(status$library_context, "standalone_lock")
  expect_identical(as.character(status$libraries), status$restore_target)
  expect_identical(row$version_match, "missing")
  expect_identical(row$ambient$version, snap$packages$cli$Version)
  expect_identical(row$ambient$library, .libPaths()[1L])
  expect_identical(renv3_status(sb$project, sb$library)$library_context, "explicit")
  unlink(template)
  expect_identical(renv3_status(sb$project, profile = "work")$library_context, "project")
  expect_identical(tools::md5sum(snap$lockfile), lock)
  expect_false(dir.exists(status$restore_target))
  dir.create(status$restore_target, recursive = TRUE)
  managed <- renv3_status(sb$project)
  expect_identical(managed$library_context, "project")
  expect_null(managed$packages[[1L]]$ambient)
  expect_identical(managed$comparison, "incomplete")
})
