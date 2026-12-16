test_that("an incompatible client cannot replace a source version pin during retrieval or retry", {
  skip_on_cran()
  skip_if_not(.source_can_retrieve())
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  for (excluded in c(TRUE, FALSE)) {
    library <- tempfile(tmpdir = sb$root)
    args <- list(project = sb$project, library = library, type = "source",
                 repos = c(CRAN = fx$repo), exclude = if (excluded) "dcDep")
    refs <- c("dcRight", "dcDep@1.0.0", "dcZAfter", if (!excluded) "dcMissing")
    result <- suppressMessages(renv3_install(refs, args_install = args, details = TRUE))
    expect_identical(result$status, "partial")
    expect_gt(result$attempts, 1L)
    expect_false(dir.exists(file.path(library, "dcRight")))
    expect_identical(.recovery_run_fixture(library, "dcZAfter"), "1.0.0")
    if (excluded) {
      expect_identical(result$packages[[2L]]$outcome, "skipped")
      expect_false(dir.exists(file.path(library, "dcDep")))
    } else {
      expect_identical(.recovery_run_fixture(library, "dcDep"), "1.0.0")
    }
    expect_false("2.0.0" %in% renv3_cache_list("dcDep")$version)
  }
})

test_that("a Git dependency archive must match the resolved version", {
  skip_on_cran()
  skip_if_not(.source_can_retrieve())
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  sha <- strrep("a", 40L)
  pin <- list(Package = "dcProbe", Version = "1.1.0", Source = "GitHub", RemoteType = "github",
              RemoteHost = "api.github.com", RemoteUsername = "team", RemoteRepo = "tools",
              RemoteRef = "v1", RemoteSha = sha)
  repo <- c(CRAN = fx$repo)
  old <- options(repos = repo, renv.config.repos.override = repo, pkgType = "source",
                 renv.download.override = function(url, destfile, ...) {
    if (startsWith(url, paste0(fx$repo, "/"))) return(utils::download.file(url, destfile, ...))
    if (url != paste0("https://api.github.com/repos/team/tools/tarball/", sha)) stop("Unavailable")
    file.copy(file.path(fx$workspace, "repo", "src", "contrib", "dcProbe_1.0.0.tar.gz"), destfile)
  })
  on.exit(options(old), add = TRUE)
  args <- list(project = sb$project, library = sb$library, packages = "dcProbeUser")
  expect_error(.source_requests(args, sb$root, repo, list(dcProbe = pin)), "version mismatch for dcProbe")
})

test_that("a repository-qualified dependency rejects another repository's namesake", {
  skip_on_cran()
  skip_if_not(.source_can_retrieve())
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  args <- list(project = sb$project, library = sb$library, type = "source",
               repos = c(CRAN = fx$repo), exclude = "dcProbe")
  result <- suppressMessages(renv3_install(c("internal::dcProbe", "dcProbeUser", "dcZAfter"),
                                           args_install = args, details = TRUE))
  expect_identical(result$status, "partial")
  expect_false(any(dir.exists(file.path(sb$library, c("dcProbe", "dcProbeUser")))))
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")
})

test_that("warm dependencies cannot bypass source pins or block independent roots", {
  skip_on_cran()
  skip_if_not(.source_can_retrieve())
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  run <- function(refs, exclude = NULL) {
    args <- list(project = sb$project, library = sb$library, type = "source",
                 repos = c(CRAN = fx$repo), exclude = exclude)
    suppressMessages(renv3_install(refs, args_install = args, details = TRUE))
  }
  expect_identical(run(c("dcProbe", "dcDep"))$status, "complete")
  paths <- file.path(sb$library, c("dcProbe", "dcDep"), "DESCRIPTION")
  before <- tools::md5sum(paths)
  result <- run(c("internal::dcProbe@1.0.0", "dcProbeUser", "dcDep@1.0.0", "dcRight", "dcZAfter"),
                exclude = c("dcProbe", "dcDep"))
  expect_identical(result$status, "partial")
  expect_false(any(dir.exists(file.path(sb$library, c("dcProbeUser", "dcRight")))))
  expect_identical(tools::md5sum(paths), before)
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")

  expect_identical(run(c("cran::dcProbe", "dcProbeUser"), "dcProbe")$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcProbeUser"), "1.0.0")
  rejected <- run(c("internal::dcProbe@1.0.0", "dcProbeUser@1.0.0"), "dcProbe")
  expect_identical(rejected$status, "failed")
  expect_identical(rejected$packages[[2L]]$outcome, "failed_retained")
  expect_identical(rejected$packages[[2L]]$reason, rejected$attempt_log[[2L]]$error$message)
})

test_that("warm transitive dependencies respect the requested repository", {
  skip_on_cran()
  skip_if_not(.source_can_retrieve())
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  args <- list(project = sb$project, library = sb$library, type = "source", repos = c(CRAN = fx$repo))
  installed <- renv3_install(c("dcLeft", "dcDep@1.0.0"), args_install = args, details = TRUE)
  expect_identical(installed$status, "complete")
  args$exclude <- "dcDep"
  result <- suppressMessages(renv3_install(c("internal::dcDep@1.0.0", "dcLeftUser"),
                                           args_install = args, details = TRUE))
  expect_identical(result$status, "failed")
  expect_false(dir.exists(file.path(sb$library, "dcLeftUser")))
  expect_identical(.recovery_run_fixture(sb$library, "dcLeft"), "1.0.0")
})

test_that("retrieved dependency pins are checked in the target after installation", {
  sb <- .recovery_sandbox()
  repo <- c(CRAN = "https://example.invalid")
  old <- options(renvvv.provider.type = "source", repos = repo)
  on.exit(options(old), add = TRUE)
  pin <- list(Package = "dcProbe", Version = "1.0", Source = "Repository")
  local_mocked_bindings(.source_can_retrieve = function() TRUE, .source_requests = function(...) {
    list(records = "client", dependencies = list(dcProbe = pin))
  })
  failure <- NULL
  local_mocked_bindings(install = function(...) {
    if (!is.null(failure)) stop(failure)
    TRUE
  }, .package = "renv")
  args <- list(packages = "client", library = sb$library)
  dir.create(file.path(sb$library, "dcProbe"), recursive = TRUE)
  path <- file.path(sb$library, "dcProbe", "DESCRIPTION")
  writeLines(c("Package: dcProbe", "Version: 1.0"), path)
  expect_error(.install_request(args), "Cannot verify installed source origin for dcProbe")
  for (failure in c("permission denied", "installer output error")) {
    error <- tryCatch(.install_request(args), error = identity)
    expect_true(attr(error, "renvvv.resolution_failed"))
    expect_true(attr(error, "renvvv.install_attempted"))
    expect_match(.condition_message(error), failure)
  }
  cat("RemoteRepos:", repo, "\n", file = path, append = TRUE)
  expect_error(.install_request(args), "installer output error")
  failure <- NULL
  expect_true(.install_request(args))
})

test_that("later source retries repair only the clients of the repaired pin", {
  sb <- .recovery_sandbox()
  repo <- c(CRAN = "https://example.invalid")
  old <- options(renvvv.provider.type = "source", repos = repo)
  on.exit(options(old), add = TRUE)
  put <- function(pkg, imports = NULL, verified = FALSE) {
    dir <- file.path(sb$library, pkg)
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    writeLines(c(paste("Package:", pkg), "Version: 1.0",
                 if (length(imports)) paste("Imports:", imports),
                 if (verified) paste("RemoteRepos:", repo)), file.path(dir, "DESCRIPTION"))
  }
  put("first")
  put("second")
  put("warm", "second")
  put("retained", "first")
  pin <- list(Version = "1.0", Source = "Repository")
  local_mocked_bindings(.source_can_retrieve = function() TRUE, .source_requests = function(args, ...) {
    deps <- list(first = pin)
    if (length(args$packages) > 1L) deps$second <- pin
    list(records = args$packages, dependencies = deps)
  })
  local_mocked_bindings(install = function(packages, ...) {
    if (length(packages) > 1L) {
      put("client", "first")
      put("other", "warm")
      stop("build failed")
    }
    if (identical(packages, "repair")) {
      put("first", verified = TRUE)
      put("repair", "first")
    }
  }, .package = "renv")
  refs <- c("client", "other", "retained", "repair")
  report <- .provision_begin("install", refs, library = sb$library, fallback = sb$library,
                             use_pak = FALSE)
  suppressMessages(.renv_install_robust_impl(refs, FALSE, list(library = sb$library), report))
  result <- .provision_result(report)
  expect_identical(result$attempts, 3L)
  expect_match(result$attempt_log[[1L]]$error$message, "build failed")
  expect_identical(result$packages[[1L]]$outcome, "installed")
  expect_identical(result$packages[[2L]]$outcome, "failed")
  expect_match(result$packages[[2L]]$reason, "second")
  expect_identical(result$packages[[3L]]$outcome, "already_satisfied")
  expect_identical(result$packages[[4L]]$outcome, "installed")
})

test_that("source pins follow selected root fields and only strong dependencies below them", {
  lib <- tempfile()
  on.exit(unlink(lib, recursive = TRUE), add = TRUE)
  dir.create(file.path(lib, "client"), recursive = TRUE)
  dir.create(file.path(lib, "helper"))
  writeLines(c("Imports: dep", "Suggests: helper", "Enhances: extra"),
             file.path(lib, "client", "DESCRIPTION"))
  writeLines(c("Imports: indirect", "Suggests: ignored"), file.path(lib, "helper", "DESCRIPTION"))
  deps <- function(value) {
    fields <- .source_dependency_fields(list(dependencies = value, project = lib))
    .recovery_dependents_of(lib, "client", include_missing = TRUE, fields = fields)
  }
  old <- options(renv.settings.package.dependency.fields = "Suggests")
  on.exit(options(old), add = TRUE)
  expect_setequal(deps(NULL), c("helper", "indirect"))
  expect_identical(deps(NA), "dep")
  expect_setequal(deps(TRUE), c("dep", "helper", "indirect"))
  expect_setequal(deps("most"), deps(TRUE))
  expect_setequal(deps("all"), c("dep", "helper", "indirect", "extra"))
  expect_setequal(deps(c("strong", "Enhances")), c("dep", "extra"))
  expect_length(.source_dependency_fields(list(dependencies = FALSE)), 0L)

  other <- file.path(lib, "other")
  dir.create(file.path(other, "helper"), recursive = TRUE)
  writeLines("Imports: shadow", file.path(other, "helper", "DESCRIPTION"))
  walk <- function(paths) .recovery_dependents_of(paths, "client", TRUE, "Suggests")
  expect_setequal(walk(c(lib, other)), c("helper", "indirect"))
  expect_setequal(walk(c(other, lib)), c("helper", "shadow"))
})

test_that("verified installs ignore Remotes outside the selected dependency fields", {
  skip_on_cran()
  skip_if_not(.source_can_retrieve())
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  old <- options(renv.config.install.remotes = TRUE)
  on.exit(options(old), add = TRUE)
  args <- list(project = sb$project, library = sb$library, type = "source",
               repos = c(CRAN = fx$repo), dependencies = "strong")
  result <- renv3_install("dcSuggests", args_install = args, details = TRUE)
  expect_true(getOption("renv.config.install.remotes"))
  expect_identical(result$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcSuggests"), "1.0.0")
  expect_false(dir.exists(file.path(sb$library, "dcProbe")))
  expect_equal(nrow(renv3_cache_list("dcProbe")), 0L)
})
