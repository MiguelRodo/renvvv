test_that("ordinary prewarming tries exact before a newer binary or cached copy", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  f <- .release_fixture(sb$root)
  repo <- file.path(sb$root, "repo")
  contrib <- file.path(repo, "src", "contrib")
  dir.create(contrib, recursive = TRUE)
  file.copy(f$archive, file.path(contrib, "catalogueDemo_1.0.0.tar.gz"))
  tools::write_PACKAGES(contrib, type = "source", fields = "Built")
  rec <- list(Package = "catalogueDemo", Version = "0.9.0", Source = "Repository",
              Repository = "CRAN", Requirements = "R")
  lock <- list(R = list(Version = as.character(getRversion()),
                        Repositories = list(CRAN = .recovery_file_url(repo))),
               Packages = list(catalogueDemo = rec))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  previous <- Sys.getenv("RENVVV_PREWARM_RELAXED", unset = NA_character_)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENVVV_PREWARM_RELAXED") else
    Sys.setenv(RENVVV_PREWARM_RELAXED = previous), add = TRUE)

  Sys.setenv(RENVVV_PREWARM_RELAXED = "false")
  strict <- suppressWarnings(renv3_prewarm(path, backend = "native", project = sb$project))
  expect_identical(strict$packages[[1L]]$state, "missing")
  Sys.unsetenv("RENVVV_PREWARM_RELAXED")
  warm <- suppressWarnings(renvvv_prewarm(path, backend = "native", project = sb$project))
  expect_identical(warm$status, "partial")
  expect_identical(warm$packages[[1L]]$first_state, "missing")
  expect_identical(warm$packages[[1L]]$state, "substituted@1.0.0")
  expect_identical(warm$packages[[1L]]$acquisition, "binary")
  expect_true("catalogueDemo@1.0.0" %in% warm$additional_records)
  again <- suppressWarnings(renv3_prewarm(path, backend = "native", project = sb$project,
                                          prefer_binaries = FALSE))
  expect_identical(again$packages[[1L]]$acquisition, "cache")
  expect_identical(again$packages[[1L]]$actual_version, "1.0.0")
  # Mixed records use the native exact policy. A short Git pin must not
  # silently become a repository request, and neither record can downgrade.
  lock$Packages$remoteOnly <- list(Package = "remoteOnly", Version = "1.0.0",
                                    Source = "GitHub", RemoteSha = "abc")
  lock$Packages$catalogueDemo$Version <- "1.1.0"
  mixed <- suppressWarnings(renv3_prewarm(lock, backend = "native", project = sb$project))
  expect_identical(mixed$strategy, "staged")
  expect_identical(vapply(mixed$packages, `[[`, "", "state"), c("missing", "missing"))
  expect_identical(mixed$status, "failed")
  expect_identical(tools::md5sum(path), before)
  expect_identical(list.files(sb$library), character())
})

test_that("only missing packages are eligible, the first pass keeps its backend and evidence", {
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  records <- lapply(stats::setNames(c("ready", "gap"), c("ready", "gap")), function(pkg) {
    list(Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN")
  })
  lock <- list(R = list(Repositories = list(CRAN = .recovery_file_url(sb$root))), Packages = records)
  previous <- getOption("renvvv.warm_missing")
  testthat::local_mocked_bindings(
    .backend_delegate = function(...) NULL,
    .backend_pak_problem = function(...) NULL,
    .backend_opted_out = function() FALSE,
    .recovery_run = function(lock, mode, backend, split_depth, ...) {
      expect_identical(mode, "prewarm")
      expect_identical(backend, "pak")
      expect_identical(split_depth, 2L)
      list(states = c(ready = "exact", gap = "missing"), variants = "ready@1.0")
    },
    .policy_run = function(lock, library, project, binary_policy, prefer_binaries, report,
                           skip, split_depth) {
      expect_identical(getOption("renvvv.warm_missing"), "gap")
      expect_identical(skip, "ready")
      expect_identical(binary_policy, "exact_or_newer")
      expect_identical(split_depth, 2L)
      expect_false(getOption("renv.config.pak.enabled"))
      list(states = c(ready = "missing", gap = "substituted@1.1"),
           acquisition = c(gap = "binary"), origin = c(gap = lock$R$Repositories$CRAN),
           variants = "gap@1.1")
    }
  )
  old <- options(renv.config.pak.enabled = TRUE)
  on.exit(options(old), add = TRUE)
  run <- renv3_prewarm(lock, project = sb$project, split_depth = 2L, relaxed = TRUE)
  expect_identical(run$selected_backend, "pak")
  expect_identical(run$packages[[1L]]$state, "exact")
  expect_identical(run$packages[[2L]]$first_state, "missing")
  expect_identical(run$packages[[2L]]$state, "substituted@1.1")
  expect_identical(getOption("renvvv.warm_missing"), previous)
  expect_true(getOption("renv.config.pak.enabled"))
  expect_error(renv3_prewarm(lock, relaxed = NA), "relaxed")
})
