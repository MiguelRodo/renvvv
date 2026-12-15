test_that("exact bundled recommended packages resolve in the project library offline", {
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  bundle <- file.path(.Library, "foreign")
  skip_if_not(file.exists(file.path(bundle, "DESCRIPTION")))
  d <- read.dcf(file.path(bundle, "DESCRIPTION"))[1L, ]
  skip_if_not(identical(unname(d["Repository"]), "CRAN"))
  repo <- "https://cloud.r-project.org"
  rec <- list(Package = "foreign", Version = unname(d["Version"]),
              Source = "Repository", Repository = "CRAN")
  expect_true(.policy_origin(d, rec, repo, NULL, bundle))
  expect_false(.policy_origin(d, rec, repo, NULL, sb$library))
  expect_false(.policy_origin(d, rec, "https://other.example.org", NULL, bundle))
  wrong <- rec
  wrong$Version <- "0.0.1"
  expect_false(.policy_origin(d, wrong, repo, NULL, bundle))
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = repo)),
               Packages = list(foreign = rec))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  old <- options(renvvv.providers = function() stop("unexpected download"),
                 renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL)
  on.exit(options(old), add = TRUE)
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(...) stop("unexpected bootstrap")
  )
  automatic <- renv3_restore_exact(sb$project, sb$library)
  expect_identical(automatic$status, "complete")
  expect_identical(automatic$packages[[1L]]$acquisition, "installed")
  previous <- options(renv.config.cache.symlinks = FALSE)
  on.exit(options(previous), add = TRUE)
  target <- file.path(sb$root, "private")
  offline <- renv3_restore_exact(sb$project, target, prefer_binaries = FALSE)
  expect_identical(offline$status, "complete")
  expect_identical(offline$attempts, 0L)
  expect_identical(offline$packages[[1L]]$usability$loadability, "loadable")
  expect_identical(normalizePath(file.path(target, "foreign")), normalizePath(bundle))
  for (policy in c("exact", "exact_or_newer")) {
    result <- renvvv_restore(args_restore = list(lockfile = path, library = sb$library,
                                                project = sb$project),
                             backend = "native", binary_policy = policy, details = TRUE)
    row <- result$packages[[1L]]
    expect_identical(row$acquisition, "installed")
    expect_identical(row$actual_version, rec$Version)
    expect_identical(row$usability$loadability, "loadable")
    expect_identical(normalizePath(file.path(sb$library, "foreign")), normalizePath(bundle))
  }
  expect_identical(tools::md5sum(path), before)
})
