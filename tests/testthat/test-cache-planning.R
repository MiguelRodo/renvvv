test_that("discovery searches both cache roots once and keeps repository precedence", {
  sb <- .recovery_sandbox()
  Sys.setenv(RENV_PATHS_CACHE = paste(sb$cache, file.path(sb$root, "other"),
                                      sep = .Platform$path.sep))
  repos <- c(first = "https://first.invalid", second = "https://second.invalid",
             third = "https://third.invalid")
  record <- list(Package = "dcPlan", Version = "1.0", Source = "Repository",
                 Repository = "second", Hash = strrep("a", 32))
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = as.list(repos)),
               Packages = list(dcPlan = record))
  plan <- function() .policy_plan(lock, sb$library, "exact", FALSE, character(), sb$root)
  roots <- renv::paths$cache()
  expect_length(roots, 2L)
  write_entry <- function(path, repo, imports = "stats") {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
    writeLines(c("Package: dcPlan", "Version: 1.0", paste("RemoteRepos:", repo),
                 paste("Imports:", imports),
                 sprintf("Built: R %s; %s; today; %s", getRversion(), R.version$platform,
                         .Platform$OS.type)), file.path(path, "DESCRIPTION"))
  }
  paths <- file.path(roots, "dcPlan", "1.0", c(strrep("b", 32), record$Hash), "dcPlan")
  write_entry(paths[1L], repos[["second"]])
  expect_equal(plan()$acquisition[["dcPlan"]], "source")
  write_entry(paths[2L], repos[["second"]], "dcMissing")
  expect_equal(plan()$acquisition[["dcPlan"]], "source")
  write_entry(paths[2L], repos[["second"]])
  selected <- plan()
  expect_equal(selected$reuse[["dcPlan"]], paths[2L])

  target <- file.path(sb$library, "dcPlan")
  dir.create(target)
  description <- file.path(paths[1L], "DESCRIPTION")
  for (bad in list(NULL, character(), "malformed DCF", "Package: dcPlan")) {
    if (is.null(bad)) unlink(description) else writeLines(bad, description)
    if (!is.null(bad)) writeLines(bad, file.path(target, "DESCRIPTION"))
    expect_equal(plan()$reuse[["dcPlan"]], paths[2L])
    found <- .scan_cached("dcPlan", sb$library, repos, NULL, function(version) TRUE)
    expect_equal(found$repo, "second")
  }
  write_entry(paths[1L], repos[["second"]])

  unlink(target, recursive = TRUE)
  # A changed entry must be rejected even with a plan that previously selected it.
  write_entry(paths[2L], repos[["third"]])
  testthat::local_mocked_bindings(
    .recovery_loadable = function(...) stop("unexpected load of a changed origin")
  )
  run <- .recovery_run(lock, sb$library, project = sb$project, plan = selected)
  expect_false(dir.exists(file.path(sb$library, "dcPlan")))
  expect_identical(run$states[["dcPlan"]], "missing")
  expect_equal(plan()$acquisition[["dcPlan"]], "source")

  write_entry(file.path(sb$library, "dcPlan"), repos[["third"]])
  scans <- 0L
  scan <- .recovery_cache_candidates
  testthat::local_mocked_bindings(.recovery_cache_candidates = function(record) {
    scans <<- scans + 1L
    scan(record)
  })
  found <- .scan_cached("dcPlan", sb$library, repos, NULL, function(version) TRUE)
  expect_equal(found$repo, "second")
  expect_equal(scans, 1L)

  write_entry(paths[2L], repos[["second"]])
  scans <- 0L
  testthat::local_mocked_bindings(.recovery_run = function(..., plan) {
    expect_equal(plan$reuse[["dcPlan"]], paths[2L])
    list(states = c(dcPlan = "exact"))
  })
  .policy_run(lock, sb$library, sb$project, "exact_or_newer", TRUE, NULL, backend = "pak")
  expect_equal(scans, 1L)
})
