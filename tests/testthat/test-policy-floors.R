test_that("offline repair follows shared, nested and newly discovered minima in either order", {
  sb <- .recovery_sandbox()
  repo <- .recovery_file_url(sb$root)
  lock <- list(R = list(Repositories = list(CRAN = repo)))
  add <- function(pkg, version, imports = NULL) {
    path <- if (version == "1.0") file.path(sb$library, pkg) else
      file.path(renv::paths$cache(), pkg, version, strrep("a", 32), pkg)
    dir.create(path, recursive = TRUE)
    writeLines(c(paste("Package:", pkg), paste("Version:", version), paste("RemoteRepos:", repo),
                 paste("Built:", paste(paste("R", getRversion()), R.version$platform,
                                       "today", .Platform$OS.type, sep = "; ")),
                 if (!is.null(imports)) paste("Imports:", imports)),
               file.path(path, "DESCRIPTION"))
  }
  add("dcDep", "1.0")
  add("dcDep", "2.0")
  add("dcDep", "3.0")
  add("dcLower", "2.0", "dcDep (>= 2.0.0)")
  add("dcHigher", "2.0", "dcDep (> 2.0)")
  add("dcMid", "1.0")
  add("dcMid", "2.0", "dcDep (>= 2.0)")
  add("dcTop", "2.0", "dcMid (>= 2.0)")
  probes <- 0L
  testthat::local_mocked_bindings(available.packages = function(...) {
    probes <<- probes + 1L
    stop("offline")
  }, .package = "utils")
  records <- function(pkgs) stats::setNames(lapply(pkgs, function(pkg) {
    list(Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN")
  }), pkgs)
  plan <- function(pkgs) {
    lock$Packages <- records(pkgs)
    .policy_plan(lock, sb$library, "exact_or_newer", FALSE, character(), sb$root)
  }
  for (reverse in c(FALSE, TRUE)) {
    order_pkgs <- if (reverse) rev else identity
    clients <- order_pkgs(c("dcHigher", "dcLower"))
    shared <- plan(c("dcDep", clients))
    expect_identical(shared$records$dcDep$Version, "3.0")
    expect_true(all(shared$acquisition == "cache"))
    expect_setequal(names(shared$upgrades$dcDep$requests), clients)
    lock$Packages <- records("dcDep")
    scan <- .restore_scan(sb$project, lock, sb$library, remotes = list(),
                          discovered = list(deps = data.frame(Package = clients, Require = "")))
    expect_identical(scan$upgrades$dcDep$operator, ">")
    expect_setequal(names(scan$upgrades$dcDep$requests), clients)
    added <- plan(order_pkgs(c("dcLower", "dcDep")))
    expect_identical(added$records$dcDep$Version, "2.0")
    expect_true(all(added$acquisition == "cache"))
    nested <- plan(order_pkgs(c("dcDep", "dcMid", "dcTop")))
    expect_setequal(names(nested$upgrades), c("dcDep", "dcMid"))
    expect_true(all(nested$acquisition == "cache"))
    expect_identical(nested$records$dcDep$Version, "2.0")
  }
  empty <- tempfile(tmpdir = sb$root)
  dir.create(empty)
  lock$Packages <- records("dcDep")
  scan <- .restore_scan(sb$project, lock, empty, remotes = list(),
                        discovered = list(deps = data.frame(Package = "dcLower", Require = "")))
  expect_identical(scan$upgrades$dcDep$version, "2.0.0")
  expect_identical(probes, 0L)

  # A weaker client may make progress, but not against a mandatory project floor.
  cache <- file.path(renv::paths$cache(), "dcDep", "3.0")
  expect_true(file.rename(cache, paste0(cache, "-offline")))
  expect_identical(names(.recovery_cache_candidates(lock$Packages$dcDep)), "2.0")
  scan <- .restore_scan(sb$project, lock, sb$library, remotes = list(),
                        discovered = list(deps = data.frame(Package = clients, Require = "")))
  lock$Packages <- c(lock$Packages, scan$records)
  bound <- scan$upgrades$dcDep
  attr(lock, "renvvv.discovery") <- list(
    constraints = data.frame(package = "dcDep", operator = ">", version = "2.0"))
  attr(lock, "renvvv.upgrades") <- list(dcDep = bound)
  limited <- .policy_plan(lock, sb$library, "exact_or_newer", FALSE, character(), sb$root)
  expect_identical(limited$records$dcDep$Version, "1.0")

  attr(lock, "renvvv.discovery") <- NULL
  attr(lock, "renvvv.upgrades") <- NULL
  add("dcAlt", "1.1", "dcDep (>= 4.0)")
  add("dcAlt", "1.2", "dcDep (>= 3.0)")
  add("dcAlt", "1.3", "dcDep (>= 2.0)")
  for (order_pkgs in list(identity, rev)) {
    alternative <- plan(order_pkgs(c("dcAlt", "dcDep")))
    expect_identical(alternative$records$dcDep$Version, "2.0")
    expect_identical(alternative$records$dcAlt$Version, "1.3")
    expect_true(all(alternative$acquisition == "cache"))
    expect_length(alternative$blocked_upgrades, 0L)
  }
})

test_that("a missing locked prerequisite receives its DESCRIPTION minimum", {
  sb <- .recovery_sandbox()
  lock <- list(R = list(Repositories = list(CRAN = .recovery_file_url(sb$root))),
               Packages = list(dcDep = list(Package = "dcDep", Version = "1.0",
                                            Source = "Repository", Repository = "CRAN")))
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcDep (>= 2.0)"),
             file.path(sb$project, "DESCRIPTION"))
  bound <- NULL
  testthat::local_mocked_bindings(renvvv_restore = function(args_restore, ...) {
    bound <<- attr(args_restore$lockfile, "renvvv.upgrades")$dcDep
    TRUE
  })
  args <- list(project = sb$project, library = sb$library, lockfile = lock)
  suppressWarnings(.populate_discover(args, .populate_requirements(sb$project, lock),
                                      NULL, TRUE, FALSE, NULL, FALSE, backend = "native"))
  expect_identical(bound$client, "DESCRIPTION")
  expect_identical(bound$version, "2.0")
})

test_that("a recommended package below the project minimum yields to the cache", {
  skip_if_not(dir.exists(file.path(.Library, "MASS")))
  sb <- .recovery_sandbox()
  version <- as.character(utils::packageVersion("MASS", lib.loc = .Library))
  repo <- "https://cloud.r-project.org"
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = repo)),
               Packages = list(MASS = list(Package = "MASS", Version = version,
                                           Source = "Repository", Repository = "CRAN")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  attr(lock, "renvvv.upgrades") <- list(MASS = list(package = "MASS", client = "DESCRIPTION",
                                                    operator = ">=", version = "999.0"))
  cached <- file.path(renv::paths$cache(), "MASS", "999.0", strrep("a", 32), "MASS")
  dir.create(cached, recursive = TRUE)
  writeLines(c("Package: MASS", "Version: 999.0", paste("RemoteRepos:", repo),
               paste("Built:", paste(paste("R", getRversion()), R.version$platform,
                                     "today", .Platform$OS.type, sep = "; "))),
             file.path(cached, "DESCRIPTION"))
  testthat::local_mocked_bindings(available.packages = function(...) stop("offline"), .package = "utils")
  plan <- .policy_plan(lock, sb$library, "exact_or_newer", FALSE, character(), sb$root)
  expect_identical(plan$records$MASS$Version, "999.0")
  expect_identical(plan$acquisition[["MASS"]], "cache")
  expect_identical(tools::md5sum(path), before)
})
