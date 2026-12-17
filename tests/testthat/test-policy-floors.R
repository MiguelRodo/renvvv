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
  add("dcLower", "2.0", "dcDep (>= 2.0)")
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
  expect_identical(probes, 0L)
})
