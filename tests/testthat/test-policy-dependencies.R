test_that("fallback resolves vctrs/rlang and processx/ps upgrades together", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  contrib <- file.path(sb$root, "repo", "src", "contrib")
  dir.create(contrib, recursive = TRUE)
  dir.create("builder")
  # Prefix names to avoid the real packages already loaded by testthat.
  build <- function(pkg, version, imports = NULL) {
    dir.create(file.path(pkg, "R"), recursive = TRUE)
    writeLines(c(paste("Package:", pkg), paste("Version:", version),
                 "Title: Fallback Fixture", "Description: Test dependency upgrades.",
                 "Author: Test", "Maintainer: Test <test@example.invalid>", "License: MIT",
                 if (length(imports)) paste("Imports:", imports)), file.path(pkg, "DESCRIPTION"))
    writeLines(c("export(fixture)", if (length(imports))
      paste0("import(", sub(" .*", "", imports), ")")), file.path(pkg, "NAMESPACE"))
    writeLines(paste("fixture <- function()", shQuote(version)), file.path(pkg, "R", "f.R"))
    stopifnot(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "-l", "builder", pkg),
                      stdout = FALSE, stderr = FALSE) == 0L)
    wd <- setwd("builder")
    on.exit(setwd(wd))
    utils::tar(file.path(contrib, paste0(pkg, "_", version, ".tar.gz")), pkg,
               compression = "gzip", tar = "internal")
  }
  build("dcRlang", "1.3.0")
  build("dcVctrs", "0.7.3", "dcRlang (>= 1.1.7)")
  build("dcPs", "1.9.3")
  build("dcProcessx", "3.9.0", "dcPs (>= 1.9.3)")
  tools::write_PACKAGES(contrib, type = "source", fields = "Built")
  record <- function(pkg, version, requires = "R") {
    list(Package = pkg, Version = version, Requirements = requires,
         Source = "Repository", Repository = "CRAN")
  }
  repo <- .recovery_file_url("repo")
  opts <- options(renvvv.providers = function() {
    renv3_providers(c(CRAN = repo), bioc = NA_character_, profile = "none")
  })
  on.exit(options(opts), add = TRUE)
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = repo)),
    Packages = list(dcVctrs = record("dcVctrs", "0.6.5", "dcRlang"),
                    dcProcessx = record("dcProcessx", "3.8.4", "dcPs"),
                    dcRlang = record("dcRlang", "1.1.4"), dcPs = record("dcPs", "1.8.1")))
  # A successful exact rlang and a Git-pinned ps cannot move to satisfy clients.
  pinned <- lock
  pinned$Packages$dcPs <- list(Package = "dcPs", Version = "1.8.1", Source = "git",
                               RemoteType = "git", RemoteUrl = "file:///fixture.git",
                               RemoteSha = strrep("a", 40))
  plan <- .policy_plan(pinned, sb$library, "exact_or_newer", TRUE, character(), sb$root,
                       followup = c("dcVctrs", "dcProcessx", "dcPs"))
  expect_identical(vapply(plan$records, `[[`, "", "Version"),
                   vapply(lock$Packages, `[[`, "", "Version"))
  expect_identical(plan$records$dcPs$RemoteSha, pinned$Packages$dcPs$RemoteSha)

  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  expected <- c(dcVctrs = "0.7.3", dcRlang = "1.3.0", dcProcessx = "3.9.0", dcPs = "1.9.3")
  # Force a revisit when the newer processx introduces an unrecorded ps edge.
  warm_lock <- lock
  warm_lock$Packages$dcProcessx$Requirements <- NULL
  for (policy in c("exact_then_newer", "exact_or_newer")) {
    target <- .recovery_sandbox()$library
    result <- suppressWarnings(renv3_restore(
      args_restore = list(lockfile = path, library = target, project = sb$project),
      binary_policy = policy, backend = "native", details = TRUE))
    rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
    for (pkg in names(expected)) {
      expect_identical(rows[[pkg]]$outcome, "substituted", info = paste(policy, pkg))
      expect_identical(.recovery_run_fixture(target, pkg), expected[[pkg]], info = paste(policy, pkg))
    }
    warm <- .policy_plan(warm_lock, target, "exact_or_newer", FALSE, character(), sb$root)
    expect_identical(unname(warm$acquisition), rep("installed", length(expected)))
    expect_identical(tools::md5sum(path), before)
  }
})
