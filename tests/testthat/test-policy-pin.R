test_that("a package importing renv can use the installed project pin without replacing it", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  dir.create("pinUser/R", recursive = TRUE)
  writeLines(c("Package: pinUser", "Version: 1.0.0", "Title: Local Pin",
               "Description: Exercise the runtime dependency.", "Imports: renv (>= 0.17.0)",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: MIT"),
             "pinUser/DESCRIPTION")
  writeLines(c("importFrom(renv, project)", "export(fixture)"), "pinUser/NAMESPACE")
  writeLines("fixture <- function() as.character(utils::packageVersion('renv'))", "pinUser/R/f.R")
  repo <- file.path(sb$root, "repo", "src", "contrib")
  dir.create(repo, recursive = TRUE)
  utils::tar(file.path(repo, "pinUser_1.0.0.tar.gz"), "pinUser", compression = "gzip", tar = "internal")
  tools::write_PACKAGES(repo, type = "source")

  version <- as.character(utils::packageVersion("renv"))
  pin <- list(Package = "renv", Version = version, Source = "Repository", Repository = "CRAN")
  repos <- c(CRAN = "https://cloud.r-project.org", fixture = .recovery_file_url(file.path(sb$root, "repo")))
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = as.list(repos)),
               Packages = list(renv = pin, pinUser = list(
                 Package = "pinUser", Version = "1.0.0", Source = "Repository",
                 Repository = "fixture", Requirements = "renv"
               )))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  expect_true(file.copy(normalizePath(find.package("renv")), sb$library, recursive = TRUE))
  desc <- file.path(sb$library, "renv", "DESCRIPTION")
  # Model the CRAN bootstrap even if CI installed its own tool from elsewhere.
  fields <- read.dcf(desc)
  fields <- fields[, !startsWith(colnames(fields), "Remote"), drop = FALSE]
  if (!"Repository" %in% colnames(fields)) fields <- cbind(fields, Repository = "CRAN")
  fields[1L, "Repository"] <- "CRAN"
  write.dcf(fields, desc)
  before <- tools::md5sum(c(path, desc))
  wrong <- pin
  wrong$Version <- "0.0.0"
  expect_null(.policy_project_renv(wrong, sb$library, repos))
  expect_null(.policy_project_renv(pin, sb$project, repos))

  restore <- function(policy) {
    result <- renvvv_restore(binary_policy = policy, details = TRUE, prefer_binaries = FALSE,
                             args_restore = list(project = sb$project, library = sb$library))
    expect_length(result$packages, 1L)
    row <- result$packages[[1L]]
    expect_identical(row$package, "pinUser")
    expect_identical(row$usability$loadability, "loadable")
    expect_identical(tools::md5sum(c(path, desc)), before)
    row$acquisition
  }
  expect_identical(restore("exact"), "source")
  expect_identical(.recovery_run_fixture(sb$library, "pinUser"), version)
  expect_true(file.rename(repo, paste0(repo, "-offline")))
  expect_identical(restore("exact_or_newer"), "installed")
})
