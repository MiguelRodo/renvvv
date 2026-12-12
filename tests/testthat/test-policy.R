test_that("explicit policies require valid, complete names", {
  expect_error(renvvv_restore(binary_policy = "any"), "binary_policy")
  expect_error(renvvv_prewarm(binary_policy = "exact_or"), "binary_policy")
})

test_that("policy preserves Git pins, ABI and release channels", {
  built <- paste(paste("R", getRversion()), R.version$platform, "today", .Platform$OS.type, sep = "; ")
  desc <- c(Package = "abc", Version = "1.0", Built = built, RemoteType = "github",
            RemoteSha = strrep("a", 40), RemoteRepo = "abc", RemoteUsername = "owner")
  rec <- as.list(desc)
  expect_true(.policy_origin(desc, rec, NA_character_, NULL))
  desc["RemoteSha"] <- strrep("b", 40)
  expect_false(.policy_origin(desc, rec, NA_character_, NULL))
  desc <- c(Package = "abc", Version = "1.0", Built = built, Repository = "Bioconductor 3.20",
            git_branch = "RELEASE_3_20")
  rec <- list(Package = "abc", Version = "1.0", Source = "Bioconductor")
  repo <- "https://bioconductor.org/packages/3.20/bioc"
  expect_true(.policy_origin(desc, rec, repo, "3.20"))
  desc["git_branch"] <- "devel"
  expect_false(.policy_origin(desc, rec, repo, "3.20"))
  desc["Built"] <- sub(R.version$platform, "other", built, fixed = TRUE)
  expect_false(.policy_built(desc))
})

test_that("real indexed binary, exact source, prewarm and offline cache preserve the lock", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  dir.create("procTest/R", recursive = TRUE)
  writeLines("export(value)", "procTest/NAMESPACE")
  repo <- file.path(sb$root, "repo", "src", "contrib")
  dir.create(repo, recursive = TRUE)
  writeLines(c("Package: procTest", "Version: 1.0",
               "Title: Policy Test", "Description: Policy fixture.",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: MIT"),
             "procTest/DESCRIPTION")
  writeLines("value <- function() '1.0'", "procTest/R/value.R")
  utils::tar(file.path(repo, "procTest_1.0.tar.gz"), "procTest", compression = "gzip", tar = "internal")
  if (Sys.info()[["sysname"]] == "Linux") {
    dir.create("builder")
    for (v in c("1.1", "1.3")) {
      d <- read.dcf("procTest/DESCRIPTION")
      d[1L, "Version"] <- v
      write.dcf(d, "procTest/DESCRIPTION")
      writeLines(paste("value <- function()", shQuote(v)), "procTest/R/value.R")
      expect_equal(system2(file.path(R.home("bin"), "R"),
                           c("CMD", "INSTALL", "-l", "builder", "procTest"),
                           stdout = FALSE, stderr = FALSE), 0L)
      setwd("builder")
      utils::tar(file.path(repo, paste0("procTest_", v, ".tar.gz")),
                 "procTest", compression = "gzip", tar = "internal")
      setwd("..")
    }
  }
  tools::write_PACKAGES(repo, type = "source", fields = "Built", latestOnly = FALSE)
  lock <- list(R = list(Version = as.character(getRversion()),
                        Repositories = list(CRAN = .recovery_file_url(file.path(sb$root, "repo")))),
               Packages = list(procTest = list(Package = "procTest", Version = "1.0",
                                              Source = "Repository", Repository = "CRAN")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  restore <- function(policy, target) {
    result <- renvvv_restore(args_restore = list(lockfile = path, library = target, project = sb$project),
                            binary_policy = policy, details = TRUE)
    result$packages[[1L]]
  }
  if (Sys.info()[["sysname"]] == "Linux") {
    row <- restore("exact_or_newer", sb$library)
    expect_identical(row$acquisition, "binary")
    expect_identical(row$actual_version, "1.1")
    expect_identical(row$outcome, "substituted")
    expect_identical(restore("exact_or_newer", sb$library)$acquisition, "installed")
  }
  row <- restore("exact", sb$library)
  expect_identical(row$acquisition, "source")
  expect_identical(row$actual_version, "1.0")
  expect_identical(row$usability$loadability, "loadable")
  expect_true(file.rename(repo, paste0(repo, "-offline")))
  warm <- restore("exact_or_newer", file.path(sb$root, "second"))
  expect_identical(warm$actual_version, "1.0")
  expect_identical(warm$acquisition, "cache")
  expect_identical(warm$usability$loadability, "loadable")
  pre <- renvvv_prewarm(path, backend = "native", binary_policy = "exact", project = sb$project)
  expect_identical(pre$packages[[1L]]$acquisition, "cache")
  expect_identical(tools::md5sum(path), before)
})
