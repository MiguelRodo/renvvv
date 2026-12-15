.libPaths(c(Sys.getenv("RENV3_TEST_TOOL_LIBRARY"), .libPaths()))
# A tiny source repository for cold restore, then offline cache reuse.
dir.create("cliFixture/R", recursive = TRUE)
writeLines(c(
  "Package: cliFixture", "Version: 1.2.3", "Title: CLI Fixture",
  "Description: A test package.", "Author: Test Author",
  "Maintainer: Test Author <test@example.invalid>", "License: CC0"
), "cliFixture/DESCRIPTION")
writeLines("export(probe)", "cliFixture/NAMESPACE")
writeLines("probe <- function() 42L", "cliFixture/R/probe.R")
dir.create("repo/src/contrib", recursive = TRUE)
utils::tar("repo/src/contrib/cliFixture_1.2.3.tar.gz", "cliFixture",
           compression = "gzip", tar = "internal")
tools::write_PACKAGES("repo/src/contrib", type = "source")

repo <- normalizePath("repo", winslash = "/")
url <- paste0(if (.Platform$OS.type == "windows") "file:///" else "file://", repo)
renv::lockfile_write(list(
  R = list(Version = as.character(getRversion()), Repositories = list(CRAN = url)),
  Packages = list(cliFixture = list(
    Package = "cliFixture", Version = "1.2.3", Source = "Repository", Repository = "CRAN"
  ))
), "project/renv.lock")

# A retained project renv must not be replaced by the CLI toolchain.
dir.create("first library")
stopifnot(file.copy(find.package("renv"), "first library", recursive = TRUE))
cat("X-Fixture: preserve this pin\n", file = "first library/renv/DESCRIPTION", append = TRUE)

# Exercise upgrade's external-library guard with an existing target.
Sys.setenv(RENV_PATHS_LIBRARY = normalizePath("first library", winslash = "/"))
dir.create(renv::paths$library(project = normalizePath("project")), recursive = TRUE)
