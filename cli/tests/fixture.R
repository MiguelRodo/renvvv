.libPaths(c(Sys.getenv("RENV3_TEST_TOOL_LIBRARY"), .libPaths()))
# A tiny source repository for cold restore, then offline cache reuse.
dir.create("repo/src/contrib", recursive = TRUE)
package <- function(name, imports = NULL) {
  dir.create(file.path(name, "R"), recursive = TRUE)
  writeLines(c(
    paste("Package:", name), "Version: 1.2.3", "Title: CLI Fixture",
    "Description: A test package.", "Author: Test Author",
    "Maintainer: Test Author <test@example.invalid>", "License: CC0",
    if (!is.null(imports)) paste("Imports:", imports)
  ), file.path(name, "DESCRIPTION"))
  writeLines("export(probe)", file.path(name, "NAMESPACE"))
  writeLines("probe <- function() 42L", file.path(name, "R/probe.R"))
  utils::tar(paste0("repo/src/contrib/", name, "_1.2.3.tar.gz"), name,
             compression = "gzip", tar = "internal")
}
package("cliFixture")
package("cliExact")
mixed <- "mixed" %in% commandArgs(TRUE)
if (mixed) package("cliBlocked", "cliMissing")
tools::write_PACKAGES("repo/src/contrib", type = "source")

repo <- normalizePath("repo", winslash = "/")
url <- paste0(if (.Platform$OS.type == "windows") "file:///" else "file://", repo)
record <- function(name, version = "1.2.3") {
  list(Package = name, Version = version, Source = "Repository", Repository = "CRAN")
}
lock <- list(
  R = list(Version = as.character(getRversion()), Repositories = list(CRAN = url)),
  Packages = list(cliFixture = record("cliFixture"))
)
renv::lockfile_write(lock, "project/renv.lock")
if (mixed) {
  lock$Packages <- list(
    cliFixture = record("cliFixture", "1.0.0"),
    cliMissing = record("cliMissing"),
    cliBlocked = c(record("cliBlocked"), list(Requirements = "cliMissing")),
    cliExact = record("cliExact")
  )
  renv::lockfile_write(lock, "mixed.lock")
  writeLines("library(missingFixture)", "project/analysis.R")
}

# A retained project renv must not be replaced by the CLI toolchain.
dir.create("first library")
stopifnot(file.copy(find.package("renv"), "first library", recursive = TRUE))
cat("X-Fixture: preserve this pin\n", file = "first library/renv/DESCRIPTION", append = TRUE)

# Exercise upgrade's external-library guard with an existing target.
Sys.setenv(RENV_PATHS_LIBRARY = normalizePath("first library", winslash = "/"))
dir.create(renv::paths$library(project = normalizePath("project")), recursive = TRUE)
