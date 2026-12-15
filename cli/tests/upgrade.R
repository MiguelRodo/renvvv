# Real CLI, with an isolated cache and an index advertising the installed renv.
tools <- Sys.getenv("RENV3_TEST_TOOL_LIBRARY")
.libPaths(c(tools, .libPaths()))
bin <- file.path(Sys.getenv("RENV3_TEST_BIN_DIR"), "renv3")
root <- normalizePath(tempdir(), winslash = "/")
Sys.setenv(RENV_PATHS_ROOT = file.path(root, "root"), RENV_PROFILE = "test",
           RENV_CONFIG_PAK_ENABLED = "false")
project <- file.path(root, "project")
library <- renv::paths$library(project = project)
dir.create(library, recursive = TRUE)
stopifnot(file.copy(find.package("renv"), library, recursive = TRUE))
version <- as.character(utils::packageVersion("renv"))
lock <- renv::paths$lockfile(project = project)
renv::lockfile_write(list(
  R = list(Version = as.character(getRversion())),
  Packages = list(renv = list(Package = "renv", Version = "0.0.1", Source = "Repository",
                              Repository = "CRAN"))
), lock)
selector <- file.path(project, "renv/profile")
writeLines("other", selector)
repo <- file.path(root, "repo")
upgrade <- function(candidate, args = "upgrade") {
  repo <- file.path(repo, candidate)
  dir.create(file.path(repo, "src/contrib"), recursive = TRUE, showWarnings = FALSE)
  url <- paste0(if (.Platform$OS.type == "windows") "file:///" else "file://", repo)
  writeLines(c("Package: renv", paste("Version:", candidate), "NeedsCompilation: no"),
             file.path(repo, "src/contrib/PACKAGES"))
  output <- suppressWarnings(system2(bin, shQuote(c(
    "--json", "--tool-library", tools, "--project", project, args, "--repo",
    paste0("CRAN=", url)
  )), stdout = TRUE, stderr = file.path(root, "upgrade.log")))
  stopifnot(any(grepl(paste("starting", args[[1L]]),
                      readLines(file.path(root, "upgrade.log")), fixed = TRUE)))
  jsonlite::fromJSON(output)
}
stopifnot(upgrade("0.0.1")$status == "error",
          renv::lockfile_read(lock)$Packages$renv$Version == "0.0.1")
# The project copy came from another repository. Matching versions alone cannot satisfy this pin.
stopifnot(upgrade(version, c("upgrade", version))$status == "error",
          renv::lockfile_read(lock)$Packages$renv$Version == "0.0.1")
path <- file.path(library, "renv/DESCRIPTION")
desc <- read.dcf(path)
desc <- desc[, !startsWith(colnames(desc), "Remote"), drop = FALSE]
origin <- paste0(if (.Platform$OS.type == "windows") "file:///" else "file://", file.path(repo, version))
write.dcf(cbind(desc, RemoteRepos = origin), path)
result <- upgrade(version)
stopifnot(result$status == "complete", result$installed == version,
          renv::lockfile_read(lock)$Packages$renv$Version == version,
          file.exists(file.path(project, "renv/activate.R")), readLines(selector) == "other")

stopifnot(upgrade(version, c("upgrade", version))$installed == version)
setup <- upgrade(version, c("setup", "--upgrade", "--update"))
stopifnot(setup$status == "complete", setup$phases$upgrade$installed == version,
          setup$phases$update$attempts == 0, setup$phases$verify$status == "complete",
          readLines(selector) == "other",
          any(grepl("No project packages to update", readLines(file.path(root, "upgrade.log")))))

# A text comparison would incorrectly accept 0.9.0 as newer than 0.13.0.
old <- file.path(root, "old")
stopifnot(dir.create(old), file.copy(find.package("renvvv"), old, recursive = TRUE))
metadata <- file.path(old, "renvvv/Meta/package.rds")
desc <- readRDS(metadata)
desc$DESCRIPTION["Version"] <- "0.9.0"
saveRDS(desc, metadata)
output <- suppressWarnings(system2(bin, shQuote(c(
  "--json", "--tool-library", old, "doctor"
)), stdout = TRUE))
stopifnot(attr(output, "status") == 1L, grepl("0.13.0", jsonlite::fromJSON(output)$message, fixed = TRUE))
