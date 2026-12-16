test_that("native GitHub installs publish resolved refs only at the locked commit", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  sha <- strrep("a", 40)
  github <- function(name, ref) {
    list(Package = name, Version = "1.0.0", Source = "GitHub",
         RemoteType = "github", RemoteSubdir = "R/pkg", RemoteUsername = "org", RemoteRepo = name,
         RemoteHost = "api.github.com", RemoteRef = ref, RemoteSha = sha)
  }
  lock <- fx$cases$consistent
  lock$Packages <- list(dcABefore = github("dcABefore", "HEAD"),
                        dcZAfter = github("dcZAfter", substr(sha, 1, 7)))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  hash <- tools::md5sum(path)
  testthat::local_mocked_bindings(install = function(packages, library, include = NULL, ...) {
    name <- sub("/R/pkg.*", "", sub("^.*org/", "", packages[[1]]))
    stopifnot(identical(unname(include), name))
    archive <- file.path(fx$workspace, "repo/src/contrib", paste0(name, "_1.0.0.tar.gz"))
    utils::install.packages(archive, lib = library, repos = NULL, type = "source", quiet = TRUE)
    file <- file.path(library, name, "DESCRIPTION")
    meta <- github(name, if (name == "dcABefore") "main" else sha)
    desc <- cbind(read.dcf(file), t(unlist(meta[startsWith(names(meta), "Remote")])))
    write.dcf(desc, file)
  }, .package = "renv")
  args <- list(project = sb$project, library = sb$library)
  result <- renv3_update(backend = "native", details = TRUE, prefer_binaries = FALSE,
                         args_update = args)
  expect_identical(tools::md5sum(path), hash)
  for (row in result$packages) expect_identical(row$outcome, "installed")
  for (name in names(lock$Packages)) {
    expect_identical(.provision_installed(name, sb$library)$commit, sha)
    expect_identical(.recovery_run_fixture(sb$library, name), "1.0.0")
    dir <- file.path(sb$library, name)
    record <- lock$Packages[[name]]
    record$RemoteSha <- paste0(substr(sha, 1, 7), strrep("b", 33))
    expect_false(.update_source_matches(dir, record, NULL))
    record$RemoteSha <- sha
    record$RemoteRepo <- "other"
    expect_false(.update_source_matches(dir, record, NULL))
    record$RemoteRepo <- name
    record$RemoteSubdir <- "other"
    expect_false(.update_source_matches(dir, record, NULL))
    record$RemoteSubdir <- "R/pkg"
    record$RemoteRef <- "dev"
    expect_false(.update_source_matches(dir, record, NULL))
  }
})
