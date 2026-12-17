test_that("GitHub-only updates reject a Git fork of an absent repository dependency", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  lock <- fx$cases$policy
  lock$Packages <- lock$Packages[c("dcProbe", "dcProbeUser", "dcZAfter")]
  github <- function(name) {
    list(RemoteType = "github", RemoteUsername = "org", RemoteRepo = name,
         RemoteHost = "api.github.com", RemoteRef = "HEAD", RemoteSha = strrep("a", 40))
  }
  for (name in c("dcProbeUser", "dcZAfter")) {
    record <- lock$Packages[[name]]
    record$Source <- "GitHub"
    record$Repository <- NULL
    lock$Packages[[name]] <- c(record, github(name))
  }
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  hash <- tools::md5sum(path)

  testthat::local_mocked_bindings(install = function(packages, library, include = NULL, ...) {
    name <- unname(include)
    stopifnot(name %in% c("dcProbeUser", "dcZAfter"))
    staged <- c(name, if (name == "dcProbeUser") "dcProbe")
    utils::install.packages(staged,
                            lib = library, repos = c(CRAN = fx$repo),
                            type = "source", quiet = TRUE)
    for (pkg in staged) {
      file <- file.path(library, pkg, "DESCRIPTION")
      desc <- cbind(read.dcf(file), t(unlist(github(pkg))))
      write.dcf(desc, file)
    }
    expect_identical(.recovery_run_fixture(library, name), "1.0.0")
  }, .package = "renv")

  args <- list(project = sb$project, library = sb$library)
  renv3_update(non_github = FALSE, backend = "native", prefer_binaries = FALSE,
               args_update = args)
  expect_false(dir.exists(file.path(sb$library, "dcProbe")))
  expect_false(dir.exists(file.path(sb$library, "dcProbeUser")))
  expect_true(dir.exists(file.path(sb$library, "dcZAfter")))
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")
  expect_identical(tools::md5sum(path), hash)
})
