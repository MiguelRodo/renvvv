test_that("native update never looks up a different installed Git location", {
  sb <- .recovery_sandbox()
  path <- file.path(sb$library, "dcUp")
  dir.create(path)
  git <- list(Package = "dcUp", Version = "1.0.0", Source = "git", RemoteType = "git",
              RemoteUrl = "https://example.org/project.git", RemoteSubdir = "pkg",
              RemoteSha = strrep("a", 40))
  calls <- character()
  testthat::local_mocked_bindings(
    update = function(packages, ...) calls <<- c(calls, packages),
    .package = "renv"
  )
  run <- function(record, installed = git) {
    calls <<- character()
    write.dcf(as.data.frame(installed), file.path(path, "DESCRIPTION"))
    index <- cbind(Version = c(dcUp = "2.0.0", other = "1.0.0"))
    .recovery_update(c(dcUp = "dcUp"), list(selected = "native"), 3L, sb$library,
                     list(), NULL, list(dcUp = record), review = list(source = index))
    calls
  }
  for (source in c("git", "Git")) {
    record <- git
    record$Source <- source
    for (change in list(list(RemoteUrl = "https://example.org/other.git"),
                        list(RemoteType = "gitlab"), list(RemoteSubdir = NULL))) {
      expect_length(run(record, utils::modifyList(git, change)), 0L)
    }
    expect_identical(run(record), "dcUp")
  }
  expect_length(run(list(Source = "Bioconductor")), 0L)
  expect_length(run(list(Source = "Repository")), 0L)
})
