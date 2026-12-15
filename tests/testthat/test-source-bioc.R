test_that("a Bioconductor source pin accepts its named mirror and rejects a CRAN namesake", {
  skip_on_cran()
  skip_if_not(.source_can_retrieve())
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  run <- function(label) {
    library <- tempfile(tmpdir = sb$root)
    args <- list(project = sb$project, library = library, type = "source",
                 repos = stats::setNames(fx$repo, label), exclude = "dcProbe")
    result <- suppressMessages(renv3_install(c("bioc::dcProbe", "dcProbeUser", "dcZAfter"),
                                             args_install = args, details = TRUE))
    expect_identical(.recovery_run_fixture(library, "dcZAfter"), "1.0.0")
    if (label == "CRAN") {
      expect_identical(result$status, "partial")
      expect_false(any(dir.exists(file.path(library, c("dcProbe", "dcProbeUser")))))
      expect_equal(nrow(renv3_cache_list("dcProbe")), 0L)
    } else {
      expect_identical(result$status, "complete")
      expect_identical(.recovery_run_fixture(library, "dcProbeUser"), "1.0.0")
      desc <- read.dcf(file.path(library, "dcProbe", "DESCRIPTION"))
      expect_identical(unname(desc[1L, "RemoteRepos"]), fx$repo)
    }
  }
  run("CRAN")
  run("BioCsoft")
})
