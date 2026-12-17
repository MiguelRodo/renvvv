test_that("setup provisions and verifies locked roots selected only for population", {
  skip_on_cran()
  skip_if_not(all(c("strict", "retry") %in% names(formals(renv::restore))))
  fx <- .recovery_fixture()
  old <- options(renv.config.pak.enabled = FALSE, repos = c(CRAN = fx$repo))
  on.exit(options(old), add = TRUE)
  for (snapshot in c(FALSE, TRUE)) {
    sb <- .recovery_sandbox()
    path <- file.path(sb$project, "renv.lock")
    renv::lockfile_write(fx$cases$consistent, path)
    before <- tools::md5sum(path)
    writeLines('{"operations":{"restore":{"packages":[]},
      "populate":{"packages":["dcRight","dcZAfter"],"skip":["dcZAfter"]}}}',
      file.path(sb$project, "renvvv.json"))
    result <- renv3_setup(sb$project, sb$library, snapshot = snapshot, prefer_binaries = FALSE)
    expect_length(result$phases$restore$packages, 0L)
    expect_identical(result$environment_status, "complete")
    expect_setequal(as.character(result$phases$verify$packages_verified), c("dcRight", "dcDep"))
    expect_identical(.recovery_run_fixture(sb$library, "dcRight"), "1.0.0")
    expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
    expect_false(any(dir.exists(file.path(sb$library, c("dcABefore", "dcZAfter")))))
    expect_identical(result$lockfile_fidelity, "exact")
    expect_identical(result$snapshot_outcome, if (snapshot) "unchanged" else "skipped")
    expect_identical(tools::md5sum(path), before)
  }
})
