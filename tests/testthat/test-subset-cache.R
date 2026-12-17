test_that("cached alternatives cannot expand a selected restore", {
  skip_if_not_installed("renv", "1.2.4")
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  repo <- c(CRAN = fx$repo)
  old <- options(repos = repo, renv.config.repos.override = repo,
                 renv.config.install.remotes = TRUE,
                 renv.config.pak.enabled = FALSE, renvvv.restore_policy = "prefer_cache")
  on.exit(options(old), add = TRUE)
  seed <- file.path(sb$root, "seed")
  dir.create(seed)
  archive <- file.path(fx$workspace, "repo/src/contrib/Archive/dcDep/dcDep_1.0.0.tar.gz")
  utils::install.packages(archive, lib = sb$library, repos = NULL, type = "source", quiet = TRUE)
  renv::install(c("dcDep", "dcRight", "dcZAfter"), library = seed, project = sb$project,
                repos = repo, type = "source", prompt = FALSE)
  offline <- c(CRAN = .empty_repo())
  options(repos = offline, renv.config.repos.override = offline)
  lock <- fx$cases$consistent
  lock$R$Repositories <- as.list(offline)
  lock$Packages$dcRight$Requirements <- "R"
  lock$Packages$dcRight$Version <- "0.9.0"
  lock$Packages$dcZAfter$Version <- "0.9.0"
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  result <- renv3_restore(
    args_restore = list(project = sb$project, library = sb$library,
                        packages = c("dcRight", "dcZAfter")),
    details = TRUE, prefer_binaries = FALSE
  )
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
  expect_false(dir.exists(file.path(sb$library, "dcRight")))
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")
  expect_identical(result$status, "partial")
  expect_identical(tools::md5sum(path), before)
  expect_true(getOption("renv.config.install.remotes"))
})
