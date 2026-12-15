test_that("moved projects restore relative sources, exact cellar archives and local Git commits", {
  skip_on_cran()
  skip_if_not(nzchar(Sys.which("git")))
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  project <- sb$project
  cellar <- file.path(project, "renv", "cellar", "dcDep")
  dir.create(cellar, recursive = TRUE)
  contrib <- file.path(fx$workspace, "repo", "src", "contrib")
  stopifnot(file.copy(file.path(contrib, "dcDep_2.0.0.tar.gz"), cellar),
            file.copy(file.path(contrib, "Archive", "dcDep", "dcDep_1.0.0.tar.gz"), cellar),
            file.copy(file.path(fx$workspace, "dcABefore"), project, recursive = TRUE))
  flat <- file.path(contrib, "dcPakIndependent_1.0.0.tar.gz")
  stopifnot(file.copy(flat, dirname(cellar)))
  checkout <- file.path(project, "vendor")
  dir.create(checkout)
  stopifnot(file.copy(file.path(fx$workspace, "dcProbe"), checkout, recursive = TRUE))
  git <- function(...) system2("git", c("-C", shQuote(checkout), ...), stdout = TRUE)
  git("init", "-q")
  origin <- "https://example.invalid/team/monorepo.git"
  git("remote", "add", "origin", origin)
  script <- file.path(checkout, "dcProbe", "R", "fixture.R")
  writeLines('fixture <- function() "committed"', script)
  git("add", ".")
  git("-c", "user.name=fixture", "-c", "user.email=test@example.invalid", "commit", "-qm", "pin")
  sha <- git("rev-parse", "HEAD")
  writeLines('fixture <- function() "dirty"', script)
  lock <- fx$cases$consistent
  lock$Packages$dcRight <- NULL
  lock$Packages$dcPakIndependent <- list(Package = "dcPakIndependent", Version = "1.0.0",
                                         Source = "Repository", Repository = "CRAN",
                                         MD5sum = unname(tools::md5sum(flat)))
  lock$Packages$dcDep <- list(Package = "dcDep", Version = "1.0.0", Source = "Cellar")
  lock$Packages$dcABefore <- list(Package = "dcABefore", Version = "1.0.0",
                                  Source = "Local", Path = "./dcABefore")
  lock$Packages$dcProbe <- list(Package = "dcProbe", Version = "1.0.0", Source = "git",
                                RemoteType = "git", RemoteUrl = origin, RemoteSubdir = "dcProbe",
                                RemoteSha = sha)
  lock$Packages$dcMissing <- list(Package = "dcMissing", Version = "1.0.0", Source = "git",
                                  RemoteType = "git", RemoteUrl = "https://example.invalid/missing",
                                  RemoteSha = sha)
  renv::lockfile_write(lock, file.path(project, "renv.lock"))
  moved <- file.path(sb$root, "moved")
  stopifnot(file.rename(project, moved))
  path <- file.path(moved, "renv.lock")
  before <- tools::md5sum(path)
  sources <- c(dcProbe = "vendor", dcMissing = "absent")
  expect_error(renv3_restore_exact(moved, sb$library, git_sources = c(unknown = "foo")), "git_sources")
  before_env <- Sys.getenv(c("RENV_PATHS_SOURCE", "GIT_ALLOW_PROTOCOL"), unset = NA)
  for (warm in c(FALSE, TRUE)) {
    target <- if (warm) file.path(sb$root, "warm") else sb$library
    run <- if (warm) {
      renv3_restore(args_restore = list(project = moved, library = target),
                    prefer_binaries = FALSE, git_sources = sources, details = TRUE)
    } else {
      renv3_restore_exact(moved, target, prefer_binaries = FALSE, git_sources = sources)
    }
    rows <- stats::setNames(run$packages, vapply(run$packages, `[[`, "", "package"))
    expect_identical(run$status, "partial")
    expect_identical(run$selected_backend, "native")
    expect_identical(.recovery_run_fixture(target, "dcABefore"), "1.0.0")
    expect_identical(.recovery_run_fixture(target, "dcDep"), "1.0.0")
    expect_identical(.recovery_run_fixture(target, "dcProbe"), "committed")
    expect_identical(.recovery_run_fixture(target, "dcPakIndependent"), "1.0.0")
    expect_identical(rows$dcDep$acquisition, "cellar")
    expect_identical(rows$dcPakIndependent$acquisition, "cellar")
    expect_identical(rows$dcProbe$acquisition, "git_checkout")
    expect_identical(Sys.getenv(names(before_env), unset = NA), before_env)
    expect_identical(.recovery_run_fixture(target, "dcZAfter"), "1.0.0")
    expect_match(rows$dcMissing$reason, "Git commit")
    expect_identical(rows$dcProbe$after$commit, sha)
    if (warm) expect_identical(rows$dcZAfter$acquisition, "cache")
    expect_false(dir.exists(file.path(target, "dcMissing")))
    expect_identical(tools::md5sum(path), before)
  }
  rec <- lock$Packages$dcProbe
  expect_false(.local_git_archive(within(rec, RemoteSha <- NULL), file.path(moved, "vendor"), tempfile()))
  rec$RemoteUrl <- "https://example.invalid/other/monorepo.git"
  expect_false(.local_git_archive(rec, file.path(moved, "vendor"), tempfile()))
})

test_that("local plans validate the original lock path before using parsed records", {
  sb <- .recovery_sandbox()
  dir.create(file.path(sb$library, "dcProbe"))
  file <- file.path(sb$library, "dcProbe", "other.lock")
  lock <- list(R = list(Version = as.character(getRversion())),
               Packages = list(dcProbe = list(Package = "dcProbe", Version = "1.0.0",
                                               Source = "Local", Path = "./dcProbe")))
  renv::lockfile_write(lock, file)
  before <- tools::md5sum(file)
  expect_error(renv3_restore_exact(sb$project, sb$library, lockfile = file),
               "must not contain project metadata or a lockfile")
  expect_identical(tools::md5sum(file), before)
})

test_that("implicit local sources check activation before resolving a target", {
  sb <- .recovery_sandbox()
  lock <- list(Packages = list(dcProbe = list(Package = "dcProbe", Version = "1.0.0",
                                              Source = "Local", Path = "./dcProbe")))
  testthat::local_mocked_bindings(
    .recovery_lock = function(...) lock,
    .check_renv_activation = function(...) stop("activation checked"),
    .provision_target_args = function(...) stop("premature target lookup")
  )
  expect_error(renv3_restore(), "activation checked")
})

test_that("checkout mappings cannot fall back to remote Git during a transaction", {
  sb <- .recovery_sandbox()
  lock <- list(Packages = list(dcProbe = list(Package = "dcProbe", Version = "1.0.0",
    Source = "git", RemoteType = "git", RemoteUrl = "https://example.invalid/team/mono",
    RemoteSha = strrep("a", 40))))
  args <- list(project = sb$project, library = sb$library, lockfile = lock)
  testthat::local_mocked_bindings(restore = function(transactional = FALSE, ...) stop("unexpected restore"), .package = "renv")
  expect_error(renv3_restore(args_restore = args, binary_policy = "exact_then_newer",
                             transactional = TRUE, git_sources = c(dcProbe = "vendor")),
               "Local sources require staged recovery: transactional")
  expect_length(list.files(sb$library, all.files = TRUE, no.. = TRUE), 0L)
})
