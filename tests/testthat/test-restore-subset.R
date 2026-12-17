test_that("selected roots restore their locked closure and preserve unrelated entries", {
  skip_if_not(all(c("strict", "retry") %in% names(formals(renv::restore))))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  lock <- fx$cases$build_policy
  lock$Packages$dcDep$Version <- "1.0.0"
  lock$Packages$dcBroken <- fx$cases$failures$Packages$dcBroken
  lock$Packages$dcLeftUser$Requirements <- NULL
  lock$Packages$dcLeftUser$Imports <- "dcLeft (>= 1.0.0)"
  old <- options(renvvv.provision_renv = FALSE, renv.config.pak.enabled = FALSE,
                 repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  on.exit(options(old), add = TRUE)
  profile <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit(if (is.na(profile)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = profile),
          add = TRUE)
  Sys.setenv(RENV_PROFILE = "selected")
  path <- renv::paths$lockfile(project = sb$project)
  dir.create(dirname(path), recursive = TRUE)
  renv::lockfile_write(lock, path)
  before <- readBin(path, "raw", file.size(path))
  packages <- c("dcLeftUser", "dcLinker", "dcMixed")
  exclude <- c("dcMixed", "dcDep")
  for (mode in c("exact", "exact_then_newer")) {
    target <- file.path(sb$library, mode)
    dir.create(file.path(target, "dcProbe"), recursive = TRUE)
    sentinel <- file.path(target, "dcProbe", "DESCRIPTION")
    writeLines(c("Package: dcProbe", "Version: 4.0.0"), sentinel)
    args <- list(project = sb$project, library = target, packages = packages, exclude = exclude)
    result <- if (mode == "exact") {
      do.call(renvvv_restore_exact, c(args, list(prefer_binaries = FALSE)))
    } else {
      renv3_restore(args_restore = args, details = TRUE, backend = "native", prefer_binaries = FALSE)
    }
    expect_identical(result$status, "complete")
    expect_identical(result$recovery$mode, mode)
    expect_setequal(as.character(result$scope$roots), c("dcLeftUser", "dcLinker"))
    expect_setequal(as.character(result$scope$dependencies), c("dcLeft", "dcDep"))
    expect_identical(as.character(result$scope$excluded), "dcMixed")
    expect_identical(as.character(result$scope$required_exclusions), "dcDep")
    expect_setequal(vapply(result$packages, `[[`, "", "package"),
                    c("dcLeftUser", "dcLinker", "dcLeft", "dcDep"))
    expect_identical(.recovery_run_fixture(target, "dcLeftUser"), "1.0.0")
    expect_identical(.recovery_run_fixture(target, "dcLinker"), "1.0.0")
    expect_identical(.recovery_run_fixture(target, "dcDep"), "1.0.0")
    expect_false("dcBroken" %in% unlist(lapply(result$attempt_log, `[[`, "packages")))
    expect_false(file.exists(file.path(target, "dcBroken")))
    expect_identical(readLines(sentinel), c("Package: dcProbe", "Version: 4.0.0"))
    expect_identical(readBin(path, "raw", file.size(path)), before)
    if (mode == "exact_then_newer") expect_identical(result$attempts, 0L)
  }
})

test_that("empty and invalid selections never broaden into full restores", {
  sb <- .recovery_sandbox()
  lock <- list(Packages = list(client = list(Package = "client")))
  restore <- function(packages, ...) renv3_restore_exact(
    sb$project, sb$library, lock, packages = packages, ...
  )
  for (result in list(restore(character()), restore("client", exclude = "client"))) {
    expect_identical(result$scope$type, "subset")
    expect_length(result$packages, 0L)
    expect_identical(result$attempts, 0L)
  }
  expect_error(restore(c("client", "absent")), "absent from the lockfile")
  expect_error(restore(""), "package names")
  expect_error(restore(NA_character_), "package names")
  expect_error(restore(1), "package names")
  expect_length(list.files(sb$library, all.files = TRUE, no.. = TRUE), 0L)
})
