test_that("strategy explains the project, lock and session without reading a lock", {
  sb <- .recovery_sandbox()
  path <- file.path(sb$root, "progress")
  old <- options(renvvv.cli.progress = path)
  on.exit(options(old))
  expect_message(.strategy_start("Restore", sb$project, sb$library, profile = "dev"), "Restore")
  lines <- readLines(path)
  expect_match(lines[1], paste0(sb$project, ", profile dev, lockfile "), fixed = TRUE)
  expect_match(lines[1], "renv.lock (absent)", fixed = TRUE)
  expect_match(lines[2], sb$library, fixed = TRUE)
  expect_match(lines[3], paste("renv", getNamespaceVersion("renv")), fixed = TRUE)
  lock <- list(Packages = list(renv = list(Version = "1.2.3")))
  suppressMessages(.strategy_start("Restore", sb$project, sb$library, lock, "Exact pins only."))
  lines <- readLines(path)
  expect_match(lines[4], "lockfile in memory")
  expect_match(lines[6], "project pin 1.2.3")
  expect_identical(lines[7], "strategy Exact pins only.")
})

test_that("native study restores explain the exclusion of the project renv pin", {
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  lock <- list(R = list(Repositories = list(CRAN = .empty_repo())),
               Packages = list(renv = list(Package = "renv", Version = "1.3.1",
                                           Source = "Repository", Repository = "CRAN")))
  progress <- file.path(sb$root, "progress")
  old <- options(renvvv.cli.progress = progress)
  on.exit(options(old))
  target <- list(project = sb$project, library = sb$library)
  result <- renv3_restore(args_restore = c(target, list(lockfile = lock)), args_install = target,
                          backend = "native", binary_policy = NULL, prefer_cache = FALSE)
  expect_true(result)
  expect_true(any(grepl("Skipping the project renv pin", readLines(progress), fixed = TRUE)))
  expect_false(dir.exists(file.path(sb$library, "renv")))
})

test_that("a clean scan does not hide installation failures in the population summary", {
  sb <- .recovery_sandbox()
  requirements <- .populate_requirements(sb$project, NULL)
  progress <- file.path(sb$root, "progress")
  old <- options(renvvv.cli.progress = progress)
  on.exit(options(old))
  .populate_finish(list(status = "partial"), TRUE, requirements, sb$library)
  expect_identical(readLines(progress), "strategy Population partial.")
})

test_that("quiet operation suppresses strategy messages and progress in caller and worker", {
  skip_if_not_installed("callr")
  path <- tempfile()
  old <- options(renvvv.cli.progress = path, renvvv.quiet = TRUE, cli.quiet = FALSE)
  on.exit(options(old))
  expect_silent(.strategy_start("Install", stop("quiet mode should not resolve paths")))
  expect_true(.provision_r(function() getOption("renvvv.quiet")))
  options(renvvv.quiet = FALSE, cli.quiet = TRUE)
  expect_silent(.backend_select("native"))
  expect_false(file.exists(path))
})

test_that("strategy refuses unsafe text and summarizes bootstrap errors without logs", {
  sb <- .recovery_sandbox()
  path <- file.path(sb$root, "progress")
  old <- options(renvvv.cli.progress = path, renvvv.provision_renv = TRUE,
                 renv.config.pak.enabled = NULL)
  on.exit(options(old))
  for (bad in c("https://name:pw@example.org/code", "a\nstrategy injected", "abc\033[31m",
                "PASSWORD example", "TOKEN: abc", strrep("x", 513))) {
    expect_silent(.strategy(bad))
    expect_identical(.strategy_path(bad), "(hidden)")
  }
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache support",
    .backend_engine = function(...) list(reason = "internal log with private identifier")
  )
  env <- new.env(parent = emptyenv())
  for (key in names(formals(renvvv_restore))) {
    env[[key]] <- eval(formals(renvvv_restore)[[key]])
  }
  env$args_restore <- list(project = sb$project)
  renv::lockfile_write(list(Packages = list()), file.path(sb$project, "renv.lock"))
  expect_message(.backend_delegate("restore", "auto", env), "Skipping isolated renv")
  expect_length(readLines(path), 1L)
  expect_false(grepl("private", readLines(path)))
})

test_that("summary reports actual backends separately from the selection", {
  original <- list(operation = "restore", status = "partial", effective_backends = I(c("pak", "renv")))
  selection <- list(requested = "auto", selected = "pak", reason = NULL)
  expect_message(result <- .backend_record(original, selection), "Selected pak. Used pak, renv")
  expect_identical(result[names(original)], original)
  expect_identical(result$selected_backend, "pak")
  original$effective_backends <- I(character())
  expect_message(.backend_record(original, selection), "No backend calls recorded")
})

test_that("an unavailable cache setting does not prevent a strategy explanation", {
  sb <- .recovery_sandbox()
  testthat::local_mocked_bindings(settings = list(), .package = "renv")
  expect_message(.strategy_start("Install", sb$project, sb$library), "Current session uses renv")
  expect_message(.strategy_backend(list(selected = "pak")), "Selected pak")
})

test_that("the provisioner distinguishes reuse from downloads without network access", {
  skip_if_not_installed("callr")
  skip_if_not_installed("jsonlite")
  sb <- .recovery_sandbox()
  platform <- paste(R.version$platform, R.version$major,
                    strsplit(R.version$minor, ".", fixed = TRUE)[[1L]][1L], sep = "-")
  path <- file.path(sb$root, platform, "engine-test")
  dir.create(path, recursive = TRUE)
  saveRDS(list(ref = "stable", version = "1.3.1", commit = strrep("a", 40L)),
          file.path(path, "engine.rds"))
  testthat::local_mocked_bindings(
    .provision_r = function(...) TRUE,
    .provision_download = function(...) stop("download intercepted")
  )
  expect_message(renv3_provisioner(sb$root, offline = TRUE), "Reusing verified isolated renv")
  expect_message(expect_error(renv3_provisioner(sb$root, ref = .renvvv_pak_renv_ref),
                              "download intercepted"), "Downloading isolated renv")
})

test_that("timed progress throttles repeated updates and respects quiet mode", {
  path <- tempfile()
  old <- options(renvvv.cli.progress = path, renvvv.quiet = FALSE)
  on.exit(options(old))
  progress <- .strategy_timer()
  expect_message(progress("Starting"), "Starting")
  expect_silent(progress(stop("Throttled counts should stay lazy")))
  expect_message(progress("Finished", force = TRUE), "Finished")
  options(renvvv.quiet = TRUE)
  expect_silent(progress("Quiet", force = TRUE))
  expect_length(readLines(path), 2L)
})
