test_that("install reports the actual fallback without forwarding installer errors to progress", {
  sb <- .recovery_sandbox()
  path <- file.path(sb$root, "progress")
  old <- options(renvvv.cli.progress = path)
  on.exit(options(old), add = TRUE)
  local_mocked_bindings(.provision_attempt = function(...) stop("private installer output"))
  result <- suppressMessages(withVisible(renv3_install(
    "dcAbsent", args_install = list(project = sb$project, library = sb$library),
    backend = "native", prefer_binaries = FALSE
  )))
  expect_identical(result, list(value = TRUE, visible = FALSE))
  lines <- readLines(path)
  expect_true(any(grepl("Batch install failed", lines)))
  expect_true(any(grepl("individually with native renv", lines)))
  expect_match(utils::tail(lines, 1L), "1 still missing")
  expect_false(any(grepl("private installer output", lines)))
})

test_that("an empty update explains the missing lockfile and leaves it absent", {
  sb <- .recovery_sandbox()
  path <- file.path(sb$root, "progress")
  old <- options(renvvv.cli.progress = path)
  on.exit(options(old), add = TRUE)
  args <- list(project = sb$project, library = sb$library)
  expect_true(suppressMessages(renv3_update(args_update = args, prefer_binaries = FALSE)))
  lines <- readLines(path)
  expect_true(any(grepl("No lockfile. Update installed packages.", lines, fixed = TRUE)))
  expect_match(utils::tail(lines, 1L), "0 requests still outstanding")
  expect_false(file.exists(file.path(sb$project, "renv.lock")))
})

test_that("explicit source requests override the default binary preference in progress", {
  sb <- .recovery_sandbox()
  path <- file.path(sb$root, "progress")
  old <- options(renvvv.cli.progress = path, repos = c(CRAN = .empty_repo()),
                 renv.config.repos.override = NULL)
  on.exit(options(old), add = TRUE)
  args <- list(project = sb$project, library = sb$library, type = "source")
  local_mocked_bindings(.backend_delegate = function(...) TRUE)
  renv3_install("dcExample", args_install = args, backend = "native")
  renv3_update(args_update = args, backend = "native")
  renv3_restore(args_restore = args[c("project", "library")], args_install = args,
                binary_policy = NULL, backend = "native")
  lines <- readLines(path)
  expect_equal(sum(grepl("Use source packages only", lines)), 3L)
  expect_false(any(grepl("Prefer binaries|Use binary packages|Use session package types", lines)))
})

test_that("binary-only settings take precedence over session package preferences", {
  sb <- .recovery_sandbox()
  old <- .provider_options(list(project = sb$project, type = "win.binary"), staged = TRUE)
  on.exit(options(old))
  expect_message(.strategy(.strategy_package_type(FALSE)), "Use binary packages only")
  expect_message(.strategy(.strategy_package_type(TRUE)), "Use binary packages only")
})
