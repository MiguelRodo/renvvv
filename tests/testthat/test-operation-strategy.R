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
