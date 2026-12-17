# Link-safe cleanup and rollback fault injection for the recovery engine.

# A directory with a file and a nested directory, outside any recovery dir.
.safety_referent <- function() {
  referent <- tempfile("renvvv-referent-")
  dir.create(file.path(referent, "nested"), recursive = TRUE)
  writeLines("keep", file.path(referent, "file"))
  writeLines("keep", file.path(referent, "nested", "file"))
  normalizePath(referent, winslash = "/")
}

.safety_intact <- function(referent) {
  expect_true(file.exists(file.path(referent, "file")))
  expect_true(file.exists(file.path(referent, "nested", "file")))
}

test_that("cleanup of a link removes only the link, never its referent", {
  referent <- .safety_referent()
  on.exit(unlink(referent, recursive = TRUE), add = TRUE)
  # A link inside the referent, which must not be followed or removed either.
  inner <- .safety_referent()
  on.exit(unlink(inner, recursive = TRUE), add = TRUE)
  expect_true(.recovery_link(inner, file.path(referent, "inner-link")))
  link <- file.path(tempfile("renvvv-links-"), "link")
  dir.create(dirname(link))
  on.exit(unlink(dirname(link), recursive = TRUE), add = TRUE)
  expect_true(.recovery_link(referent, link))
  expect_true(.recovery_is_link(link))

  expect_true(.recovery_cleanup(link))
  expect_true(.recovery_absent(link))
  .safety_intact(referent)
  .safety_intact(inner)
  expect_false(.recovery_absent(file.path(referent, "inner-link")))
  # The same through the library-entry helper.
  expect_true(.recovery_link(referent, link))
  expect_true(.recovery_remove(link))
  .safety_intact(referent)
})

test_that("cleanup of a directory removes links below it without following them", {
  referent <- .safety_referent()
  on.exit(unlink(referent, recursive = TRUE), add = TRUE)
  dir <- tempfile("renvvv-cleanup-")
  dir.create(file.path(dir, "deep", "deeper"), recursive = TRUE)
  writeLines("x", file.path(dir, "deep", "own"))
  expect_true(.recovery_link(referent, file.path(dir, "top-link")))
  expect_true(.recovery_link(referent, file.path(dir, "deep", "deeper", "nested-link")))
  # A dangling link: its referent is gone.
  gone <- .safety_referent()
  expect_true(.recovery_link(gone, file.path(dir, "dangling")))
  unlink(gone, recursive = TRUE)

  expect_true(.recovery_cleanup(dir))
  expect_false(file.exists(dir))
  .safety_intact(referent)
  # A dangling link given directly, and an absent path, are fine too.
  dangling <- tempfile("renvvv-dangling-")
  gone <- .safety_referent()
  expect_true(.recovery_link(gone, dangling))
  unlink(gone, recursive = TRUE)
  expect_true(.recovery_cleanup(dangling))
  expect_true(.recovery_absent(dangling))
  expect_true(.recovery_cleanup(tempfile("renvvv-absent-")))
})

test_that("a link that cannot be removed stops recursive deletion", {
  referent <- .safety_referent()
  on.exit(unlink(referent, recursive = TRUE), add = TRUE)
  dir <- tempfile("renvvv-stuck-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  expect_true(.recovery_link(referent, file.path(dir, "link")))
  local_mocked_bindings(.recovery_unlink_link = function(path) FALSE)
  expect_false(suppressMessages(.recovery_cleanup(dir)))
  expect_true(dir.exists(dir))
  .safety_intact(referent)
})

# A library with installed `pkg` (content "old") and a recovery dir holding a
# staged replacement (content "new"), as update recovery lays them out.
.safety_library <- function(pkg = "dcPkg") {
  library <- tempfile("renvvv-lib-")
  guard <- file.path(library, ".renvvv-recovery")
  stage <- file.path(guard, "stage")
  dir.create(file.path(library, pkg), recursive = TRUE)
  dir.create(file.path(stage, pkg), recursive = TRUE)
  writeLines(c(paste("Package:", pkg), "Built: R 4.4.0"), file.path(library, pkg, "DESCRIPTION"))
  writeLines("old", file.path(library, pkg, "content"))
  writeLines("new", file.path(stage, pkg, "content"))
  list(library = library, guard = guard, stage = stage, pkg = pkg)
}

.safety_preserved <- function(message) {
  sub(".*backups preserved at ", "", message)
}

test_that("a failed swap rollback keeps its backups after recovery cleanup", {
  lib <- .safety_library()
  on.exit(unlink(lib$library, recursive = TRUE), add = TRUE)
  run <- function() {
    on.exit(.recovery_release(lib$guard), add = TRUE)
    .recovery_swap(lib$pkg, lib$stage, lib$library, file.path(lib$guard, "backup"),
                   verify = function() {
                     # Fault injection: occupy the staging slot, so the new
                     # entry cannot move back and the backup cannot return.
                     dir.create(file.path(lib$stage, lib$pkg))
                     writeLines("blocker", file.path(lib$stage, lib$pkg, "blocker"))
                     FALSE
                   })
  }
  error <- tryCatch(suppressMessages(run()), error = identity)
  expect_s3_class(error, "error")
  expect_match(conditionMessage(error), "Rollback failed for dcPkg")
  kept <- .safety_preserved(conditionMessage(error))
  expect_identical(readLines(file.path(kept, lib$pkg, "content")), "old")
  expect_identical(normalizePath(dirname(kept), winslash = "/"),
                   normalizePath(lib$library, winslash = "/"))
  # The recovery directory itself is cleaned up; the backup survives outside it.
  expect_false(dir.exists(lib$guard))
})

test_that("a backup that cannot be moved keeps the recovery directory", {
  lib <- .safety_library()
  on.exit(unlink(lib$library, recursive = TRUE), add = TRUE)
  backup <- file.path(lib$guard, "backup")
  dir.create(backup)
  writeLines("old", file.path(backup, "content"))
  # Fault injection: the backup cannot be moved out (no such destination).
  expect_identical(.recovery_preserve(backup, near = file.path(lib$library, "missing")), backup)
  expect_true(file.exists(file.path(lib$guard, ".renvvv-keep")))
  expect_false(suppressMessages(.recovery_release(lib$guard)))
  expect_identical(readLines(file.path(backup, "content")), "old")
})

test_that("a failed publication rollback keeps its backups after recovery cleanup", {
  lib <- .safety_library()
  on.exit(unlink(lib$library, recursive = TRUE), add = TRUE)
  backup <- file.path(lib$guard, "backup-1")
  dir.create(backup)
  run <- function() {
    on.exit(.recovery_release(lib$guard), add = TRUE)
    .recovery_publish(file.path(lib$stage, lib$pkg), file.path(lib$library, lib$pkg),
                      file.rename, backup = backup, verify = function() FALSE)
  }
  # Fault injection: the published entry cannot be removed again, so the
  # backup cannot be put back.
  error <- tryCatch(with_mocked_bindings(
    suppressMessages(run()), .recovery_remove = function(path) FALSE
  ), error = identity)
  expect_s3_class(error, "error")
  expect_match(conditionMessage(error), "rollback was incomplete")
  kept <- .safety_preserved(conditionMessage(error))
  expect_identical(normalizePath(dirname(kept), winslash = "/"),
                   normalizePath(lib$library, winslash = "/"))
  expect_identical(readLines(file.path(kept, lib$pkg, "content")), "old")
  expect_false(dir.exists(lib$guard))
})

test_that("backups are kept even when the keep marker cannot be written", {
  lib <- .safety_library()
  on.exit(unlink(lib$library, recursive = TRUE), add = TRUE)
  # Fault injection: the recovery directory has gone, so neither the move
  # nor the marker file can succeed; the session record still keeps it.
  guard <- file.path(lib$library, "gone")
  backup <- file.path(guard, "backup")
  expect_identical(.recovery_preserve(backup, near = file.path(lib$library, "missing")), backup)
  expect_false(file.exists(file.path(guard, ".renvvv-keep")))
  local_mocked_bindings(.recovery_cleanup = function(dir) stop("must not clean up"))
  expect_false(suppressMessages(.recovery_release(guard)))
})

test_that("busy NFS stage cleanup cannot block or delete the next recovery", {
  skip_on_os("windows")
  root <- tempfile("renvvv-nfs-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  guard <- file.path(root, ".renvvv-recovery")
  dir.create(guard)
  busy <- ".nfs00000001"
  writeLines("open", file.path(guard, busy))
  old <- NULL
  # Model an open handle that NFS cannot unlink. Simulate another pass
  # acquiring the lock while cleanup of the previous stage is in progress.
  local_mocked_bindings(.recovery_cleanup = function(dir) {
    old <<- dir
    expect_true(file.exists(file.path(dir, busy)))
    expect_true(dir.create(guard, showWarnings = FALSE))
    writeLines("new owner", file.path(guard, "marker"))
    FALSE
  })
  expect_false(.recovery_release(guard))
  expect_identical(dirname(old), root)
  expect_true(startsWith(basename(old), ".renvvv-cleanup-"))
  expect_identical(readLines(file.path(guard, "marker")), "new owner")
  expect_true(file.exists(file.path(old, busy)))
})

test_that("a failed retirement never cleans the shared lock path", {
  skip_on_os("windows")
  root <- tempfile("renvvv-retire-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  # The directory disappeared before rename. Another worker could now
  # acquire the name, so a fallback unlink at that path would be unsafe.
  guard <- file.path(root, ".renvvv-recovery")
  local_mocked_bindings(.recovery_cleanup = function(dir) stop("unsafe fallback"))
  expect_false(suppressWarnings(.recovery_release(guard)))
})

test_that("staged recovery refuses to replace unrelated library entries", {
  sb <- .recovery_sandbox()
  record <- list(Package = "dcPkg", Version = "1.0", Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Repositories = list(CRAN = "file:///unused")), Packages = list(dcPkg = record))
  path <- file.path(sb$library, "dcPkg")
  recover <- function() .recovery_run(lock, sb$library, project = sb$project, replace = TRUE)
  writeLines("keep", path)
  expect_error(recover(), "Refusing to replace")
  expect_identical(readLines(path), "keep")
  unlink(path)
  dir.create(path)
  writeLines("keep", file.path(path, "notes"))
  expect_error(recover(), "Refusing to replace")
  desc <- file.path(path, "DESCRIPTION")
  writeLines(c("Package: other", "Built: R 4.4.0"), desc)
  expect_error(recover(), "Refusing to replace")
  expect_identical(readLines(file.path(path, "notes")), "keep")
  writeLines("Package: dcPkg", desc)
  expect_false(.recovery_package_destination(path, "dcPkg", repair = TRUE))
  writeLines(c("Package: dcPkg", "Built: R 4.4.0"), desc)
  expect_true(.recovery_package_destination(path, "dcPkg", repair = TRUE))
})

test_that("an installer-provided renv cannot shadow or redirect the project pin", {
  sb <- .recovery_sandbox()
  stage <- file.path(sb$root, "stage")
  pinned <- file.path(sb$library, "renv")
  cached <- file.path(sb$cache, "renv")
  for (path in c(stage, pinned, cached)) dir.create(path)
  writeLines("project", file.path(pinned, "marker"))
  writeLines("installer", file.path(cached, "marker"))
  entry <- file.path(stage, "renv")
  on.exit(.recovery_cleanup(stage), add = TRUE, after = FALSE)
  expect_true(.recovery_link(cached, entry))
  .recovery_stage_renv(stage, pinned)
  expect_identical(readLines(file.path(entry, "marker")), "project")
  expect_identical(list.files(cached), "marker")
  expect_identical(readLines(file.path(cached, "marker")), "installer")
  .recovery_stage_renv(stage, NULL)
  expect_true(.recovery_absent(entry))
  expect_identical(readLines(file.path(pinned, "marker")), "project")

  # Never remove an entry through a substituted library root.
  expect_true(.recovery_cleanup(stage))
  expect_true(.recovery_link(sb$library, stage))
  expect_error(.recovery_stage_renv(stage, cached), "Unsafe recovery staging library")
  expect_identical(readLines(file.path(pinned, "marker")), "project")
})
