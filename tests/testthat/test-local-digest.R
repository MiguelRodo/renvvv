test_that("warm restores respect changed checksums at unchanged archive paths", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  cellar <- file.path(sb$project, "renv", "cellar")
  dir.create(cellar, recursive = TRUE)
  lock <- fx$cases$consistent
  lock$R$Repositories$CRAN <- .recovery_file_url(sb$root)
  lock$Packages <- lock$Packages[c("dcABefore", "dcZAfter")]
  lock$Packages$dcABefore$Source <- "Local"
  lock$Packages$dcABefore$Repository <- NULL
  lock$Packages$dcABefore$Path <- "./dcABefore_1.0.0.tar.gz"
  archives <- file.path(c(sb$project, cellar), paste0(names(lock$Packages), "_1.0.0.tar.gz"))
  for (pkg in names(lock$Packages)) {
    stopifnot(file.copy(file.path(fx$workspace, pkg), sb$root, recursive = TRUE))
  }
  build <- function(value) {
    old <- setwd(sb$root)
    on.exit(setwd(old))
    for (i in seq_along(archives)) {
      pkg <- names(lock$Packages)[i]
      writeLines(sprintf('fixture <- function() "%s"', value), file.path(pkg, "R", "fixture.R"))
      utils::tar(archives[i], pkg, compression = "gzip", tar = "internal")
    }
  }
  restore <- function() renv3_restore_exact(sb$project, sb$library, lock, prefer_binaries = FALSE)
  ordinary <- function(backend = "native", ...) renv3_restore(
    backend = backend, details = TRUE, prefer_binaries = FALSE,
    args_restore = list(project = sb$project, library = sb$library,
                        lockfile = lock, packages = "dcZAfter"), ...
  )
  for (value in c("first", "second")) {
    build(value)
    lock$Packages$dcABefore$SHA256 <- .policy_sha256(archives[1L])
    skip_if(is.null(lock$Packages$dcABefore$SHA256))
    lock$Packages$dcZAfter$MD5sum <- unname(tools::md5sum(archives[2L]))
    expect_identical(restore()$status, "complete")
    for (pkg in names(lock$Packages)) {
      expect_identical(.recovery_run_fixture(sb$library, pkg), value)
    }
  }
  expect_identical(restore()$attempts, 0L)
  path <- file.path(sb$library, "dcZAfter")
  status <- function() .status_source(path, lock$Packages$dcZAfter, lock)
  expect_identical(status(), "match")
  pin <- lock$Packages$dcZAfter
  lock$Packages$dcZAfter$MD5sum <- strrep("0", 32L)
  expect_identical(status(), "different")
  moved <- file.path(sb$root, basename(archives[2L]))
  stopifnot(file.rename(archives[2L], moved))
  expect_identical(status(), "different")
  expect_error(ordinary(prefer_cache = TRUE), "Locked repository checksums")
  expect_error(ordinary(relaxed = TRUE), "Locked repository checksums")
  expect_error(ordinary(transactional = TRUE), "transactional")
  expect_identical(ordinary(backend = NULL)$status, "failed")
  expect_identical(ordinary(prefer_cache = FALSE)$status, "failed")
  expect_identical(restore()$status, "partial")
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "second")
  lock$Packages$dcZAfter <- pin
  expect_identical(restore()$attempts, 0L)
  warm <- ordinary(backend = "pak", binary_policy = "exact_then_newer")
  expect_identical(warm$selected_backend, "native")
  expect_identical(warm$status, "complete")
  expect_identical(warm$attempts, 0L)

  # A repository build needs evidence for every locked digest.
  lock$Packages$dcZAfter$SHA256 <- .policy_sha256(moved)
  expect_identical(status(), "unverified")
  expect_identical(ordinary(prefer_cache = FALSE)$status, "failed")
  expect_identical(restore()$status, "partial")
  contrib <- file.path(sb$root, "src", "contrib")
  dir.create(contrib, recursive = TRUE)
  stopifnot(file.rename(moved, file.path(contrib, basename(moved))))
  expect_identical(ordinary(prefer_cache = FALSE)$status, "complete")
  expect_identical(status(), "match")
  expect_identical(restore()$attempts, 0L)
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "second")

  path <- file.path(sb$library, "dcABefore")
  pin <- lock$Packages$dcABefore
  pin$RemoteType <- "local"
  pin$RemoteUrl <- normalizePath(archives[1L], winslash = "/")
  expect_identical(.status_source(path, pin, lock), "match")
  pin$SHA256 <- strrep("0", 64L)
  expect_false(.status_source(path, pin, lock) == "match")
  lock$Packages$dcABefore$SHA256 <- pin$SHA256
  expect_error(restore(), "SHA256 checksum mismatch")
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "second")
})
