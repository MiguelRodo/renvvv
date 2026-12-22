test_that("exact planning batches misses, retries only failures and rechecks reused archives", {
  skip_if_not(capabilities("libcurl"))
  sb <- .recovery_sandbox()
  wd <- setwd(sb$root)
  on.exit(setwd(wd))
  url <- "https://example.invalid"
  packages <- c("firstExample", "secondExample", "thirdExample")
  records <- stats::setNames(lapply(packages, function(pkg) {
    dir.create(pkg)
    writeLines(c(paste("Package:", pkg), "Version: 1.0",
                 paste0("Built: R ", getRversion(), "; ", R.version$platform, "; today; ", .Platform$OS.type)),
               file.path(pkg, "DESCRIPTION"))
    utils::tar(paste0(pkg, "_1.0.tar.gz"), pkg, compression = "gzip", tar = "internal")
    list(Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN")
  }), packages)
  lock <- list(R = list(Repositories = list(CRAN = url)), Packages = records)
  index <- cbind(Package = packages, Version = "1.0", Repository = url,
                 MD5sum = unname(tools::md5sum(paste0(packages, "_1.0.tar.gz"))))
  provider <- data.frame(name = "fixture", type = "source", origin = url, selected = TRUE, url = url)
  old <- options(renvvv.providers = function() list(providers = provider, indexes = list(fixture = index)),
                 renv.download.override = NULL, renv.download.headers = NULL, renvvv.provider.type = NULL)
  on.exit(options(old), add = TRUE)
  batches <- retries <- list()
  local_mocked_bindings(
    .binary_download = function(urls, paths) {
      batches <<- c(batches, list(basename(urls)))
      file.copy(basename(urls), paths)
      structure(1L, retvals = c(0L, 1L))
    },
    .policy_archive_download = function(url, path) {
      retries <<- c(retries, list(basename(url)))
      if (file.copy(basename(url), path, overwrite = TRUE)) 0L else 1L
    }
  )
  plan <- function() {
    dir <- tempfile()
    dir.create(dir)
    .policy_plan(lock, sb$library, "exact", TRUE, packages[3], dir)
  }
  expect_true(all(plan()$acquisition[packages[1:2]] == "binary"))
  expect_true(all(plan()$acquisition[packages[1:2]] == "binary"))
  expect_identical(batches, list(paste0(packages[1:2], "_1.0.tar.gz")))
  expect_identical(retries, list("secondExample_1.0.tar.gz"))
  key <- .binary_request(index[1, ], provider)$key
  writeLines("corrupt", .binary_transfers[[key]])
  expect_error(plan(), "checksum mismatch")
  expect_null(.binary_transfers[[key]])
})

test_that("libcurl transfers distinct files in one batch", {
  skip_if_not(capabilities("libcurl"))
  sb <- .recovery_sandbox()
  requests <- lapply(c("one", "two"), function(key) {
    path <- file.path(sb$root, key)
    writeLines(key, path)
    list(url = .recovery_file_url(path), key = key)
  })
  expect_equal(.binary_fetch(requests, "test"), 2L)
  expect_identical(vapply(requests, function(r) readLines(.binary_cached(r)), ""), c("one", "two"))
})

test_that("binary fallback explains transport failures without exposing the URL", {
  row <- c(Package = "fixture", Version = "1.0", Repository = "https://example.invalid")
  local_mocked_bindings(.policy_archive_download = function(...) {
    warning("URL 'https://private.invalid/file': status was 'Could not connect to server'")
    1L
  })
  messages <- capture_messages(.policy_archive(row, list(type = "source"), "test", tempdir()))
  expect_true(any(grepl("Could not connect", messages)))
  expect_false(any(grepl("private", messages)))
})

test_that("alternative planning identifies preserved pins and rejected versions", {
  records <- list(client = list(Source = "GitHub", Version = "1.0"),
                  helper = list(Source = "Repository", Version = "2.0"))
  plan <- list(records = records, requested = records, rejected = "helper")
  messages <- capture_messages(.restore_alternatives(plan, list(), names(records)))
  expect_true(any(grepl("client 1.0. Preserving the Git identity", messages)))
  expect_true(any(grepl("helper 2.0. Movement policy rejected", messages)))
})
