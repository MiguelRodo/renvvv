test_that("empty platform requires an inspected package without native code", {
  desc <- c(Package = "fixture", Version = "1.0", NeedsCompilation = "yes",
            Built = paste0("R ", getRversion(), "; ; today; ", .Platform$OS.type))
  plain <- c("DESCRIPTION", "Meta/package.rds", "R/fixture.rdb")
  expect_false(.policy_built(desc))
  expect_true(.policy_built(desc, plain))
  for (unsafe in c("libs/fixture.so", "lib.dll", "other/code.dylib", "bin/tool", "../outside")) {
    expect_false(.policy_built(desc, c(plain, unsafe)))
  }
  desc["Built"] <- sub("; ;", "; other-platform;", desc["Built"])
  expect_false(.policy_built(desc, plain))
})

test_that("platform-free verification checks installed and archived contents", {
  root <- tempfile()
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE))
  old <- setwd(root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  dir.create("fixture/Meta", recursive = TRUE)
  dir.create("download")
  writeLines(c("Package: fixture", "Version: 1.0", "NeedsCompilation: yes",
               paste0("Built: R ", getRversion(), "; ; today; ", .Platform$OS.type),
               "RemoteRepos: https://cloud.r-project.org"), "fixture/DESCRIPTION")
  saveRDS(list(), "fixture/Meta/package.rds")
  desc <- read.dcf("fixture/DESCRIPTION")[1L, ]
  check <- function() .policy_origin(desc, list(Package = "fixture"),
                                    "https://cloud.r-project.org", NULL, "fixture")
  row <- c(Package = "fixture", Version = "1.0", Repository = .recovery_file_url(root),
           File = "fixture.tar.gz")
  archive <- function() {
    utils::tar("fixture.tar.gz", "fixture", compression = "gzip", tar = "internal")
    .policy_archive(row, list(type = "source"), getOption("HTTPUserAgent"), "download")
  }
  expect_null(.policy_installed_files(NULL))
  expect_null(.policy_installed_files("absent"))
  expect_true(check())
  if (.Platform$OS.type == "unix") {
    expect_true(file.symlink("DESCRIPTION", "fixture/extra"))
    expect_false(check())
    unlink("fixture/extra")
  }
  if (nzchar(Sys.which("zip"))) {
    row["File"] <- "fixture.zip"
    inspect_zip <- function() {
      utils::zip("fixture.zip", "fixture", flags = "-qr", zip = Sys.which("zip"))
      .policy_archive(row, list(type = "win.binary"), getOption("HTTPUserAgent"), "download")
    }
    expect_identical(inspect_zip()$desc, desc)
    writeLines("other package", "other")
    utils::zip("fixture.zip", "other", flags = "-q", zip = Sys.which("zip"))
    expect_null(inspect_zip())
    row["File"] <- "fixture.tar.gz"
  }
  expect_identical(archive()$desc, desc)
  dir.create("fixture/libs")
  writeLines("not loadable", "fixture/libs/fixture.so")
  expect_false(check())
  expect_null(archive())
})
