test_that("explicit policies require valid, complete names", {
  expect_error(renvvv_restore(binary_policy = "any"), "binary_policy")
  expect_error(renvvv_prewarm(binary_policy = "exact_or"), "binary_policy")
})

test_that("policy preserves Git pins, ABI and release channels", {
  built <- paste(paste("R", getRversion()), R.version$platform, "today", .Platform$OS.type, sep = "; ")
  desc <- c(Package = "abc", Version = "1.0", Built = built, RemoteType = "github",
            RemoteSha = strrep("a", 40), RemoteRepo = "abc", RemoteUsername = "owner")
  rec <- as.list(desc)
  expect_true(.policy_origin(desc, rec, NA_character_, NULL))
  desc["RemoteSha"] <- strrep("b", 40)
  expect_false(.policy_origin(desc, rec, NA_character_, NULL))
  desc <- c(Package = "abc", Version = "1.0", Built = built, Repository = "Bioconductor 3.20",
            git_branch = "RELEASE_3_20")
  rec <- list(Package = "abc", Version = "1.0", Source = "Bioconductor")
  repo <- "https://bioconductor.org/packages/3.20/bioc"
  expect_true(.policy_origin(desc, rec, repo, "3.20"))
  desc["git_branch"] <- "devel"
  expect_false(.policy_origin(desc, rec, repo, "3.20"))
  desc["Built"] <- sub(R.version$platform, "other", built, fixed = TRUE)
  expect_false(.policy_built(desc))
  desc <- c(Package = "abc", Version = "1.0-1", Built = built, RemoteType = "standard",
            RemoteRepos = "https://cloud.r-project.org", RemoteSha = "1.0-1")
  rec <- list(Package = "abc", Version = "1.0-1", Source = "Repository", Repository = "RSPM")
  ppm <- "https://packagemanager.posit.co/cran/"
  expect_true(.policy_origin(desc, rec, paste0(ppm, "latest"), NULL))
  expect_false(.policy_origin(desc, rec, paste0(ppm, "2024-01-01"), NULL))
  expect_false(.policy_origin(desc, rec, "https://other.example.org", NULL))
  desc["RemoteSha"] <- strrep("a", 40)
  expect_false(.policy_origin(desc, rec, paste0(ppm, "latest"), NULL))
  desc["RemoteType"] <- "github"
  expect_false(.policy_origin(desc, rec, paste0(ppm, "latest"), NULL))
  expect_false(.policy_origin(desc[names(desc) != "Built"], rec, paste0(ppm, "latest"), NULL))
})

test_that("real indexed binary, exact source, prewarm and offline cache preserve the lock", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  dir.create("procTest/R", recursive = TRUE)
  writeLines("export(value)", "procTest/NAMESPACE")
  repo <- file.path(sb$root, "repo", "src", "contrib")
  dir.create(repo, recursive = TRUE)
  writeLines(c("Package: procTest", "Version: 1.0",
               "Title: Policy Test", "Description: Policy fixture.",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: MIT"),
             "procTest/DESCRIPTION")
  writeLines("value <- function() '1.0'", "procTest/R/value.R")
  utils::tar(file.path(repo, "procTest_1.0.tar.gz"), "procTest", compression = "gzip", tar = "internal")
  if (Sys.info()[["sysname"]] == "Linux") {
    dir.create("builder")
    for (v in c("1.1", "1.3")) {
      d <- read.dcf("procTest/DESCRIPTION")
      d[1L, "Version"] <- v
      write.dcf(d, "procTest/DESCRIPTION")
      writeLines(paste("value <- function()", shQuote(v)), "procTest/R/value.R")
      expect_equal(system2(file.path(R.home("bin"), "R"),
                           c("CMD", "INSTALL", "-l", "builder", "procTest"),
                           stdout = FALSE, stderr = FALSE), 0L)
      setwd("builder")
      utils::tar(file.path(repo, paste0("procTest_", v, ".tar.gz")),
                 "procTest", compression = "gzip", tar = "internal")
      setwd("..")
    }
  }
  tools::write_PACKAGES(repo, type = "source", fields = "Built", latestOnly = FALSE)
  lock <- list(R = list(Version = as.character(getRversion()),
                        Repositories = list(CRAN = .recovery_file_url(file.path(sb$root, "repo")))),
               Packages = list(procTest = list(Package = "procTest", Version = "1.0",
                                              Source = "Repository", Repository = "CRAN")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  restore <- function(policy, target, type = NULL) {
    result <- renvvv_restore(args_restore = list(lockfile = path, library = target, project = sb$project),
                            binary_policy = policy, args_install = list(type = type), details = TRUE)
    result$packages[[1L]]
  }
  if (Sys.info()[["sysname"]] == "Linux") {
    # A prebuilt Linux archive under src/contrib still isn't source.
    binary_lock <- lock
    binary_lock$Packages$procTest$Version <- "1.1"
    renv::lockfile_write(binary_lock, path)
    binary_bytes <- tools::md5sum(path)
    miss <- restore("exact", sb$library, "source")
    expect_identical(miss$acquisition, "missing")
    expect_false(dir.exists(file.path(sb$library, "procTest")))
    expect_identical(tools::md5sum(path), binary_bytes)
    renv::lockfile_write(lock, path)

    direct <- list(project = sb$project, library = sb$library, type = "source",
                   repos = unlist(lock$R$Repositories))
    rejected <- suppressWarnings(renv3_install("procTest@1.1", args_install = direct, details = TRUE))
    expect_false(identical(rejected$status, "complete"))
    expect_false(dir.exists(file.path(sb$library, "procTest")))
    expect_false(dir.exists(file.path(renv::paths$cache(), "procTest")))

    # Simulate a native binary platform, using the actual indexed prebuilt
    # fixture for the only update permitted to reach renv.
    local({
      mixed <- lock
      mixed$Packages$gitPin <- list(Package = "gitPin", Version = "1.0", Source = "GitHub",
                                    RemoteUsername = "team", RemoteRepo = "gitPin", RemoteRef = "v1")
      mixed$Packages$client <- list(Package = "client", Version = "1.0", Source = "Repository",
                                    Requirements = "gitPin")
      target <- tempfile(tmpdir = sb$root)
      testthat::local_mocked_bindings(
        .provider_options = function(args, ...) options(renvvv.provider.type = args$type),
        .recovery_update = function(references, library, args, ...) {
          expect_identical(references, c(procTest = "procTest"))
          expect_identical(args$type, "binary")
          utils::untar(file.path(repo, "procTest_1.1.tar.gz"), exdir = library, tar = "internal")
          character()
        }
      )
      result <- renv3_update(backend = "native", details = TRUE, args_update = list(
        project = sb$project, library = target, lockfile = mixed, type = "binary"))
      expect_identical(result$status, "partial")
      expect_equal(sum(vapply(result$packages, function(row) row$outcome == "held_back", FALSE)), 2L)
      expect_identical(.pkg_installed_version("procTest", target), "1.1")
      expect_false(dir.exists(file.path(target, "gitPin")))
    })

    # Direct requests must fail before renv can follow a binary path as
    # source or fall back from a missing native binary pin to an archive.
    binary_path <- file.path("universe", "bin", "linux", "noble-x86_64", "4.6")
    dir.create(binary_path, recursive = TRUE)
    expect_true(file.copy(file.path(sb$root, "repo", "src"), binary_path, recursive = TRUE))
    direct <- list(project = sb$project, library = sb$library, type = "source",
                   repos = c(Test = .recovery_file_url(binary_path)))
    opts <- options(renv.config.ppm.enabled = TRUE)
    on.exit(options(opts), add = TRUE)
    for (ppm in c(TRUE, FALSE)) {
      options(renv.config.ppm.enabled = ppm)
      expect_error(renv3_install("procTest", args_install = direct), "supply a source repository")
    }
    options(opts)
    # The direct binary pin cannot fall back to an archived source even
    # though the repository advertises newer binary versions.
    index <- file.path(binary_path, "src", "contrib")
    archive <- file.path(index, "Archive", "procTest")
    dir.create(archive, recursive = TRUE)
    file <- "procTest_1.0.tar.gz"
    expect_true(file.rename(file.path(index, file), file.path(archive, file)))
    tools::write_PACKAGES(index, type = "source", fields = "Built")
    direct$type <- "binary"
    expect_error(renv3_install("procTest@1.0", args_install = direct), "binary-only")
    expect_false(dir.exists(file.path(sb$library, "procTest")))
    expect_false(dir.exists(file.path(renv::paths$cache(), "procTest")))

    # The source-only version must not be compiled when no binary matches.
    miss <- restore("exact", sb$library, "binary")
    expect_identical(miss$acquisition, "missing")
    expect_false(dir.exists(file.path(sb$library, "procTest")))
    row <- restore("exact_or_newer", sb$library, "binary")
    expect_identical(row$acquisition, "binary")
    expect_identical(row$actual_version, "1.1")
    expect_identical(row$outcome, "substituted")
    expect_identical(restore("exact_or_newer", sb$library)$acquisition, "installed")
  }
  row <- restore("exact", sb$library, "source")
  expect_identical(row$acquisition, "source")
  expect_identical(row$actual_version, "1.0")
  expect_identical(row$usability$loadability, "loadable")
  expect_true(file.rename(repo, paste0(repo, "-offline")))
  warm <- restore("exact_or_newer", file.path(sb$root, "second"))
  expect_identical(warm$actual_version, "1.0")
  expect_identical(warm$acquisition, "cache")
  expect_identical(warm$usability$loadability, "loadable")
  pre <- renvvv_prewarm(path, backend = "native", binary_policy = "exact", project = sb$project)
  expect_identical(pre$packages[[1L]]$acquisition, "cache")
  previous <- options(renv.config.cache.symlinks = FALSE)
  on.exit(options(previous), add = TRUE)
  pre <- renv3_prewarm(path, backend = "native", binary_policy = "exact", project = sb$project)
  expect_identical(pre$packages[[1L]]$acquisition, "cache")
  expect_identical(pre$attempts, 0L)
  expect_identical(tools::md5sum(path), before)
})

test_that("a verified external archive wins even if the locked source also exists", {
  skip_on_cran()
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if_not("sha256sum" %in% getNamespaceExports("tools") || nzchar(Sys.which("sha256sum")))
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  dir.create("testMirror/R", recursive = TRUE)
  writeLines(c("Package: testMirror", "Version: 1.0.0", "biocViews: Software",
               "Title: Policy Test", "Description: Policy fixture.",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: MIT"),
             "testMirror/DESCRIPTION")
  writeLines("export(value)", "testMirror/NAMESPACE")
  writeLines("value <- function() 1", "testMirror/R/value.R")
  for (d in c("source", "mirror")) dir.create(file.path(d, "src/contrib"), recursive = TRUE)
  filename <- "testMirror_1.0.0.tar.gz"
  utils::tar(file.path("source/src/contrib", filename), "testMirror", compression = "gzip", tar = "internal")
  tools::write_PACKAGES("source/src/contrib", type = "source")
  dir.create("builder")
  expect_equal(system2(file.path(R.home("bin"), "R"),
                       c("CMD", "INSTALL", "-l", "builder", "testMirror"),
                       stdout = FALSE, stderr = FALSE), 0L)
  setwd("builder")
  writeLines("binary", "testMirror/transport")
  archive <- file.path(sb$root, "mirror/src/contrib", filename)
  utils::tar(archive, "testMirror", compression = "gzip", tar = "internal")
  setwd("..")
  source_url <- .recovery_file_url(file.path(sb$root, "source"))
  index <- read.dcf("builder/testMirror/DESCRIPTION")
  index <- cbind(index, BinaryOrigin = source_url, SHA256 = .policy_sha256(archive))
  write.dcf(index, "mirror/src/contrib/PACKAGES")
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = source_url)),
               Packages = list(testMirror = list(Package = "testMirror", Version = "1.0.0",
                                                  Source = "Repository", Repository = "CRAN")))
  lock$Bioconductor <- list(Version = "3.20")
  prior <- c(BioCsoft = "file:///unrelated")
  opt <- options(renv.bioconductor.version = "3.19", renv.bioconductor.repos = prior,
                 renvvv.cli.progress = file.path(sb$root, "progress"),
                 renv.settings.bioconductor.version = "3.18",
                 renvvv.providers = function() renvvv_providers(
    repos = c(CRAN = source_url), profile = "custom",
    urls = .recovery_file_url(file.path(sb$root, "mirror"))))
  on.exit(options(opt), add = TRUE)
  request <- function(lib) {
    renvvv_restore(args_restore = list(lockfile = lock, project = sb$project, library = lib),
                   binary_policy = "exact", details = TRUE)$packages[[1L]]
  }
  expect_identical(request(sb$library)$acquisition, "binary")
  progress <- readLines(getOption("renvvv.cli.progress"))
  expect_true(any(grepl("Loading binary provider index", progress)))
  expect_true(any(grepl("Acquiring and verifying binary archives", progress)))
  expect_true(any(grepl("binary archives verified 1", progress)))
  expect_false(any(grepl("file://", progress)))
  expect_true(file.exists(file.path(sb$library, "testMirror/transport")))
  expect_identical(getOption("renv.bioconductor.version"), "3.19")
  expect_identical(getOption("renv.settings.bioconductor.version"), "3.18")
  expect_identical(getOption("renv.bioconductor.repos"), prior)
  expect_true(file.rename("mirror", "offline"))
  expect_identical(request("other")$acquisition, "cache")
  expect_true(file.exists("other/testMirror/transport"))

  # Metadata alone cannot prove the archive loads. With a fresh cache,
  # install a broken build from a separate mirror and recover from source.
  Sys.setenv(RENV_PATHS_CACHE = file.path(sb$root, "fresh-cache"))
  dir.create("broken/src/contrib", recursive = TRUE)
  # Two independent packages should keep their original acquisition.
  # A client of the broken package should still use its selected archive.
  for (pkg in c("testBinary", "testSource", "testClient")) {
    dir.create(file.path(pkg, "R"), recursive = TRUE)
    desc <- read.dcf("testMirror/DESCRIPTION")
    desc[1L, "Package"] <- pkg
    if (pkg == "testClient") desc <- cbind(desc, Imports = "testMirror, testBinary")
    write.dcf(desc, file.path(pkg, "DESCRIPTION"))
    writeLines(c("export(value)", if (pkg == "testClient") "importFrom(testMirror, value)"),
               file.path(pkg, "NAMESPACE"))
    if (pkg != "testClient") writeLines("value <- function() 1", file.path(pkg, "R/value.R"))
    lock$Packages[[pkg]] <- list(Package = pkg, Version = "1.0.0",
                                 Source = "Repository", Repository = "CRAN")
    name <- paste0(pkg, "_1.0.0.tar.gz")
    if (pkg == "testSource") {
      utils::tar(file.path("source/src/contrib", name), pkg, compression = "gzip", tar = "internal")
      next
    }
    expect_equal(system2(file.path(R.home("bin"), "R"),
                         c("CMD", "INSTALL", "-l", "builder", pkg),
                         stdout = FALSE, stderr = FALSE), 0L)
    setwd("builder")
    target <- file.path(sb$root, "broken/src/contrib", name)
    utils::tar(target, pkg, compression = "gzip", tar = "internal")
    built <- read.dcf(file.path(pkg, "DESCRIPTION"))
    write.dcf(cbind(built, BinaryOrigin = source_url, SHA256 = .policy_sha256(target)),
              file.path(sb$root, "broken/src/contrib/PACKAGES"), append = TRUE)
    cat("\n", file = file.path(sb$root, "broken/src/contrib/PACKAGES"), append = TRUE)
    setwd("..")
  }
  tools::write_PACKAGES("source/src/contrib", type = "source")
  setwd("builder")
  writeLines("stop('unloadable test build')", "testMirror/R/testMirror")
  broken <- file.path(sb$root, "broken/src/contrib", filename)
  utils::tar(broken, "testMirror", compression = "gzip", tar = "internal")
  setwd("..")
  index[1L, "SHA256"] <- .policy_sha256(broken)
  write.dcf(index, "broken/src/contrib/PACKAGES", append = TRUE)
  options(renvvv.providers = function() renvvv_providers(
    repos = c(CRAN = source_url), profile = "custom",
    urls = .recovery_file_url(file.path(sb$root, "broken"))))
  rows <- renvvv_restore(args_restore = list(lockfile = lock, project = sb$project,
                                            library = "recovered"),
                         binary_policy = "exact", details = TRUE)$packages
  names(rows) <- vapply(rows, `[[`, "", "package")
  for (pkg in c("testBinary", "testSource", "testClient")) {
    row <- rows[[pkg]]
    expect_identical(row$acquisition, if (pkg == "testSource") "source" else "binary")
    expect_identical(row$recovery$publication, "installed")
    expect_identical(row$usability$loadability, "loadable")
  }
  fallback <- rows$testMirror
  # One failed binary and one locked source, regardless of dependent count.
  expect_identical(fallback$attempts, 2L)
  expect_identical(fallback$acquisition, "source")
  expect_identical(fallback$usability$loadability, "loadable")
  expect_false(file.exists("recovered/testMirror/transport"))
})

test_that("development restores a pinned Git revision after its branch moves", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  remote <- .recovery_git_fixture()
  remote$advance()
  lock <- list(
    R = list(Version = as.character(getRversion()),
             Repositories = list(CRAN = "file:///nonexistent-renvvv-repo")),
    Packages = list(dcRemote = list(
      Package = "dcRemote", Version = "1.0.0", Source = "git", RemoteType = "git",
      RemoteUrl = remote$url, RemoteSha = remote$first
    ))
  )
  result <- renvvv_restore(
    args_restore = list(lockfile = lock, project = sb$project, library = sb$library),
    binary_policy = "exact_or_newer", details = TRUE
  )
  expect_identical(result$status, "complete")
  expect_identical(result$packages[[1L]]$origin, remote$first)
  expect_identical(.recovery_run_fixture(sb$library, "dcRemote"), "A")
})

test_that("historical repository labels are mapped within the locked release", {
  sb <- .recovery_sandbox()
  ppm <- "https://packagemanager.posit.co/cran/latest"
  bioc <- "https://bioconductor.org/packages/3.16/"
  container <- paste0(bioc, "container-binaries/bioconductor_docker")
  lock <- list(
    R = list(Repositories = list(PPM = ppm, BioCcontainers = container)),
    Bioconductor = list(Version = "3.16"),
    Packages = list(
      digest = list(Package = "digest", Version = "0.6.31", Source = "Repository", Repository = "RSPM"),
      tool = list(Package = "tool", Version = "1.0", Source = "Repository",
                  Repository = "https://p3m.dev/cran/__linux__/jammy/latest"),
      flowCore = list(Package = "flowCore", Version = "2.10.0", Source = "Bioconductor"),
      cytolib = list(Package = "cytolib", Version = "2.10.1", Source = "Repository",
                     Repository = "BioCcontainers"),
      ALL = list(Package = "ALL", Version = "1.40.0", Source = "Bioconductor",
                 git_url = "https://git.bioconductor.org/packages/data/experiment/ALL"),
      foreign = list(Package = "foreign", Version = "1.0", Source = "Repository",
                     Repository = "CRAN", RemoteRepos = "https://elsewhere.invalid")
    )
  )
  plan <- function() .policy_plan(lock, sb$library, "exact_or_newer", FALSE, character(), sb$root)
  selected <- plan()
  expect_identical(unname(selected$repo_of[c("digest", "tool")]), rep(ppm, 2))
  expect_identical(unname(selected$repo_of[c("flowCore", "cytolib")]), rep(paste0(bioc, "bioc"), 2))
  expect_identical(selected$repo_of[["ALL"]], paste0(bioc, "data/experiment"))
  expect_identical(selected$blocked, "foreign")
  lock$Bioconductor$Version <- "3.15"
  expect_true("cytolib" %in% plan()$blocked)
  lock$Bioconductor$Version <- "devel"
  expect_error(plan(), "Invalid Bioconductor")
  lock$Bioconductor <- NULL
  lock$Packages$digest$Version <- "../unsafe"
  expect_error(plan(), "Invalid locked package")
})

test_that("legacy Package Manager labels resolve only on the public CRAN stream", {
  sb <- .recovery_sandbox()
  legacy <- "https://packagemanager.rstudio.com/cran/latest"
  lock <- list(R = list(Repositories = list(CRAN = legacy)), Packages = list(
    digest = list(Package = "digest", Version = "0.6.31", Source = "Repository", Repository = "RSPM"),
    glue = list(Package = "glue", Version = "1.6.2", Source = "Repository", Repository = "PPM")
  ))
  plan <- function() .policy_plan(lock, sb$library, "exact_or_newer", FALSE, character(), sb$root)
  expect_identical(unname(plan()$repo_of), rep(legacy, 2))
  lock$R$Repositories <- list(PPM = legacy)
  lock$Packages$glue$Repository <- "CRAN"
  expect_identical(unname(plan()$repo_of), rep(legacy, 2))
  for (url in c("https://packagemanager.rstudio.com/all/latest",
                "https://packagemanager.rstudio.com/cran/2024-01-01",
                "https://packagemanager.rstudio.co/cran/latest",
                "https://packagemanager.example.org/cran/latest")) {
    lock$R$Repositories <- list(PPM = url)
    expect_true(all(is.na(plan()$repo_of)), info = url)
  }
  cloud <- "https://cloud.r-project.org"
  lock$R$Repositories <- list(REPO_NAME = cloud)
  expect_identical(unname(plan()$repo_of), rep(cloud, 2))
  lock$R$Repositories$other <- "https://elsewhere.invalid"
  expect_true(all(is.na(plan()$repo_of)))
  lock$R$Repositories <- list(REPO_NAME = "https://p3m.dev/cran/__linux__/jammy/latest")
  expect_true(all(is.na(plan()$repo_of)))
})

test_that("dependency bounds and repository overrides restrict installed package reuse", {
  sb <- .recovery_sandbox()
  repo <- "https://cloud.r-project.org"
  lock <- list(R = list(Repositories = list(CRAN = repo)), Packages = list(
    policyClient = list(Package = "policyClient", Version = "1.0", Source = "Repository",
                        Repository = "CRAN", Imports = "policyDep (<= 1.1)"),
    policyDep = list(Package = "policyDep", Version = "1.0", Source = "Repository",
                     Repository = "CRAN")
  ))
  path <- file.path(sb$library, "policyDep")
  dir.create(path)
  put <- function(version, requires) {
    writeLines(c("Package: policyDep", paste("Version:", version),
                 paste("Depends:", requires),
                 paste("Built: R", paste(getRversion(), R.version$platform, "today",
                                         .Platform$OS.type, sep = "; ")),
                 "RemoteType: standard", "RemoteRepos: https://packagemanager.posit.co/cran/latest"),
               file.path(path, "DESCRIPTION"))
  }
  plan <- function() .policy_plan(lock, sb$library, "exact_or_newer", FALSE, "policyDep", sb$root)
  put("1.1", "R (>= 4.0)")
  expect_identical(plan()$acquisition[["policyDep"]], "installed")
  put("1.2", "R")
  expect_identical(plan()$acquisition[["policyDep"]], "source")
  put("1.1", "R (>= 99.0)")
  expect_identical(plan()$acquisition[["policyDep"]], "source")
  put("1.1", "unlockedPackage")
  expect_identical(plan()$acquisition[["policyDep"]], "source")
  old <- options(renvvv.provision.allowed_repos = repo)
  on.exit(options(old), add = TRUE)
  expect_identical(unname(plan()$repositories), repo)
  options(renvvv.provision.allowed_repos = "file:///other")
  expect_error(plan(), "exclude a locked package origin")
})

test_that("unavailable archives fall through but a checksum mismatch is fatal", {
  sb <- .recovery_sandbox()
  root <- .recovery_file_url(sb$root)
  provider <- data.frame(name = "extra", type = "source", origin = root, url = root, selected = TRUE)
  record <- list(Package = "probe", Version = "1.0")
  row <- c(Repository = root, Package = "probe", Version = "1.0", File = "../unsafe.tar.gz")
  expect_null(.policy_archive(row, provider, "test", sb$root))
  row["File"] <- "missing.tar.gz"
  mirror <- list(providers = provider, indexes = list(extra = rbind(row)), user_agent = "test")
  expect_null(suppressWarnings(.policy_binary(record, root, mirror, function(v) TRUE,
                                              function(d) TRUE, sb$root, NULL)))
  writeLines("not an archive", file.path(sb$root, "missing.tar.gz"))
  row["MD5sum"] <- strrep("0", 32)
  mirror$indexes$extra <- rbind(row)
  expect_error(.policy_binary(record, root, mirror, function(v) TRUE, function(d) TRUE,
                              sb$root, NULL), "checksum mismatch")
  expect_null(.policy_binary(record, "https://unrelated.example.org", mirror, function(v) TRUE,
                             function(d) TRUE, sb$root, NULL))
  if (!is.null(.policy_sha256(file.path(sb$root, "missing.tar.gz")))) {
    row["SHA256"] <- strrep("0", 64)
    expect_error(.policy_archive(row, provider, "test", sb$root), "checksum mismatch")
  }
  native <- .policy_backend(list(selected = "pak"))
  expect_identical(native$selected, "native")
  expect_match(native$reason, "archive paths")
})

test_that("excluding Git leaves pins skipped without consulting the remote", {
  sb <- .recovery_sandbox()
  lock <- list(R = list(Repositories = list(CRAN = "file:///unused")),
               Packages = list(locked = list(Package = "locked", Version = "1.0",
                                             Source = "GitHub", RemoteType = "github",
                                             RemoteUsername = "org", RemoteRepo = "locked",
                                             RemoteSha = strrep("a", 40))))
  result <- renvvv_restore(skip = "locked", binary_policy = "exact", details = TRUE,
                           args_restore = list(project = sb$project, library = sb$library, lockfile = lock))
  expect_identical(result$packages[[1L]]$acquisition, "skipped")
  expect_identical(result$attempts, 0L)
  lock$Packages$locked$RemoteSha <- NULL
  missing <- renvvv_restore(binary_policy = "exact_or_newer", details = TRUE,
                            args_restore = list(project = sb$project, library = sb$library,
                                                lockfile = lock))
  expect_identical(missing$status, "failed")
  expect_identical(missing$packages[[1L]]$acquisition, "missing")
  expect_identical(missing$attempts, 0L)
})

test_that("binary-only restores withhold clients of missing binaries before renv resolves the graph", {
  skip_on_cran()
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  repo <- file.path(sb$root, "repo", "src", "contrib")
  dir.create(repo, recursive = TRUE)
  dir.create("builder")
  marker <- file.path(sb$root, "source-built")
  packages <- c("binDep", "binClient", "binOther")
  for (pkg in packages) {
    dir.create(file.path(pkg, "R"), recursive = TRUE)
    writeLines(c(paste("Package:", pkg), "Version: 1.0", "Title: Binary Fixture",
                 "Description: Binary fixture.", "License: CC0", "Author: Fixture",
                 "Maintainer: Fixture <fixture@example.invalid>",
                 if (pkg == "binClient") "Imports: binDep"), file.path(pkg, "DESCRIPTION"))
    writeLines(c("export(fixture)", if (pkg == "binClient") "import(binDep)"),
               file.path(pkg, "NAMESPACE"))
    writeLines("fixture <- function() 'ready'", file.path(pkg, "R", "fixture.R"))
    expect_equal(system2(file.path(R.home("bin"), "R"),
                         c("CMD", "INSTALL", "-l", "builder", pkg),
                         stdout = FALSE, stderr = FALSE), 0L)
    if (pkg == "binDep") {
      cat(sprintf("file.create('%s')\n", marker), file = file.path(pkg, "R", "fixture.R"), append = TRUE)
    } else setwd("builder")
    utils::tar(file.path(repo, paste0(pkg, "_1.0.tar.gz")), pkg, compression = "gzip", tar = "internal")
    setwd(sb$root)
  }
  tools::write_PACKAGES(repo, type = "source", fields = "Built")
  records <- stats::setNames(lapply(packages, function(pkg) {
    list(Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN")
  }), packages)
  records$binClient$Requirements <- "binDep"
  lock <- list(R = list(Version = as.character(getRversion()),
                        Repositories = list(CRAN = .recovery_file_url("repo"))), Packages = records)
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  result <- renv3_restore(args_restore = list(project = sb$project, library = sb$library),
                          binary_policy = "exact", args_install = list(type = "binary"), details = TRUE)
  expect_identical(result$status, "partial")
  expect_identical(.recovery_run_fixture(sb$library, "binOther"), "ready")
  expect_false(any(dir.exists(file.path(sb$library, c("binDep", "binClient")))))
  expect_false(file.exists(marker))
  expect_false(dir.exists(file.path(renv::paths$cache(), "binDep")))
  expect_identical(tools::md5sum(path), before)
})
