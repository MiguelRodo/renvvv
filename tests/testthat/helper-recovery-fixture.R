# Deterministic local repository fixture, ported from
# MiguelRodo/DevContainerFeatures#333 (test/_global/renv-cache-recovery/fixture.R).
# Built once per test session; each case is a lockfile list.

.recovery_fixture_env <- new.env(parent = emptyenv())

.recovery_fixture <- function(wide = FALSE) {
  key <- if (wide) "wide" else "narrow"
  if (!is.null(.recovery_fixture_env[[key]])) return(.recovery_fixture_env[[key]])
  if (!nzchar(Sys.which("gcc")) && !nzchar(Sys.which("cc")) &&
      .Platform$OS.type != "windows") {
    testthat::skip("A C compiler is required for the recovery fixture")
  }
  workspace <- normalizePath(tempfile("renvvv-fixture-"), winslash = "/", mustWork = FALSE)
  dir.create(workspace)
  old <- setwd(workspace)
  on.exit(setwd(old))
  contrib <- file.path(workspace, "repo", "src", "contrib")
  archive <- file.path(contrib, "Archive", "dcDep")
  dir.create(archive, recursive = TRUE)
  repo <- .recovery_file_url(file.path(workspace, "repo"))
  imports_by_package <- list()
  make <- function(name, version = "1.0.0", imports = NULL, c_body = NULL,
                   directory = contrib, linking = NULL, r_extra = NULL, suggests = NULL,
                   remotes = NULL) {
    dir.create(file.path(name, "R"), recursive = TRUE, showWarnings = FALSE)
    writeLines(c(
      paste("Package:", name), paste("Version:", version),
      "Title: Test Fixture", "Description: Synthetic provisioning fixture.",
      "Author: Fixture Author",
      "Maintainer: Fixture Author <fixture@example.invalid>", "License: CC0",
      if (!is.null(imports)) paste("Imports:", paste(imports, collapse = ", ")),
      if (!is.null(suggests)) paste("Suggests:", suggests),
      if (!is.null(remotes)) paste("Remotes:", remotes),
      if (!is.null(linking)) paste("LinkingTo:", paste(linking, collapse = ", "))
    ), file.path(name, "DESCRIPTION"))
    dep <- sub(" .*", "", imports)
    imports_by_package[[name]] <<- c(dep, sub(" .*", "", linking))
    writeLines(c("export(fixture)", if (length(dep)) paste0("import(", dep, ")"),
                 if (!is.null(c_body)) paste0("useDynLib(", name, ")")),
               file.path(name, "NAMESPACE"))
    body <- if (!is.null(c_body)) {
      '.Call("fixture_version")'
    } else if (length(dep)) {
      sprintf('{ %s; "%s" }', paste(paste0(dep, "::fixture()"), collapse = "; "), version)
    } else {
      shQuote(version)
    }
    writeLines(c(paste("fixture <- function()", body), r_extra),
               file.path(name, "R", "fixture.R"))
    if (!is.null(c_body)) {
      dir.create(file.path(name, "src"), showWarnings = FALSE)
      writeLines(c("#include <Rinternals.h>", c_body), file.path(name, "src", "fixture.c"))
    }
    status <- system2(file.path(R.home("bin"), "R"),
                      c("CMD", "build", "--no-build-vignettes", name),
                      stdout = FALSE, stderr = FALSE)
    stopifnot(status == 0L)
    tarball <- paste0(name, "_", version, ".tar.gz")
    stopifnot(file.rename(tarball, file.path(directory, tarball)))
  }
  for (v in c("1.0.0", "2.0.0")) {
    make("dcDep", v,
         c_body = sprintf('SEXP fixture_version(void) { return mkString("%s"); }', v),
         directory = if (v == "1.0.0") archive else contrib)
  }
  make("dcABefore")
  make("dcZAfter")
  make("dcLeft", imports = "dcDep (== 1.0.0)")
  make("dcRight", imports = "dcDep (== 2.0.0)")
  make("pak")
  make("dcPakClient", imports = "pak (== 1.0.0)")
  make("dcPakIndependent")
  make("dcBlocked", imports = "dcMissing")
  make("dcBroken", c_body = '#error "intentional fixture compilation failure"')
  make("dcLeftUser", imports = "dcLeft")
  make("dcLinker", linking = "dcDep (== 1.0.0)")
  make("dcProbe", r_extra = c(
    ".onLoad <- function(lib, pkg) {",
    "  marker <- Sys.getenv('DC_PROBE_MARKER')",
    "  origin <- read.dcf(file.path(lib, pkg, 'DESCRIPTION'), c('RemoteRepos', 'Repository'))",
    "  if (nzchar(marker)) cat(origin, '\\n', file = marker, append = TRUE)",
    "}"
  ))
  make("dcProbeUser", imports = "dcProbe (>= 1.0.0)")
  make("dcSuggests", suggests = "dcProbe", remotes = "dcProbe@1.0.0")
  make("dcMixed", imports = "dcProbe (>= 1.0.0)", linking = "dcDep (== 1.0.0)")
  shared <- sprintf("dcShare%02d", seq_len(8L))
  if (wide) {
    for (pkg in shared) make(pkg, imports = "dcDep (>= 2.0.0)")
    make("dcOther")
    make("dcOtherBad", imports = "dcOther (>= 2.0.0)")
    make("dcOverlap", imports = c("dcDep (== 1.0.0)", "dcOther (>= 2.0.0)"))
    make("dcBlockedBoth", imports = c("dcLeft", "dcOtherBad"))
    make("dcGoodBoth", imports = c("dcDep (== 2.0.0)", "dcOther (>= 1.0.0)"))
  }
  tools::write_PACKAGES(contrib, type = "source")

  lock <- function(pkgs, dep_version = "2.0.0") {
    records <- stats::setNames(lapply(pkgs, function(pkg) {
      deps <- imports_by_package[[pkg]]
      list(Package = pkg, Version = if (pkg == "dcDep") dep_version else "1.0.0",
           Source = "Repository", Repository = "CRAN",
           Requirements = if (length(deps)) deps else "R")
    }), pkgs)
    list(R = list(Version = as.character(getRversion()),
                  Repositories = list(CRAN = repo)),
         Packages = records)
  }
  consistent <- c("dcABefore", "dcDep", "dcRight", "dcZAfter")
  cases <- list(
    consistent = lock(consistent),
    incompatible = lock(c(consistent, "dcLeft")),
    failures = lock(c("dcABefore", "dcMissing", "dcBlocked", "dcBroken", "dcZAfter")),
    left = lock(c("dcDep", "dcLeft"), "1.0.0"),
    right = lock(c("dcDep", "dcRight")),
    project_pak = lock(c("pak", "dcPakClient", "dcPakIndependent")),
    policy = lock(c("dcABefore", "dcDep", "dcRight", "dcLeft", "dcLeftUser", "dcLinker",
                    "dcProbe", "dcProbeUser", "dcMixed", "dcMissing")),
    build_policy = lock(c("dcDep", "dcLeft", "dcLeftUser", "dcLinker", "dcProbe",
                          "dcProbeUser", "dcMixed"))
  )
  cases$unavailable <- lock("dcABefore")
  cases$unavailable$Packages$dcABefore$Version <- "9.0.0"
  cases$policy$Packages$dcABefore$Version <- "9.0.0"
  if (wide) {
    cases$shared <- lock(c("dcDep", "dcLeft", shared))
    cases$multiple <- lock(c("dcDep", "dcLeft", "dcOther", "dcOtherBad", "dcOverlap",
                             "dcBlockedBoth", "dcGoodBoth", shared))
  }
  value <- list(workspace = workspace, repo = repo, cases = cases)
  .recovery_fixture_env[[key]] <- value
  value
}

.recovery_file_url <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (grepl("^[A-Za-z]:", path)) paste0("file:///", path) else paste0("file://", path)
}

# A private renv cache, library and project, restored on exit of `env`.
.recovery_sandbox <- function(env = parent.frame(), cache = NULL) {
  root <- tempfile("renvvv-recovery-")
  stopifnot(dir.create(root, mode = "0700"))
  # Resolve macOS /var aliases and Windows short names once the path exists.
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  dir.create(file.path(root, "library"))
  dir.create(file.path(root, "project"))
  if (is.null(cache)) {
    cache <- file.path(root, "cache")
    dir.create(cache)
  }
  vars <- c("RENV_PATHS_CACHE", "RENV_PATHS_ROOT", "RENV_CONFIG_PAK_ENABLED",
            "PKG_CACHE_DIR", "R_PKG_CACHE_DIR", "RENV_PATHS_SANDBOX",
            "RENV_CONFIG_CACHE_ENABLED", "DC_PROBE_MARKER")
  old <- Sys.getenv(vars, unset = NA)
  Sys.setenv(RENV_PATHS_CACHE = cache, RENV_PATHS_ROOT = file.path(root, "root"),
             PKG_CACHE_DIR = file.path(root, "pak"), R_PKG_CACHE_DIR = file.path(root, "pak"),
             RENV_PATHS_SANDBOX = file.path(root, "sandbox"),
             RENV_CONFIG_CACHE_ENABLED = "TRUE")
  Sys.unsetenv("RENV_CONFIG_PAK_ENABLED")
  cleanup <- function() {
    Sys.unsetenv(names(old)[is.na(old)])
    if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))
    unlink(root, recursive = TRUE)
  }
  # Last in, first out, so nested sandboxes restore the right variables.
  do.call(on.exit, list(as.call(list(cleanup)), add = TRUE, after = FALSE), envir = env)
  list(root = root, library = file.path(root, "library"),
       project = file.path(root, "project"), cache = cache)
}

# Load a namespace from `library` only, in a fresh process; returns fixture() or NA.
.recovery_run_fixture <- function(library, package) {
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script))
  writeLines(c(
    "a <- commandArgs(TRUE); .libPaths(a[1])",
    "cat(tryCatch(getExportedValue(a[2], 'fixture')(), error = function(e) 'ERROR'))"
  ), script)
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
                                  c("--vanilla", shQuote(script), shQuote(library), package),
                                  stdout = TRUE, stderr = FALSE))
  out <- paste(out, collapse = "")
  if (identical(out, "ERROR") || !nzchar(out)) NA_character_ else out
}

# Two repositories for update recovery: `old` serves 1.0.0 releases, `new`
# serves upgrades, including a deliberately broken one.
.recovery_update_fixture <- function(repository = NULL) {
  if (is.null(repository) && !is.null(.recovery_fixture_env$update)) return(.recovery_fixture_env$update)
  workspace <- normalizePath(tempfile("renvvv-update-"), winslash = "/", mustWork = FALSE)
  dir.create(workspace)
  old <- setwd(workspace)
  on.exit(setwd(old))
  build <- function(repo, name, version, imports = NULL, broken = FALSE) {
    contrib <- file.path(workspace, repo, "src", "contrib")
    dir.create(contrib, recursive = TRUE, showWarnings = FALSE)
    src <- file.path(workspace, "src", repo, name)
    unlink(src, recursive = TRUE)
    dir.create(file.path(src, "R"), recursive = TRUE)
    writeLines(c(paste("Package:", name), paste("Version:", version),
                 "Title: Update Fixture", "Description: Synthetic update fixture.",
                 if (!is.null(repository)) paste("Repository:", repository),
                 "Author: Fixture Author",
                 "Maintainer: Fixture Author <fixture@example.invalid>", "License: CC0",
                 if (!is.null(imports)) paste("Imports:", imports)),
               file.path(src, "DESCRIPTION"))
    writeLines(c("export(fixture)", if (broken) paste0("useDynLib(", name, ")")),
               file.path(src, "NAMESPACE"))
    writeLines(paste0("fixture <- function() ", shQuote(version)), file.path(src, "R", "f.R"))
    if (broken) {
      dir.create(file.path(src, "src"))
      writeLines('#error "intentional fixture compilation failure"', file.path(src, "src", "f.c"))
    }
    stopifnot(system2(file.path(R.home("bin"), "R"),
                      c("CMD", "build", "--no-build-vignettes", shQuote(src)),
                      stdout = FALSE, stderr = FALSE) == 0L)
    tarball <- paste0(name, "_", version, ".tar.gz")
    stopifnot(file.rename(tarball, file.path(contrib, tarball)))
    file.path(contrib, tarball)
  }
  for (pkg in c("dcUp", "dcFail", "dcStay", "dcNew", "dcBase", "dcWant", "dcSkipped", "dcPull")) {
    build("old", pkg, "1.0.0")
  }
  # A working consumer pinned to the old dependency, in both repositories.
  for (repo in c("old", "new")) build(repo, "dcConsumer", "1.0.0", imports = "dcBase (== 1.0.0)")
  build("new", "dcBase", "2.0.0")
  # Upgrading dcPull would pull an older dcNew than the 3.0.0 installed.
  build("new", "dcPull", "2.0.0", imports = "dcNew (== 2.0.0)")
  build("new", "dcSkipped", "2.0.0")
  build("new", "dcWant", "2.0.0", imports = "dcSkipped (>= 2.0.0)")
  build("new", "dcUp", "2.0.0")
  build("new", "dcFail", "2.0.0", broken = TRUE)
  build("new", "dcStay", "1.0.0")
  build("new", "dcNew", "2.0.0")
  build("new", "dcAbsent", "1.0.0")
  newer <- build("local", "dcNew", "3.0.0")
  for (repo in c("old", "new")) {
    tools::write_PACKAGES(file.path(workspace, repo, "src", "contrib"), type = "source")
  }
  value <- list(old = .recovery_file_url(file.path(workspace, "old")),
                new = .recovery_file_url(file.path(workspace, "new")), newer = newer)
  if (is.null(repository)) .recovery_fixture_env$update <- value
  value
}

# A library at 1.0.0 (dcNew at 3.0.0), and a lockfile requesting it plus an
# absent dcAbsent and the project's renv pin. Updating dcBase would break
# dcConsumer; updating dcWant needs dcSkipped, which callers skip.
.recovery_update_project <- function(sb, fx) {
  utils::install.packages(c("dcUp", "dcFail", "dcStay", "dcBase", "dcConsumer", "dcWant",
                            "dcSkipped"), lib = sb$library,
                          repos = c(CRAN = fx$old), type = "source", quiet = TRUE)
  utils::install.packages(fx$newer, lib = sb$library, repos = NULL, type = "source", quiet = TRUE)
  record <- function(pkg, version) {
    list(Package = pkg, Version = version, Source = "Repository", Repository = "CRAN")
  }
  lock <- list(
    R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$new)),
    Packages = list(dcUp = record("dcUp", "1.0.0"), dcFail = record("dcFail", "1.0.0"),
                    dcStay = record("dcStay", "1.0.0"), dcNew = record("dcNew", "3.0.0"),
                    dcAbsent = record("dcAbsent", "1.0.0"), renv = record("renv", "1.0.0"),
                    dcBase = record("dcBase", "1.0.0"), dcConsumer = record("dcConsumer", "1.0.0"),
                    dcWant = record("dcWant", "1.0.0"), dcSkipped = record("dcSkipped", "1.0.0"))
  )
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  path
}

# A git remote served from a local bare repository through a URL rewrite
# (https://fixture.invalid/org/ -> file://...). dcRemote 1.0.0 starts at
# commit `first` (fixture() returns "A"); `advance()` pushes a second commit
# at the same version (returning "B") and returns its SHA.
.recovery_git_fixture <- function(env = parent.frame(), subdir = NULL, imports = NULL,
                                  namespace = character()) {
  if (!nzchar(Sys.which("git"))) testthat::skip("git is required for the remote fixture")
  workspace <- normalizePath(tempfile("renvvv-git-"), winslash = "/", mustWork = FALSE)
  src <- file.path(workspace, "src")
  pkg <- if (is.null(subdir)) src else file.path(src, subdir)
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  writeLines(c("Package: dcRemote", "Version: 1.0.0", "Title: Remote Fixture",
               if (!is.null(imports)) paste("Imports:", imports),
               "Description: Synthetic remote fixture.", "Author: Fixture Author",
               "Maintainer: Fixture Author <fixture@example.invalid>", "License: CC0"),
             file.path(pkg, "DESCRIPTION"))
  writeLines(c(namespace, "export(fixture)"), file.path(pkg, "NAMESPACE"))
  git <- function(...) {
    out <- system2("git", c("-C", shQuote(src), "-c", "user.email=f@example.invalid",
                            "-c", "user.name=fixture", ...), stdout = TRUE, stderr = TRUE)
    stopifnot(is.null(attr(out, "status")))
    out
  }
  commit <- function(value) {
    writeLines(sprintf('fixture <- function() "%s"', value), file.path(pkg, "R", "f.R"))
    git("add", "-A")
    git("commit", "-q", "-m", value)
    git("rev-parse", "HEAD")
  }
  git("init", "-q", "-b", "main")
  first <- commit("A")
  bare <- file.path(workspace, "dcRemote.git")
  stopifnot(system2("git", c("clone", "-q", "--bare", shQuote(src), shQuote(bare))) == 0L)
  advance <- function(package = "dcRemote") {
    path <- file.path(pkg, "DESCRIPTION")
    writeLines(sub("^Package: .*", paste("Package:", package), readLines(path)), path)
    second <- commit("B")
    git("push", "-q", shQuote(bare), "main")
    second
  }
  vars <- c("GIT_CONFIG_COUNT", "GIT_CONFIG_KEY_0", "GIT_CONFIG_VALUE_0")
  old <- Sys.getenv(vars, unset = NA)
  Sys.setenv(GIT_CONFIG_COUNT = "1",
             GIT_CONFIG_KEY_0 = paste0("url.", .recovery_file_url(workspace), "/.insteadOf"),
             GIT_CONFIG_VALUE_0 = "https://fixture.invalid/org/")
  cleanup <- function() {
    Sys.unsetenv(names(old)[is.na(old)])
    if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))
    unlink(workspace, recursive = TRUE)
  }
  do.call(on.exit, list(as.call(list(cleanup)), add = TRUE, after = FALSE), envir = env)
  list(url = "https://fixture.invalid/org/dcRemote.git", first = first, advance = advance)
}

# Different versions of renv may warn more than once (or not at all)
# when deliberately requesting a version absent from a fixture repository.
# Check each diagnostic. Any unrelated warning fails the assertion.
.fixture_diagnostics <- function(code, pattern) {
  withCallingHandlers(code, warning = function(w) {
    message <- conditionMessage(w)
    testthat::expect_match(message, pattern, fixed = TRUE)
    invokeRestart("muffleWarning")
  })
}
