test_that("caps and required moves stay anchored across retries", {
  rec <- list(Package = "demo", Version = "1.2.3")
  policy <- list(limit = "minor", limits = character(), explicit_limit = FALSE)
  rules <- .policy_validate_pins(policy, list(Packages = list(demo = rec)), NULL)
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old))
  rec$Version <- "2.0.0"
  expect_true(.policy_allows(rec, "1.3.0"))
  expect_false(.policy_allows(rec, "2.0.0"))
  expect_true(.policy_allows(rec, "2.0.0", required = TRUE))
  rules$explicit_limit <- TRUE
  options(renvvv.package.policy = rules)
  expect_false(.policy_allows(rec, "2.0.0", required = TRUE))
  rules$limits <- c(demo = "patch")
  options(renvvv.package.policy = rules)
  expect_true(.policy_allows(rec, "1.2-9"))
  expect_false(.policy_allows(rec, "1.3.0", required = TRUE))
  rules$strict <- TRUE
  options(renvvv.package.policy = rules)
  expect_false(.policy_allows(rec, "1.2.4", required = TRUE))
})

test_that("preflight resolves combined pins and requires independent source evidence", {
  sha <- strrep("a", 40)
  source <- list(Source = "GitHub", RemoteRepo = "data", RemoteUsername = "owner",
                 RemoteHost = "api.github.com")
  rec <- c(list(Package = "data", Version = "1.0", RemoteSha = sha), source)
  lock <- list(Packages = list(data = rec))
  policy <- list(limit = "major", pins = list(data = list(exact = TRUE)))
  expect_error(.policy_validate_pins(policy, NULL, NULL), "locked version")
  policy$pins$data$commit <- strrep("b", 40)
  expect_error(.policy_validate_pins(policy, lock, NULL), "commit")
  policy$pins$data <- list(version = "2.0")
  policy$strict <- TRUE
  expect_error(.policy_validate_pins(policy, lock, NULL), "version")
  policy$strict <- FALSE
  desc <- c(unlist(rec), RemoteType = "github")
  old <- options(renvvv.package.policy = NULL)
  on.exit(options(old))
  for (exact in c(TRUE, FALSE)) {
    policy$pins$data <- if (exact) list(exact = TRUE) else
      list(version = "1.0", commit = sha, source = source)
    rules <- .policy_validate_pins(policy, if (exact) lock, NULL)
    options(renvvv.package.policy = rules)
    expect_true(.policy_pin_matches(rec, desc))
    expect_false(.policy_pin_matches(rec, desc[names(desc) != "RemoteSha"]))
    wrong <- desc
    wrong["RemoteUsername"] <- "other"
    expect_false(.policy_pin_matches(rec, wrong))
    expect_false(.policy_allows(rec, "2.0", required = TRUE))
  }
})

test_that("staged plans honor skips and prove source checksums before publication", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  make <- function(pkg) list(Package = pkg, Version = "2.0.0", Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Repositories = list(CRAN = fx$new)),
               Packages = list(dcUp = make("dcUp"), dcSkipped = make("dcSkipped"), dcWant = make("dcWant")))
  lock$Packages$dcWant$Requirements <- "dcSkipped"
  archive <- file.path(dirname(fx$newer), "..", "..", "..", "new", "src", "contrib", "dcUp_2.0.0.tar.gz")
  sha <- .policy_sha256(archive)
  skip_if(!length(sha) || is.na(sha), "SHA256 unavailable")
  policy <- list(limit = "minor", skip = "dcSkipped",
                 pins = list(dcUp = list(exact = TRUE, sha256 = sha)))
  rules <- .policy_validate_pins(policy, lock, sb$library)
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old))
  plan <- .policy_plan(lock, sb$library, "exact_or_newer", FALSE, rules$skip, sb$root)
  expect_true("dcSkipped" %in% plan$blocked)
  review <- .update_review(lock$Packages, list(library = sb$library, repos = c(CRAN = fx$new)),
                           character(), character())
  expect_match(review$policy_failures$dcWant, "dcSkipped")
  report <- .provision_begin("restore", names(lock$Packages), lock$Packages,
                            library = sb$library, use_pak = FALSE)
  run <- .policy_run(lock, sb$library, sb$project, "exact", FALSE, report, skip = rules$skip)
  expect_identical(run$states[["dcUp"]], "exact")
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")
  expect_false(dir.exists(file.path(sb$library, "dcSkipped")))
  expect_false(dir.exists(file.path(sb$library, "dcWant")))
  desc <- read.dcf(file.path(sb$library, "dcUp", "DESCRIPTION"))[1L, ]
  expect_identical(unname(desc["RemoteArchiveSHA256"]), sha)
  expect_false(.policy_pin_matches(lock$Packages$dcUp, desc[names(desc) != "RemoteArchiveSHA256"]))

  # The same available major version is eligible only for a required
  # prerequisite under the implicit default, never under an explicit cap.
  lock$Packages$dcSkipped$Version <- "1.0.0"
  attr(lock, "renvvv.upgrades") <- list(dcSkipped = list(
    package = "dcSkipped", client = "dcWant", candidate = "2.0.0", operator = ">=", version = "2.0.0"))
  policy$skip <- character()
  for (client in c("dcWant", "DESCRIPTION")) for (explicit in c(FALSE, TRUE)) {
    attr(lock, "renvvv.upgrades")$dcSkipped$client <- client
    policy$explicit_limit <- explicit
    options(renvvv.package.policy = .policy_validate_pins(policy, lock, sb$library))
    plan <- .policy_plan(lock, sb$library, "exact_or_newer", FALSE, character(), sb$root)
    expect_identical(plan$records$dcSkipped$Version, if (explicit) "1.0.0" else "2.0.0")
    if (explicit) expect_identical(plan$conflicts[[client]], "dcSkipped")
  }
})

test_that("the update transaction verifies transitive changes outside the requested roots", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  repos <- c(CRAN = fx$new)
  stage <- file.path(sb$root, "candidate")
  dir.create(stage)
  utils::install.packages(c("dcSkipped", "dcWant", "dcUp"), repos = repos,
                          lib = stage, type = "source", quiet = TRUE)
  pkgs <- c("dcSkipped", "dcWant", "dcUp")
  records <- stats::setNames(lapply(pkgs, function(pkg) {
    list(Package = pkg, Source = "Repository", Repository = "CRAN", Version = "1.0.0")
  }), pkgs)
  policy <- list(limit = "major", limits = c(dcSkipped = "patch"))
  rules <- .policy_validate_pins(policy, list(Packages = records), sb$library)
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old))
  # Simulate an upstream solution that moved an unrequested dependency.
  testthat::local_mocked_bindings(update = function(packages, library, ...) {
    stopifnot(all(file.copy(file.path(stage, pkgs), library[1L], recursive = TRUE)))
  }, .package = "renv")
  roots <- c("dcWant", "dcUp")
  report <- .provision_begin("update", pkgs, records, library = sb$library, use_pak = FALSE)
  suppressWarnings(.recovery_update(roots, list(selected = "native"), 0L, sb$library,
                                    list(project = sb$project, repos = repos), report, records))
  expect_match(report$notes$dcSkipped$policy_failure, "movement limit")
  expect_false(dir.exists(file.path(sb$library, "dcSkipped")))
  expect_false(dir.exists(file.path(sb$library, "dcWant")))
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")
})

test_that("original Git pins survive changed requests and accept deliberate replacements", {
  sha <- strrep("a", 40)
  other <- strrep("b", 40)
  rec <- list(Package = "data", Version = "1.0", Source = "GitHub", RemoteType = "github",
              RemoteRepo = "data", RemoteUsername = "owner", RemoteHost = "api.github.com",
              RemoteRef = "HEAD", RemoteSha = sha, Hash = "original")
  lock <- list(Packages = list(data = rec))
  policy <- list(limit = "major", pins = list(data = list(commit = "locked")))
  expect_error(.policy_validate_pins(policy, NULL, NULL), "commit")
  rules <- .policy_validate_pins(policy, lock, NULL)
  expect_identical(rules$sources$evidence$data, list(commit = "lockfile"))
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old))
  later <- lock
  later$Packages$data$RemoteSha <- other
  expect_identical(.policy_apply_pins(later)$Packages$data$RemoteSha, sha)
  expect_false(.policy_pin_matches(rec, unlist(later$Packages$data)))
  policy$pins$data <- list(exact = TRUE, commit = other)
  policy$sources$pins$data <- c(exact = "renvvv.json", commit = "argument")
  rules <- .policy_validate_pins(policy, lock, NULL)
  options(renvvv.package.policy = rules)
  changed <- .policy_apply_pins(lock)
  expect_identical(changed$Packages$data$RemoteSha, other)
  expect_identical(changed$Packages$data$RemoteRef, other)
  expect_identical(changed$Packages$data$RemoteUsername, "owner")
  expect_null(changed$Packages$data$Hash)
  expect_identical(lock$Packages$data, rec)
  expect_identical(rules$sources$evidence$data[["version"]], "lockfile")
  expect_identical(rules$sources$evidence$data[["commit"]], "argument")
  expect_true(.policy_pin_matches(rec, unlist(changed$Packages$data)))
  expect_false(.policy_pin_matches(rec, unlist(rec)))
  policy$strict <- TRUE
  expect_error(.policy_validate_pins(policy, lock, NULL), "commit")
  policy$strict <- FALSE
  replacement <- list(Source = "GitHub", RemoteHost = "api.github.com",
                      RemoteUsername = "other", RemoteRepo = "data")
  policy$pins$data <- list(source = replacement, commit = "locked")
  options(renvvv.package.policy = .policy_validate_pins(policy, lock, NULL))
  changed <- .policy_apply_pins(lock)$Packages$data
  expect_identical(changed$RemoteUsername, "other")
  expect_identical(changed$RemoteRef, sha)
  expect_true(.policy_pin_matches(rec, unlist(changed)))
  policy$pins$data$source$RemoteRef <- other
  expect_error(.policy_validate_pins(policy, lock, NULL), "commit")
})

test_that("replacement versions, sources and archive hashes form one disposable identity", {
  sha <- strrep("a", 64)
  rec <- list(Package = "data", Version = "1.0", Source = "Repository", Repository = "old",
              RemoteRepos = "https://old.example", SHA256 = sha, Hash = "original")
  lock <- list(R = list(Repositories = list(old = "https://old.example", new = "https://new.example")),
               Packages = list(data = rec))
  policy <- list(limit = "minor", explicit_limit = TRUE,
                 pins = list(data = list(version = "locked", source = "locked", sha256 = "locked")))
  rules <- .policy_validate_pins(policy, lock, NULL)
  expect_identical(rules$identities$data$sha256, sha)
  expect_identical(rules$identities$data$origin, "https://old.example")
  missing <- lock
  missing$Packages$data$SHA256 <- NULL
  expect_error(.policy_validate_pins(policy, missing, NULL), "sha256")
  policy$pins$data <- list(version = "2.0", source = list(Source = "Repository", Repository = "new"),
                           sha256 = strrep("b", 64))
  expect_error(.policy_validate_pins(policy, lock, NULL), "movement limit")
  policy$limits <- c(data = "major")
  rules <- .policy_validate_pins(policy, lock, NULL)
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old))
  changed <- .policy_apply_pins(lock)
  after <- changed$Packages$data
  expect_identical(after$Version, "2.0")
  expect_identical(after$Repository, "new")
  expect_null(after$RemoteRepos)
  expect_identical(after$SHA256, strrep("b", 64))
  expect_null(after$Hash)
  expect_identical(.policy_apply_pins(changed), changed)
  expect_true(.policy_pin_matches(after, c(unlist(after), RemoteRepos = "https://new.example",
                                           RemoteArchiveSHA256 = after$SHA256)))
  expect_identical(lock$Packages$data, rec)
})

test_that("repository pins compare canonical origins", {
  rec <- list(Package = "demo", Version = "1.2.3", Repository = "CRAN",
              Source = "Repository", RemoteRepos = "https://repo.example/")
  lock <- list(R = list(Repositories = list(CRAN = "https://repo.example")),
               Packages = list(demo = rec))
  rules <- .policy_validate_pins(list(pins = list(demo = list(exact = TRUE))), lock, NULL)
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old))
  expect_true(.policy_pin_matches(rec, unlist(rec)))
  rec$RemoteRepos <- "https://other.example"
  expect_false(.policy_pin_matches(rec, unlist(rec)))
})

test_that("a relaxed cache hit cannot publish a hard-skipped prerequisite", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  record <- function(pkg) list(Package = pkg, Version = "2.0.0", Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Repositories = list(CRAN = fx$new)),
               Packages = list(dcSkipped = record("dcSkipped"), dcWant = record("dcWant")))
  lock$Packages$dcWant$Requirements <- "dcSkipped"
  seed <- lock
  seed$Packages$dcWant <- NULL
  cached <- .recovery_run(seed, file.path(sb$root, "seed"), "exact", "native", project = sb$project)
  expect_identical(cached$states[["dcSkipped"]], "exact")
  expect_true(length(.recovery_cache_entries(seed$Packages$dcSkipped, fx$new)) > 0L)
  rules <- .policy_validate_pins(list(skip = "dcSkipped", limit = "minor"), lock, sb$library)
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old))
  suppressWarnings(.recovery_run(lock, sb$library, "relaxed", "native", skip = rules$skip,
                                 project = sb$project, split_depth = 0L))
  expect_false(dir.exists(file.path(sb$library, "dcSkipped")))
  expect_false(dir.exists(file.path(sb$library, "dcWant")))
})

test_that("an explicit replacement satisfies the request but differs from the original lock", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  rec <- list(Package = "dcUp", Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Repositories = list(CRAN = fx$new)), Packages = list(dcUp = rec))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  pins <- list(dcUp = list(version = "2.0.0"))
  expect_error(renv3_restore_exact(sb$project, sb$library, pins = pins), "version")
  expect_false(dir.exists(file.path(sb$library, "dcUp")))
  result <- renv3_restore(args_restore = list(project = sb$project, library = sb$library),
                          details = TRUE, pins = pins, prefer_binaries = FALSE, backend = "native")
  row <- result$packages[[1L]]
  expect_identical(result$status, "complete")
  expect_identical(result$lockfile_fidelity, "different")
  expect_identical(row$requested$version, "2.0.0")
  expect_identical(row$lockfile$version, "1.0.0")
  expect_identical(row$request_match, "match")
  expect_identical(row$lockfile_match, "different")
  expect_identical(row$outcome, "substituted")
  expect_identical(tools::md5sum(path), before)
})

test_that("Bioconductor source pins verify the original release and private channel", {
  sb <- .recovery_sandbox()
  mirror <- "https://private.invalid/packages/3.21/bioc"
  rec <- list(Package = "privateTool", Version = "1.0", Source = "Bioconductor",
              Repository = "Bioconductor 3.21")
  lock <- list(R = list(Repositories = list(BioCsoft = mirror)),
               Bioconductor = list(Version = "3.21"), Packages = list(privateTool = rec))
  policy <- list(pins = list(privateTool = list(source = "locked")))
  rules <- .policy_validate_pins(policy, lock, sb$library)
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old))
  path <- file.path(sb$library, "privateTool")
  dir.create(path)
  check <- function(url, release = "3.21") {
    desc <- c(Package = "privateTool", Version = "1.0", Repository = paste("Bioconductor", release),
              RemoteType = "bioc", RemoteRepos = url)
    write.dcf(as.data.frame(as.list(desc)), file.path(path, "DESCRIPTION"))
    .policy_snapshot_ok("privateTool", sb$library)
  }
  expect_true(check(mirror))
  expect_false(check(mirror, "3.20"))
  expect_false(check("https://bioconductor.org/packages/3.21/bioc"))
  expect_false(check("https://bioconductor.org/packages/3.21/data/annotation"))
  lock$R$Repositories$BioCsoft <- "https://private.invalid/packages/3.20/bioc"
  expect_error(.policy_validate_pins(policy, lock, sb$library), "repository")
})

test_that("a new dependency edge can reach a verified skipped copy in the target", {
  sb <- .recovery_sandbox()
  repo <- .recovery_file_url(sb$root)
  record <- function(pkg) list(Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Repositories = list(CRAN = repo)),
               Packages = list(dcClient = record("dcClient"), dcDep = record("dcDep")))
  rules <- .operation_policy("populate", sb$project, sb$library, lock, skip = "dcDep")
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old), add = TRUE)
  add <- function(lib, pkg, version, imports = NULL) {
    dir.create(file.path(lib, pkg), recursive = TRUE, showWarnings = FALSE)
    writeLines(c(paste("Package:", pkg), paste("Version:", version), paste("RemoteRepos:", repo),
                 paste("Built:", paste(paste("R", getRversion()), R.version$platform,
                                       "today", .Platform$OS.type, sep = "; ")),
                 if (!is.null(imports)) paste("Imports:", imports)),
               file.path(lib, pkg, "DESCRIPTION"))
  }
  add(file.path(renv::paths$cache(), "dcClient", "1.1", strrep("b", 32)), "dcClient", "1.1",
      "dcDep (>= 1.0)")
  plan <- function() .policy_plan(lock, sb$library, "exact_or_newer", FALSE, "dcDep", sb$root)
  expect_true("dcDep" %in% plan()$blocked)
  add(sb$library, "dcDep", "1.0")
  before <- tools::md5sum(file.path(sb$library, "dcDep", "DESCRIPTION"))
  result <- plan()
  expect_identical(result$acquisition[["dcDep"]], "installed")
  expect_identical(result$acquisition[["dcClient"]], "cache")
  expect_length(result$blocked, 0L)
  expect_identical(tools::md5sum(names(before)), before)
  add(sb$library, "dcDep", "0.8")
  incompatible <- plan()
  expect_false(identical(incompatible$acquisition[["dcClient"]], "cache"))
  expect_identical(incompatible$conflicts$dcClient, "dcDep")
})

test_that("a locked repository needs independent origin evidence", {
  rec <- list(Package = "data", Version = "1.0", Source = "Repository", Repository = "internal")
  lock <- list(Packages = list(data = rec))
  old <- options(repos = c(internal = "https://session.invalid"))
  on.exit(options(old))
  for (pin in list(list(source = "locked"), list(exact = TRUE))) {
    policy <- list(pins = list(data = pin))
    expect_error(.policy_validate_pins(policy, lock, NULL), "repository evidence")
    known <- lock
    known$Packages$data$RemoteRepos <- "https://original.invalid"
    rules <- .policy_validate_pins(policy, known, NULL)
    expect_identical(rules$identities$data$origin, "https://original.invalid")
  }
})

test_that("strict Git sources distinguish a package subdirectory from the repository root", {
  source <- list(Source = "GitHub", RemoteRepo = "repo", RemoteUsername = "owner",
                 RemoteHost = "api.github.com")
  rec <- c(list(Package = "data", Version = "1.0", RemoteSha = strrep("a", 40)), source)
  lock <- list(Packages = list(data = rec))
  old <- options(renvvv.package.policy = NULL)
  on.exit(options(old))
  for (root in c(TRUE, FALSE)) {
    lock$Packages$data$RemoteSubdir <- if (!root) "pkg"
    source$RemoteSubdir <- if (root) "pkg"
    policy <- list(strict = TRUE, pins = list(data = list(source = source)))
    expect_error(.policy_validate_pins(policy, lock, NULL), "source evidence")
    policy$strict <- FALSE
    rules <- .policy_validate_pins(policy, lock, NULL)
    expect_identical(rules$replacements, "data")
    options(renvvv.package.policy = rules)
    after <- .policy_apply_pins(lock)$Packages$data
    expect_identical(after$RemoteSubdir, source$RemoteSubdir)
    expect_identical(after$RemoteSha, rec$RemoteSha)
  }
})
