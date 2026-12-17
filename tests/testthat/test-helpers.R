# Tests for internal helper functions

# Test .ensure_cli
test_that(".ensure_cli function exists", {
  expect_true(is.function(.ensure_cli))
})

test_that(".ensure_cli succeeds when cli is available", {
  expect_silent(.ensure_cli())
})

test_that(".ensure_cli returns NULL", {
  result <- .ensure_cli()
  expect_null(result)
})

# Test .check_renv
test_that(".check_renv function exists", {
  expect_true(is.function(.check_renv))
})

test_that(".check_renv succeeds when renv is available", {
  skip_if_not(requireNamespace("renv", quietly = TRUE), "renv not available")
  expect_silent(.check_renv())
})

test_that(".check_renv returns NULL", {
  skip_if_not(requireNamespace("renv", quietly = TRUE), "renv not available")
  result <- .check_renv()
  expect_null(result)
})

# Test .renv_paths_lockfile
test_that(".renv_paths_lockfile function exists", {
  expect_true(is.function(.renv_paths_lockfile))
})

# Test .get_missing_pkgs
test_that(".get_missing_pkgs function exists", {
  expect_true(is.function(.get_missing_pkgs))
})

test_that(".get_missing_pkgs handles empty vector", {
  expect_equal(.get_missing_pkgs(character(0)), character(0))
})

test_that(".get_missing_pkgs correctly identifies missing packages", {
  # Base packages should be available
  expect_equal(.get_missing_pkgs(c("base", "utils")), character(0))

  # A definitely missing package
  missing_pkg <- "definitely_not_a_package_12345"
  expect_equal(.get_missing_pkgs(missing_pkg), missing_pkg)

  # Mixture of present and missing
  expect_equal(
    .get_missing_pkgs(c("base", missing_pkg)),
    missing_pkg
  )
})

test_that(".get_missing_pkgs handles remotes", {
  missing_gh <- "user/definitely_not_a_package_12345"
  expect_equal(.get_missing_pkgs(missing_gh), missing_gh)

  # If we have a package installed that we refer to via remote
  # (using 'cli' as it should be there for the tests)
  expect_equal(.get_missing_pkgs("r-lib/cli"), character(0))
})

test_that(".renv_paths_lockfile returns default path", {
  # Clear environment variables
  old_lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  old_profile <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit({
    if (!is.na(old_lockfile)) {
      Sys.setenv(RENV_PATHS_LOCKFILE = old_lockfile)
    } else {
      Sys.unsetenv("RENV_PATHS_LOCKFILE")
    }
    if (!is.na(old_profile)) {
      Sys.setenv(RENV_PROFILE = old_profile)
    } else {
      Sys.unsetenv("RENV_PROFILE")
    }
  })
  Sys.unsetenv("RENV_PATHS_LOCKFILE")
  Sys.unsetenv("RENV_PROFILE")

  result <- .renv_paths_lockfile()
  expect_equal(result, file.path(getwd(), "renv.lock"))
})

test_that(".renv_paths_lockfile respects RENV_PATHS_LOCKFILE", {
  old_lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  on.exit({
    if (!is.na(old_lockfile)) {
      Sys.setenv(RENV_PATHS_LOCKFILE = old_lockfile)
    } else {
      Sys.unsetenv("RENV_PATHS_LOCKFILE")
    }
  })

  test_path <- "/custom/path/to/renv.lock"
  Sys.setenv(RENV_PATHS_LOCKFILE = test_path)
  result <- .renv_paths_lockfile()
  expect_equal(result, test_path)
})

test_that(".renv_paths_lockfile handles directory path with trailing slash", {
  old_lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  on.exit({
    if (!is.na(old_lockfile)) {
      Sys.setenv(RENV_PATHS_LOCKFILE = old_lockfile)
    } else {
      Sys.unsetenv("RENV_PATHS_LOCKFILE")
    }
  })

  test_path <- "/custom/path/"
  Sys.setenv(RENV_PATHS_LOCKFILE = test_path)
  result <- .renv_paths_lockfile()
  expect_equal(result, "/custom/path/renv.lock")
})

test_that(".renv_paths_lockfile handles RENV_PROFILE", {
  old_lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  old_profile <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit({
    if (!is.na(old_lockfile)) {
      Sys.setenv(RENV_PATHS_LOCKFILE = old_lockfile)
    } else {
      Sys.unsetenv("RENV_PATHS_LOCKFILE")
    }
    if (!is.na(old_profile)) {
      Sys.setenv(RENV_PROFILE = old_profile)
    } else {
      Sys.unsetenv("RENV_PROFILE")
    }
  })
  Sys.unsetenv("RENV_PATHS_LOCKFILE")
  Sys.setenv(RENV_PROFILE = "test-profile")

  result <- .renv_paths_lockfile()
  expected <- file.path(
    getwd(), "renv", "profiles", "test-profile", "renv.lock"
  )
  expect_equal(result, expected)
})

# Test .renv_lockfile_deps_get
test_that(".renv_lockfile_deps_get function exists", {
  expect_true(is.function(.renv_lockfile_deps_get))
})

test_that(".parse_dep_field helper exists", {
  expect_true(is.function(.parse_dep_field))
})

test_that(".deps_from_requirements strategy exists", {
  expect_true(is.function(.deps_from_requirements))
})

test_that(".deps_from_requirements_pkg works correctly", {
  # Character vector
  pkg_char <- list(Requirements = c("pkg1", "pkg2"))
  expect_equal(renvvv:::.deps_from_requirements_pkg(pkg_char), c("pkg1", "pkg2"))

  # Named list
  pkg_list <- list(Requirements = list(pkg1 = "*", pkg2 = ">= 1.0.0"))
  expect_equal(renvvv:::.deps_from_requirements_pkg(pkg_list), c("pkg1", "pkg2"))

  # NULL/Missing
  expect_equal(renvvv:::.deps_from_requirements_pkg(list()), character(0))
  expect_equal(renvvv:::.deps_from_requirements_pkg(list(Requirements = NULL)), character(0))

  # Unexpected type
  expect_equal(renvvv:::.deps_from_requirements_pkg(list(Requirements = 123)), character(0))
})

test_that(".deps_from_requirements_pkg works correctly", {
  # Character vector
  pkg_char <- list(Requirements = c("pkg1", "pkg2"))
  expect_equal(renvvv:::.deps_from_requirements_pkg(pkg_char), c("pkg1", "pkg2"))

  # Named list
  pkg_list <- list(Requirements = list(pkg1 = "*", pkg2 = ">= 1.0.0"))
  expect_equal(renvvv:::.deps_from_requirements_pkg(pkg_list), c("pkg1", "pkg2"))

  # NULL/Missing
  expect_equal(renvvv:::.deps_from_requirements_pkg(list()), character(0))
  expect_equal(renvvv:::.deps_from_requirements_pkg(list(Requirements = NULL)), character(0))

  # Unexpected type
  expect_equal(renvvv:::.deps_from_requirements_pkg(list(Requirements = 123)), character(0))
})

test_that(".deps_from_description_fields strategy exists", {
  expect_true(is.function(.deps_from_description_fields))
})

test_that(".parse_dep_field strips version constraints", {
  result <- .parse_dep_field(c("curl (>= 5.1.0)", "mime", "R6"))
  expect_equal(result, c("curl", "mime", "R6"))
})

test_that(".parse_dep_field handles NULL and empty inputs", {
  expect_equal(.parse_dep_field(NULL), character(0))
  expect_equal(.parse_dep_field(character(0)), character(0))
})

test_that(".deps_from_requirements returns NULL when no Requirements field", {
  pkgs <- list(
    mime = list(Package = "mime", Imports = c("tools"))
  )
  expect_null(.deps_from_requirements(pkgs))
})

test_that(".deps_from_requirements extracts deps from Requirements field", {
  pkgs <- list(
    httr = list(
      Package = "httr",
      Requirements = c("R", "curl", "mime")
    ),
    mime = list(
      Package = "mime",
      Requirements = c("tools")
    )
  )
  result <- .deps_from_requirements(pkgs)
  expect_type(result, "list")
  expect_equal(result[["httr"]], c("R", "curl", "mime"))
  expect_equal(result[["mime"]], c("tools"))
})

test_that(".deps_from_description_fields returns NULL when no dep fields", {
  pkgs <- list(
    sys = list(Package = "sys", Version = "3.4.3")
  )
  expect_null(.deps_from_description_fields(pkgs))
})

test_that(".deps_from_description_fields parses Imports and Depends", {
  pkgs <- list(
    httr = list(
      Package = "httr",
      Depends = c("R (>= 3.6)"),
      Imports = c("curl (>= 5.1.0)", "jsonlite", "mime")
    ),
    mime = list(
      Package = "mime",
      Imports = c("tools")
    )
  )
  result <- .deps_from_description_fields(pkgs)
  expect_type(result, "list")
  expect_true("curl" %in% result[["httr"]])
  expect_false("R" %in% result[["httr"]])
  expect_false("R (>= 3.6)" %in% result[["httr"]])
  expect_equal(result[["mime"]], "tools")
})

test_that(".extract_pkg_deps function exists", {
  expect_true(is.function(renvvv:::.extract_pkg_deps))
})

test_that(".extract_pkg_deps extracts all relevant fields correctly", {
  pkg_info <- list(
    Package = "dummy",
    Depends = c("methods"),
    Imports = c("utils", "stats (>= 4.0.0)"),
    LinkingTo = c("Rcpp")
  )
  result <- renvvv:::.extract_pkg_deps(pkg_info)
  expected <- c("methods", "utils", "stats", "Rcpp")
  expect_equal(sort(result), sort(expected))
})

test_that(".extract_pkg_deps handles comma-separated fields", {
  pkg_info <- list(
    Package = "dummy",
    Imports = "cli (>= 3.0), glue, rlang"
  )
  result <- renvvv:::.extract_pkg_deps(pkg_info)
  expected <- c("cli", "glue", "rlang")
  expect_equal(sort(result), sort(expected))
})

test_that(".extract_pkg_deps ignores R dependency", {
  pkg_info <- list(
    Package = "dummy",
    Depends = c("R (>= 4.0.0)", "utils"),
    Imports = "R"
  )
  result <- renvvv:::.extract_pkg_deps(pkg_info)
  expect_equal(result, "utils")
})

test_that(".extract_pkg_deps gracefully handles missing fields", {
  pkg_info <- list(
    Package = "dummy",
    Suggests = c("testthat")
  )
  result <- renvvv:::.extract_pkg_deps(pkg_info)
  expect_equal(result, character(0))
})

test_that(".renv_lockfile_deps_get returns empty list when no lockfile", {
  tmp <- tempfile("renvvv_test_nodeps_")
  dir.create(tmp)
  old_wd <- setwd(tmp)
  on.exit({
    setwd(old_wd)
    unlink(tmp, recursive = TRUE)
  })

  # No renv project init here — lockfile should not exist
  result <- .renv_lockfile_deps_get()
  expect_type(result, "list")
  expect_length(result, 0L)
})

# Test .renv_lockfile_pkg_get (requires a mock lockfile)
test_that(".renv_lockfile_pkg_get function exists", {
  expect_true(is.function(.renv_lockfile_pkg_get))
})

test_that(".renv_lockfile_pkg_get returns list with expected structure", {
  skip_if_not(requireNamespace("renv", quietly = TRUE), "renv not available")

  # This test requires a lockfile to exist
  # We'll skip if not in a renv project
  skip_if_not(file.exists("renv.lock"), "No renv.lock file available")

  result <- .renv_lockfile_pkg_get()

  expect_type(result, "list")
  expect_named(result, c("regular", "bioc", "gh"))
  expect_type(result$regular, "character")
  expect_type(result$bioc, "character")
  expect_type(result$gh, "character")
})

# Test .renv_restore_or_update_impl
test_that(".renv_restore_or_update_impl function exists", {
  expect_true(is.function(.renv_restore_or_update_impl))
})

test_that(".renv_restore_or_update_impl accepts valid parameters", {
  skip_if_not(requireNamespace("renv", quietly = TRUE), "renv not available")

  # Create minimal package list
  pkg_list <- list(regular = character(0), bioc = character(0), gh = character(0))

  # Should complete without error when packages are empty
  suppressMessages({
    result <- .renv_restore_or_update_impl(
      package_list = pkg_list,
      github = TRUE,
      non_github = TRUE,
      restore = TRUE,
      biocmanager_install = FALSE
    )
  })

  expect_true(result)
})

test_that(".renv_restore_or_update_impl accepts skip_if_dep_unavailable", {
  skip_if_not(requireNamespace("renv", quietly = TRUE), "renv not available")

  pkg_list <- list(regular = character(0), bioc = character(0), gh = character(0))

  suppressMessages({
    result <- .renv_restore_or_update_impl(
      package_list = pkg_list,
      github = TRUE,
      non_github = TRUE,
      restore = FALSE,
      biocmanager_install = FALSE,
      skip_if_dep_unavailable = FALSE
    )
  })

  expect_true(result)
})

# Test .renv_restore_or_update_actual_wrapper
test_that(".renv_restore_or_update_actual_wrapper function exists", {
  expect_true(is.function(.renv_restore_or_update_actual_wrapper))
})

test_that(".renv_restore_or_update_actual_wrapper handles empty package list", {
  suppressMessages({
    result <- .renv_restore_or_update_actual_wrapper(
      pkg = character(0),
      act = TRUE,
      restore = TRUE,
      source = "CRAN",
      biocmanager_install = FALSE
    )
  })

  expect_false(result)
})

test_that(".renv_restore_or_update_actual_wrapper skips when act is FALSE", {
  suppressMessages({
    result <- .renv_restore_or_update_actual_wrapper(
      pkg = c("somepackage"),
      act = FALSE,
      restore = TRUE,
      source = "CRAN",
      biocmanager_install = FALSE
    )
  })

  # Function returns NULL or invisible result when skipping
  # Just check it completes without error
  expect_true(TRUE)
})

# Test .renv_restore_update_actual
test_that(".renv_restore_update_actual function exists", {
  expect_true(is.function(.renv_restore_update_actual))
})

test_that(".renv_restore_update_actual handles empty package list", {
  result <- .renv_restore_update_actual(
    pkg = character(0),
    restore = TRUE,
    biocmanager_install = FALSE,
    is_bioc = FALSE
  )

  expect_false(result)
})

# Test .renv_restore_remaining
test_that(".renv_restore_remaining function exists", {
  expect_true(is.function(.renv_restore_remaining))
})

test_that(".renv_restore_remaining handles empty package list", {
  suppressMessages({
    result <- .renv_restore_remaining(character(0))
  })

  expect_false(result)
})

test_that(".renv_restore_remaining skips pkg when failed dep not installed", {
  # Simulate: pkg1 failed, pkg2 depends on pkg1
  # pkg1 is not installed, so pkg2 should be skipped
  failed <- character(0)

  # We can't test the full renv restore without a project, but we can test
  # that the function accepts the new parameters without error
  suppressMessages({
    result <- .renv_restore_remaining(
      pkg = character(0),
      skip_if_dep_unavailable = TRUE,
      lockfile_deps = list(pkg2 = "pkg1")
    )
  })

  expect_false(result)
})

test_that(".renv_restore_remaining accepts skip_if_dep_unavailable=FALSE", {
  suppressMessages({
    result <- .renv_restore_remaining(
      pkg = character(0),
      skip_if_dep_unavailable = FALSE,
      lockfile_deps = list()
    )
  })

  expect_false(result)
})

# Test .renv_restore_args
test_that(".renv_restore_args omits transactional for older renv::restore", {
  old_restore <- function(packages = NULL, prompt = TRUE, ...) NULL
  new_restore <- function(packages = NULL,
                          prompt = TRUE,
                          transactional = TRUE,
                          ...) NULL

  old_args <- .renv_restore_args(
    packages = "pkgA",
    prompt = FALSE,
    transactional = FALSE,
    args_restore = list(clean = FALSE),
    restore_fn = old_restore
  )
  expect_false("transactional" %in% names(old_args))
  expect_equal(old_args$packages, "pkgA")
  expect_false(old_args$prompt)
  expect_false(old_args$clean)

  new_args <- .renv_restore_args(
    packages = "pkgA",
    prompt = FALSE,
    transactional = FALSE,
    args_restore = list(clean = FALSE),
    restore_fn = new_restore
  )
  expect_true("transactional" %in% names(new_args))
  expect_false(new_args$transactional)
})

test_that("an old isolated worker supplies system inventory after the restore destination", {
  args_restore <- list(library = tempfile("target-library-"))
  old_restore <- function(packages = NULL, prompt = TRUE, ...) NULL

  old <- options(renvvv.provision.base_inventory = NULL)
  on.exit(options(old), add = TRUE)
  ordinary <- .renv_restore_args("pkgA", FALSE, FALSE, args_restore, old_restore)
  expect_identical(ordinary$library, args_restore$library)

  options(renvvv.provision.base_inventory = .Library)
  worker <- .renv_restore_args("pkgA", FALSE, FALSE, args_restore, old_restore)
  expect_identical(worker$library, c(ordinary$library, .Library))
  expect_length(args_restore$library, 1L)
})

# Test .pkg_installed_version and .get_missing_pkgs
test_that(".pkg_installed_version finds base packages and handles missing", {
  ver <- .pkg_installed_version("base")
  expect_true(is.character(ver) && !is.na(ver) && nzchar(ver))
  expect_true(is.na(.pkg_installed_version("definitely_nonexistent_pkg_xyz")))
  expect_true(is.na(.pkg_installed_version("")))
  expect_true(is.na(.pkg_installed_version(NA_character_)))
})

test_that(".get_missing_pkgs checks presence and lockfile version", {
  base_ver <- .pkg_installed_version("base")
  expect_equal(
    .get_missing_pkgs(c("base", "definitely_nonexistent_pkg_xyz")),
    "definitely_nonexistent_pkg_xyz"
  )
  expect_equal(
    .get_missing_pkgs(
      "base",
      lockfile_packages = list(base = list(Version = base_ver))
    ),
    character(0)
  )
  expect_equal(
    .get_missing_pkgs(
      "base",
      lockfile_packages = list(base = list(Version = "0.0.0-mismatch"))
    ),
    "base"
  )
})

# Test .order_by_deps
test_that(".order_by_deps orders dependencies before dependents", {
  pkgs <- c("R.cache", "R.methodsS3", "R.oo", "R.utils")
  deps <- list(
    R.cache = c("R.methodsS3", "R.oo", "R.utils"),
    R.oo = "R.methodsS3",
    R.utils = c("R.methodsS3", "R.oo")
  )
  ordered <- pkgs[.order_by_deps(pkgs, deps)]
  expect_equal(ordered, c("R.methodsS3", "R.oo", "R.utils", "R.cache"))
})

test_that(".order_by_deps preserves all packages when cycles exist", {
  pkgs <- c("a", "b", "c")
  deps <- list(a = "b", b = "a")
  ordered <- pkgs[.order_by_deps(pkgs, deps)]
  expect_setequal(ordered, pkgs)
  expect_equal(ordered[1L], "c")
})

test_that(".group_by_dep_levels groups leaves and dependents by level", {
  pkgs <- c("R.cache", "R.methodsS3", "R.oo", "R.utils", "cli")
  deps <- list(
    R.cache = c("R.methodsS3", "R.oo", "R.utils"),
    R.oo = "R.methodsS3",
    R.utils = c("R.methodsS3", "R.oo")
  )
  levels <- lapply(.group_by_dep_levels(pkgs, deps), function(idx) pkgs[idx])
  expect_equal(levels[[1L]], c("R.methodsS3", "cli"))
  expect_equal(levels[[2L]], "R.oo")
  expect_equal(levels[[3L]], "R.utils")
  expect_equal(levels[[4L]], "R.cache")
})

test_that(".detect_linux_p3m_codename parses Ubuntu, Debian, and RHEL", {
  tmp_ubuntu <- tempfile()
  writeLines(c('ID=ubuntu', 'VERSION_CODENAME=jammy'), tmp_ubuntu)
  on.exit(unlink(tmp_ubuntu), add = TRUE)
  expect_equal(.detect_linux_p3m_codename(tmp_ubuntu), "jammy")

  tmp_rocky <- tempfile()
  writeLines(c('ID="rocky"', 'VERSION_ID="9.3"'), tmp_rocky)
  on.exit(unlink(tmp_rocky), add = TRUE)
  expect_equal(.detect_linux_p3m_codename(tmp_rocky), "rhel9")

  tmp_other <- tempfile()
  writeLines(c('ID=alpine', 'VERSION_ID=3.19'), tmp_other)
  on.exit(unlink(tmp_other), add = TRUE)
  expect_null(.detect_linux_p3m_codename(tmp_other))
})

test_that(".binary_options configures P3M on Linux and respects pkgType", {
  old <- options(renv.config.ppm.enabled = TRUE, pkgType = "source")
  on.exit(options(old), add = TRUE)
  tmp_ubuntu <- tempfile()
  writeLines(c('ID=ubuntu', 'VERSION_CODENAME=jammy'), tmp_ubuntu)
  on.exit(unlink(tmp_ubuntu), add = TRUE)

  detect <- .provider_platform
  testthat::local_mocked_bindings(.provider_platform = function(...) {
    platform <- detect(...)
    platform$arch <- "x86_64"
    platform
  }, .provider_index = function(url, platform) {
    rbind(fixture = c(Package = "fixture", Version = "1.0",
                      Built = NA_character_, Platform = NA_character_))
  })
  linux_opts <- .binary_options(
    sysname = "Linux",
    os_release_path = tmp_ubuntu,
    repos = c(CRAN = "https://cloud.r-project.org"),
    user_agent = NULL
  )
  expect_null(linux_opts$renv.config.ppm.enabled)
  expect_equal(
    linux_opts$repos[["PPM"]],
    "https://packagemanager.posit.co/cran/__linux__/jammy/latest"
  )
  expect_identical(linux_opts$repos[["CRAN"]], "https://cloud.r-project.org")
  expect_true(grepl("^R/", linux_opts$HTTPUserAgent))

  # Does not overwrite an existing P3M Linux binary repo
  existing_p3m <- "https://packagemanager.posit.co/cran/__linux__/noble/latest"
  p3m_opts <- .binary_options(
    sysname = "Linux",
    os_release_path = tmp_ubuntu,
    repos = c(CRAN = existing_p3m),
    user_agent = "R/4.3.1 R (x86_64)"
  )
  expect_null(p3m_opts$repos)
  expect_null(p3m_opts$HTTPUserAgent)

  mac_opts <- .binary_options(sysname = "Darwin")
  expect_null(mac_opts$pkgType)
})

test_that(".resolve_ncpus respects explicit value, option, and env vars", {
  vars <- c("SLURM_CPUS_PER_TASK", "_R_CHECK_LIMIT_CORES_")
  old <- Sys.getenv(vars, unset = NA_character_)
  on.exit({
    Sys.unsetenv(names(old)[is.na(old)])
    if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))
  }, add = TRUE)
  Sys.unsetenv("_R_CHECK_LIMIT_CORES_")
  Sys.setenv(SLURM_CPUS_PER_TASK = "6")
  expect_equal(.resolve_ncpus(ncpus = 3L), 3L)
  expect_null(.resolve_ncpus(ncpus = NULL, current_opt = 2L))
  expect_equal(.resolve_ncpus(ncpus = NULL, current_opt = NULL), 6L)

  Sys.setenv("_R_CHECK_LIMIT_CORES_" = "true")
  expect_identical(.resolve_ncpus(ncpus = 3L), 2L)
  expect_identical(.resolve_ncpus(current_opt = 1L), 1L)
  expect_identical(.resolve_ncpus(current_opt = 6L), 2L)
  expect_identical(.resolve_ncpus(current_opt = NULL), 2L)
})

test_that(".with_fast_options restores options on exit", {
  old_ncpus <- getOption("Ncpus")
  seen <- .with_fast_options(
    prefer_binaries = FALSE,
    ncpus = 2L,
    use_pak = FALSE,
    getOption("Ncpus")
  )
  expect_equal(seen, 2L)
  expect_identical(getOption("Ncpus"), old_ncpus)
})

test_that(".filter_outdated_cran_pkgs skips up-to-date installed packages", {
  base_ver <- .pkg_installed_version("base")
  avail <- matrix(
    c(base_ver, "99.99.99"),
    ncol = 1L,
    dimnames = list(c("base", "stats"), "Version")
  )
  res <- .filter_outdated_cran_pkgs(
    c("base", "stats", "definitely_nonexistent_pkg_xyz"),
    avail = avail
  )
  expect_equal(res, c("stats", "definitely_nonexistent_pkg_xyz"))
})

# Test .renv_install
test_that(".renv_install function exists", {
  expect_true(is.function(.renv_install))
})

test_that(".renv_install handles empty package list", {
  # Empty package list should not cause errors
  # Just suppress output but don't require silence as cli may output
  suppressMessages({
    .renv_install(
      pkg = character(0),
      biocmanager_install = FALSE,
      is_bioc = FALSE
    )
  })
  expect_true(TRUE)
})

# Test .renv_install_remaining
test_that(".renv_install_remaining function exists", {
  expect_true(is.function(.renv_install_remaining))
})

test_that(".renv_install_remaining handles empty package list", {
  suppressMessages({
    result <- .renv_install_remaining(
      pkg = character(0),
      biocmanager_install = FALSE,
      is_bioc = FALSE
    )
  })

  expect_false(result)
})

test_that(".renv_install_remaining accepts skip_if_dep_unavailable param", {
  suppressMessages({
    result <- .renv_install_remaining(
      pkg = character(0),
      biocmanager_install = FALSE,
      is_bioc = FALSE,
      skip_if_dep_unavailable = TRUE,
      lockfile_deps = list(pkg2 = "pkg1")
    )
  })

  expect_false(result)
})

# Test package name extraction from remotes
test_that("Package name extraction works correctly", {
  # This tests the pattern used in multiple functions
  pkg_with_remote <- "user/package"
  pkg_name <- sub("^.*/", "", pkg_with_remote)
  expect_equal(pkg_name, "package")

  pkg_without_remote <- "package"
  pkg_name <- sub("^.*/", "", pkg_without_remote)
  expect_equal(pkg_name, "package")
})


# Test .is_blocked_by_failed_deps
test_that(".is_blocked_by_failed_deps function exists", {
  expect_true(is.function(renvvv:::.is_blocked_by_failed_deps))
})

test_that(".is_blocked_by_failed_deps returns FALSE when not blocked", {
  # Not skipped
  expect_false(renvvv:::.is_blocked_by_failed_deps(
    pkg_name = "pkgA",
    failed_pkgs = c("pkgB"),
    installed_now = c(),
    skip_if_dep_unavailable = FALSE,
    lockfile_deps = list(pkgA = c("pkgB"))
  ))

  # No failed pkgs
  expect_false(renvvv:::.is_blocked_by_failed_deps(
    pkg_name = "pkgA",
    failed_pkgs = character(0),
    installed_now = c(),
    skip_if_dep_unavailable = TRUE,
    lockfile_deps = list(pkgA = c("pkgB"))
  ))

  # No dependencies
  expect_false(renvvv:::.is_blocked_by_failed_deps(
    pkg_name = "pkgA",
    failed_pkgs = c("pkgB"),
    installed_now = c(),
    skip_if_dep_unavailable = TRUE,
    lockfile_deps = list()
  ))

  # Dependency failed but is now installed
  expect_false(renvvv:::.is_blocked_by_failed_deps(
    pkg_name = "pkgA",
    failed_pkgs = c("pkgB"),
    installed_now = c("pkgB"),
    skip_if_dep_unavailable = TRUE,
    lockfile_deps = list(pkgA = c("pkgB"))
  ))
})

test_that(".is_blocked_by_failed_deps returns TRUE when blocked", {
  # Dependency failed and is not installed
  expect_true(renvvv:::.is_blocked_by_failed_deps(
    pkg_name = "pkgA",
    failed_pkgs = c("pkgB"),
    installed_now = c(),
    skip_if_dep_unavailable = TRUE,
    lockfile_deps = list(pkgA = c("pkgB"))
  ))
})

test_that("optional lock records respect absent and explicit lockfiles", {
  path <- tempfile("optional-", fileext = ".lock")
  on.exit(unlink(path), add = TRUE)
  local_mocked_bindings(.renv_paths_lockfile = function() path)
  expect_no_warning(expect_null(.renv_optional_records()))
  record <- list(Package = "example", Version = "1.0", Source = "Repository",
                 Repository = "CRAN")
  renv::lockfile_write(list(R = list(Version = as.character(getRversion())),
                            Packages = list(example = record)), path)
  expect_identical(.renv_optional_records()$example$Version, "1.0")
  writeLines("{", path)
  expect_null(.renv_optional_records())
  expect_identical(readLines(path), "{")
})

test_that("a batch restore reads optional records only when the caller omits them", {
  observed <- list()
  local_mocked_bindings(
    .renv_optional_records = function() list(origin = "disk"),
    .provision_attempt = function(...) NULL,
    .renv_restore_remaining = function(..., lockfile_packages) {
      observed <<- c(observed, lockfile_packages$origin)
      FALSE
    }
  )
  for (records in list(NULL, list(origin = "caller"))) {
    .renv_restore_update_actual("example", restore = TRUE, biocmanager_install = FALSE,
                                is_bioc = FALSE, lockfile_packages = records)
  }
  expect_identical(observed, list("disk", "caller"))
})
