test_that("inspection and recovery share hard dependency names and bounds", {
  forms <- list(
    c("foo (>= 1.2-3)", "bar", "R (>= 4)"),
    list("foo (>= 1.2-3)", "bar", "R (>= 4)"),
    list(foo = ">= 1.2-3", bar = "*", R = ">= 4"),
    "foo (>= 1.2-3), bar, R (>= 4)"
  )
  expected <- .recovery_hard_deps(forms[[1]])
  expect_identical(expected$package, c("foo", "bar", "R"))
  expect_identical(expected$operator, c(">=", "", ">="))
  expect_identical(expected$version, c("1.2-3", "", "4"))
  for (x in forms) {
    expect_identical(.recovery_hard_deps(x), expected)
    expect_identical(.deps_from_requirements_pkg(list(Requirements = x)), expected$package)
    for (field in .strong_fields) {
      record <- stats::setNames(list(x), field)
      expect_identical(.policy_deps(record), expected)
      expect_identical(.extract_pkg_deps(record), c("foo", "bar"))
    }
  }
  records <- list(a = list(Requirements = list("foo", "bar", "foo")),
                  b = list(Depends = "R, foo (>= 1)", LinkingTo = "foo, baz"),
                  c = list(Imports = list()), d = list())
  expect_identical(.renv_lockfile_deps_get(records),
                   list(a = c("foo", "bar"), b = c("foo", "baz"), c = character(), d = character()))
  expect_identical(.policy_deps(records$b)$version, c("", "1", "", ""))
  expect_identical(.policy_pending(records, "b"), c("a", "c", "d"))
  for (empty in list(NULL, NA_character_, "", character(), list())) {
    expect_identical(.parse_dep_field(empty), character())
    expect_identical(.extract_pkg_deps(list(Imports = empty)), character())
  }
})

test_that("malformed bounds are not converted into package requests", {
  for (bad in list("foo (bad)", "foo (>= 2..0)", "foo (=> 1.0)", "foo (>= )",
                   list(foo = "not a bound"), list("foo (== 3-)"), "foo (1.2)")) {
    expect_identical(.extract_pkg_deps(list(Imports = bad)), NA_character_)
    expect_identical(.deps_from_requirements_pkg(list(Requirements = bad)), NA_character_)
    expect_identical(.policy_deps(list(Depends = bad))$package, NA_character_)
  }
  record <- list(Requirements = list("bar"), Imports = "foo (bad), baz")
  scope <- .restore_subset(list(Packages = list(A = record, foo = list(), bar = list(), baz = list())),
                           "A", character())
  expect_setequal(as.character(scope$dependencies), c("bar", "baz"))
})

test_that("keyed requirements survive a real renv lockfile read", {
  path <- tempfile(fileext = ".lock")
  writeLines('{"Packages":{"A":{"Package":"A","Version":"1.0",
    "Requirements":{"foo":">= 1.0","bar":"*"}},
    "foo":{"Package":"foo","Version":"1.0"},"bar":{"Package":"bar","Version":"2.0"}}}', path)
  lock <- renv::lockfile_read(path)
  expect_setequal(.deps_from_requirements_pkg(lock$Packages$A), c("foo", "bar"))
  expect_setequal(as.character(.restore_subset(lock, "A", character())$dependencies), c("foo", "bar"))
})

test_that("discovery cannot drop a malformed project bound and install the bare name", {
  sb <- .recovery_sandbox()
  lock <- list(R = list(Repositories = list(CRAN = .recovery_file_url(sb$root))), Packages = list())
  testthat::local_mocked_bindings(.scan_cached = function(pkg, ...) {
    expect_identical(pkg, "bar")
    list(desc = list(Package = pkg, Version = "1.0"), repo = "CRAN")
  })
  for (imports in c("foo_bar, bar", "foo (bad), bar", "foo>=1.0, bar")) {
    writeLines(c("Package: Example", "Version: 1.0", paste("Imports:", imports),
                 "Suggests: baz (bad)"), file.path(sb$project, "DESCRIPTION"))
    scan <- .restore_scan(sb$project, lock, sb$library)
    expect_identical(names(scan$records), "bar")
    if (imports == "foo_bar, bar") {
      expect_match(scan$unresolved[["scan"]], "Invalid package names")
    } else {
      expect_match(scan$unresolved[["foo"]], "Invalid version requirement")
    }
    expect_false("baz" %in% names(scan$unresolved))
  }
  if ("dev" %in% names(formals(renv::dependencies))) {
    expect_setequal(.discover_dependencies(sb$project, dev = TRUE)$rejected, c("foo", "baz"))
  }
})

test_that("invalid discovery names stay out of requests and diagnostics", {
  testthat::local_mocked_bindings(.project_dependencies = function(...) {
    data.frame(Package = c(NA, "", "bad.", "https://user:secret@host/pkg", "bar"),
               Require = c("", "", "", "=>", ""), Version = "", Type = "Imports")
  })
  scan <- .discover_dependencies(tempdir())
  expect_identical(scan$deps$Package, "bar")
  expect_identical(names(scan$selected), "bar")
  expect_length(scan$rejected, 0L)
  expect_match(scan$issue, "Invalid package names rejected: 4")
  expect_false(any(grepl("secret", unlist(scan))))
})
