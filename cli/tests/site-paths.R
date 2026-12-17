# Exercise the system registration without installing anything outside the fixture.
dispatch <- readLines(commandArgs(TRUE)[1L])
root <- tempfile()
stopifnot(dir.create(root))
setwd(root)
root <- normalizePath(getwd())
profile <- file.path(root, "profile.R")
storage <- file.path(root, "renv")
site <- file.path(root, "Rprofile.site")
dispatch <- gsub('R.home("etc")', 'getwd()', dispatch, fixed = TRUE)
dispatch <- gsub('"/usr/local/share/r-packages/profile.R"', 'file.path(getwd(), "profile.R")',
                 dispatch, fixed = TRUE)
dispatch <- gsub('"/r-packages/renv"', 'file.path(getwd(), "renv")', dispatch, fixed = TRUE)
for (expr in parse(text = dispatch)) {
  if (is.call(expr) && identical(expr[[2L]], quote(.r_packages))) eval(expr)
}

dir.create("regular")
dir.create("workspace")
stopifnot(file.symlink("workspace", storage))
writeLines(c(
  '.libPaths(c("regular", .libPaths()))',
  'if (!nzchar(Sys.getenv("RENV_PATHS_LIBRARY_ROOT")))',
  '  Sys.setenv(RENV_PATHS_LIBRARY_ROOT = file.path(getwd(), "renv/library/abi"))'
), profile)
poison <- "stop('unexpected startup')"
writeLines(poison, site)
writeLines(poison, ".Rprofile")
Sys.unsetenv("R_PACKAGES_MODE")
.r_packages()
stopifnot(!nzchar(Sys.getenv("RENV_PATHS_LIBRARY_ROOT")))
writeLines(c(poison, sprintf('source("%s", local = TRUE)', profile)), site)
Sys.setenv(R_PACKAGES_MODE = "off")
.r_packages()
stopifnot(!nzchar(Sys.getenv("RENV_PATHS_LIBRARY_ROOT")))
Sys.unsetenv("R_PACKAGES_MODE")
.r_packages()
stopifnot(.libPaths()[1L] == file.path(root, "regular"),
          Sys.getenv("RENV_PATHS_LIBRARY_ROOT") == file.path(root, "workspace/library/abi"))
Sys.setenv(RENV_PATHS_LIBRARY_ROOT = file.path(storage, "library/explicit"))
.r_packages()
stopifnot(Sys.getenv("RENV_PATHS_LIBRARY_ROOT") == file.path(storage, "library/explicit"))
stopifnot(file.rename(profile, "other.R"), file.symlink("other.R", profile),
          inherits(try(.r_packages(), silent = TRUE), "try-error"))
