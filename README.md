
# renvvv

<!-- badges: start -->

[![R-CMD-check](https://github.com/MiguelRodo/renvvv/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/MiguelRodo/renvvv/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/MiguelRodo/renvvv/graph/badge.svg)](https://app.codecov.io/gh/MiguelRodo/renvvv)
<!-- badges: end -->

renvvv provides more robust `renv` restore and update functions that
keep going even when individual packages fail. Standard
`renv::restore()` stops on the first error; renvvv catches failures,
retries them individually, and reports what couldn't be installed — so
you don't lose progress on the packages that *can* be restored.

## Installation

To install the latest release, run:

``` r
# install.packages("devtools")
devtools::install_github("MiguelRodo/renvvv@latest")
```

Instead of `latest`, specific versions (e.g. `v0.2.0`) or minor (e.g. `v0.2`) or major (e.g. `v0`) versions may be specified.

To install the latest development version, run:

``` r
# install.packages("devtools")
devtools::install_github("MiguelRodo/renvvv")
```

## Usage

``` r
library(renvvv)

# Restore packages from lockfile — continues past individual failures
renvvv_restore()

# Update all lockfile packages to latest versions
renvvv_update()

# Restore first, then update
renvvv_restore_and_update()
```

All three functions handle CRAN, Bioconductor, and GitHub packages. Use
the `github` and `non_github` arguments to control which sources to
process.

### Machine-readable results

For automation such as renv-cache, opt in with `details = TRUE` on any of
the four provisioning functions. For example, with `jsonlite` installed:

```r
result <- renvvv::renvvv_restore(prefer_cache = TRUE, details = TRUE)
writeLines(
  jsonlite::toJSON(result, auto_unbox = TRUE, null = "null", na = "null"),
  "provisioning-result.json"
)
```

Use `result$status` to distinguish complete, partial and failed provisioning.
Unknown dependency compatibility does not count as complete. Check each
package's `lockfile_match` before treating a cache substitution as exact.
With the serialization settings above, collections stay JSON arrays even
with zero or one item. See `?renvvv::provisioning_results` for the schema.

## License

MIT
