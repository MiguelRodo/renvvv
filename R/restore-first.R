# Expand from changed inputs to their unresolved dependents only. In particular,
# a failed source build alone is never a reason to rerun the same command.
.restore_alternatives <- function(plan, previous, unresolved) {
  changed <- Filter(function(pkg) {
    rec <- plan$records[[pkg]]
    !identical(rec$Version, plan$requested[[pkg]]$Version)
  }, union(unresolved, names(plan$upgrades)))
  for (pkg in setdiff(unresolved, changed)) {
    rec <- plan$requested[[pkg]]
    why <- if (pkg %in% plan$rejected) {
      "Movement policy rejected a candidate."
    } else if (.policy_git(rec)) {
      "Preserving the Git identity."
    } else if (identical(rec$Source, "Bioconductor")) {
      "No compatible newer candidate in the selected Bioconductor release."
    } else "No compatible newer candidate selected."
    .strategy(pkg, " ", rec$Version, ". ", why)
  }
  if (!length(changed)) {
    .strategy("Skipping unchanged installation attempts.")
    return(NULL)
  }
  retry <- Filter(function(pkg) {
    pkg %in% changed || length(intersect(previous$closures[[pkg]], changed)) > 0L
  }, unresolved)
  cli::cli_alert_info("Trying compatible newer versions for {.pkg {changed}}.")
  plan$blocked <- union(plan$blocked, setdiff(names(plan$records), c(retry, changed, names(plan$reuse))))
  plan
}

.restore_keep_exact <- function(run, initial) {
  if (identical(run, initial)) return(initial)
  exact <- names(initial$states)[initial$states == "exact"]
  exact <- setdiff(exact, names(run$upgrades)[startsWith(run$states[names(run$upgrades)], "different@")])
  run$states[exact] <- initial$states[exact]
  run$rows[exact] <- initial$rows[exact]
  if (length(initial$acquisition)) {
    run$acquisition[exact] <- initial$acquisition[exact]
    run$origin[exact] <- initial$origin[exact]
  }
  run$source_failures <- union(run$source_failures,
    intersect(initial$source_failures, names(run$states)[run$states == "missing"]))
  run
}

.upgradeable <- function(record) {
  identical(record$Source, "Repository") && !record$Package %in% c("pak", "renv") &&
    !.policy_git(record) && is.null(record$Path) && is.null(record$RemoteUrl) &&
    !length(.policy_archive_fields(record))
}

# Keep the strongest floor for selection and each requesting client for
# publication, even if a different client introduced the strongest floor.
.upgrade_requests <- function(bound) {
  if (is.null(bound)) return(list())
  if (!is.null(bound$requests)) return(bound$requests)
  stats::setNames(list(bound), bound$client)
}

.upgrade_bound <- function(bound, request) {
  requests <- .upgrade_requests(bound)
  requests[[request$client]] <- request
  # Numeric version equality includes trailing zeros. Only a strict floor wins ties.
  wins_tie <- request$operator == ">" && identical(bound$operator, ">=")
  if (is.null(bound) || .recovery_version_ok(request$version, if (wins_tie) ">=" else ">", bound$version)) {
    bound <- request
  }
  bound$requests <- requests
  bound
}
