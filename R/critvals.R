# Critical values are loaded privately from R/sysdata.rda. Rebuild them from
# data-raw/critical-values.csv with data-raw/build-critical-values.R.
# Source references and migration-audit limits: data-raw/README.md.
.kardl_critical_lookup <- function(method, case, k, n = "asymptotic") {
  key <- paste(case, k, n, sep = ":")
  result <- .kardl_critical_values[[method]][[key]]
  if (is.null(result)) {
    stop("Unsupported critical-value lookup for ", method, ": ", key,
      call. = FALSE
    )
  }
  result
}

# PSS t tables retain the existing aliases II -> III and IV -> V.
# Their statistical suitability is a separate deterministic-case audit.
psst_critvals <- function(case, k, ...) {
  case <- if (case %in% c(2, 4)) case + 1 else case
  .kardl_critical_lookup("psst", case, k)
}

pssf_critvals <- function(case, k, ...) {
  .kardl_critical_lookup("pssf", case, k)
}

# obs_number remains the internal 1-based index, not the observation count.
narayan_critvals <- function(case, k, obs_number, ...) {
  .kardl_critical_lookup("narayan", case, k, n = 25 + 5 * obs_number)
}
