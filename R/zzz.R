# =============================================================================
# Global settings environment
# =============================================================================

.kardl_settings_env <- new.env(parent = emptyenv())

# Default values stored as a list (used for reset)
.kardl_settings_env_default <- list(
  data = NULL,
  formula = NULL,
  maxlag = 4L,
  mode = "quick",
  criterion = "AIC",
  different_asym_lag = TRUE,
  asym_prefix = c(),
  asym_suffix = c("_POS", "_NEG"),
  long_coef = "L{lag}.{var_name}",
  short_coef = "L{lag}.d.{var_name}",
  batch = "1/1",
  print_wrap = NULL,
  lag_notation = "kardl"
)

.kardl_lag_notations <- c("kardl", "dynlm", "eviews", "stata", "math")

# Initialize the environment with defaults
local({
  for (nm in names(.kardl_settings_env_default)) {
    .kardl_settings_env[[nm]] <- .kardl_settings_env_default[[nm]]
  }
})

#' Set kardl Package Options
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' This function allows users to set options for the kardl package. Users can
#' specify named arguments to set options or call the function without arguments
#'  to retrieve all current settings.
#'
#' @param ... Named arguments corresponding to the options to be set. Valid
#' option names include those defined in the kardl package settings.
#'
#' @return If no arguments are provided, returns all options as a list. If named
#'  arguments are provided, sets those options and returns the updated list.
#' @section Lag and difference notation:
#' Set `lag_notation` to one of the following case-sensitive values.
#' The setting is read when a fitted model or summary is printed, so it applies
#' to summaries made before the setting changed. It also applies to printed
#' long-run coefficients and bounds and symmetry hypotheses.
#'
#' | Setting | First lag | First difference | Difference at t-1 | Difference at
#' t-2 |
#' | --- | --- | --- | --- | --- |
#' | `"kardl"` (default) | `L1.x` | `L0.d.x` | `L1.d.x` | `L2.d.x` |
#' | `"dynlm"` | `L(x, 1)` | `d(x)` | `L(d(x), 1)` | `L(d(x), 2)` |
#' | `"eviews"` | `x(-1)` | `D(x)` | `D(x(-1))` | `D(x(-2))` |
#' | `"stata"` | `L.x` | `D.x` | `LD.x` | `L2D.x` |
#' | `"math"` | `x[t-1]` | \eqn{\Delta\mathrm{x[t]}}{Δx[t]} |
#' \eqn{\Delta\mathrm{x[t-1]}}{Δx[t-1]} | \eqn{\Delta\mathrm{x[t-2]}}{Δx[t-2]} |
#'
#' The styles follow [dynlm formula and coefficient
#' notation](https://cran.r-project.org/package=dynlm), [EViews expression
#' notation](https://www.eviews.com/help/helpintro.html)
#' with uppercase `D`, and [Stata time-series operator
#' syntax](https://www.stata.com/manuals/u.pdf) in its uppercase canonical form.
#' The mathematical style uses UTF-8 Greek capital delta (U+0394). In
#' non-UTF-8 locales it uses ASCII `D `, as in `D x[t-1]`. A lagged difference
#' is a first difference evaluated at an earlier time.
#'
#' Printed coefficient labels retain asymmetric component names such as
#' `x_POS` and `x_NEG`. A supplied or ambiguous name keeps its original label.
#' The fitted formula, call, model matrix, and names returned by `coef()`,
#' `vcov()`, and `kardl_extract()` keep their fit-time form. With alternate
#' styles,
#' coefficient tables can exceed `print_wrap` to keep each row aligned.
#' @seealso  \code{\link{kardl_get}}, \code{\link{kardl_reset}}
#'
#' @srrstats {G2.3a} Use match.arg() or equivalent where applicable to only
#'   permit expected values.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G2.4} Provide appropriate mechanisms to convert between different
#'   data types.
#' Evidence: R/prepare.R; R/miscellaneous.R.
#' @export
#' @examples
#' # Get default options
#' kardl_get("maxlag", "mode")
#' # Set options
#' kardl_set(maxlag = 5, mode = "grid")
#' # Get specific options
#' kardl_get("maxlag", "mode")
#'
#' # To have the updated settings available in the global environment, assign
#' # the output to a variable:
#' my_settings <- kardl_set(
#'   long_coef = "LongRun_{var_name}",
#'   short_coef = "ShortRun_{var_name}"
#' )
#' # Now my_settings contains the updated settings, and the kardl package
#' # will use these settings for subsequent operations.
#' my_settings$long_coef
#' my_settings$maxlag
#'
#' # Demonstrate setting print_wrap option
#' kardl_set(print_wrap = 80L)
#'
#' # Reset to defaults after demonstrating custom settings
#' kardl_reset()
#'
#' # Change notation after fitting and summarizing
#' fit <- kardl(DriversKilled ~ PetrolPrice, Seatbelts, mode = c(1, 2))
#' fit_summary <- summary(fit)
#' kardl_set(lag_notation = "dynlm")
#' print(fit)
#' kardl_set(lag_notation = "math")
#' print(fit_summary)
#' kardl_reset()
kardl_set <- function(...) {
  args <- list(...)

  # Set named arguments
  if (length(args) > 0 && !is.null(names(args))) {
    invalid <- setdiff(names(args), names(.kardl_settings_env_default))
    if (length(invalid) > 0) {
      stop(sprintf("Invalid option(s): %s", toString(invalid)),
        call. = FALSE
      )
    }

    if ("lag_notation" %in% names(args)) {
      for (notation in args[names(args) == "lag_notation"]) {
        if (!is.character(notation) || length(notation) != 1L ||
              !is.null(dim(notation)) || !notation %in% .kardl_lag_notations) {
          stop(
            paste0(
              "Invalid value for `lag_notation`. ",
              'Use "kardl", "dynlm", "eviews", "stata", or "math".'
            ),
            call. = FALSE
          )
        }
      }
    }

    # Assign new values
    for (name in names(args)) {
      .kardl_settings_env[[name]] <- args[[name]]
    }
  }

  # Return behavior

  invisible(as.list(.kardl_settings_env))
}


#' Get kardl Package Options
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' This function retrieves the current settings of the kardl package. Users can
#' specify option names to get their values or call the function without
#' arguments to retrieve all current settings.
#'
#' @param ... Option names to retrieve. If no arguments are provided, all
#' options will be returned.
#'
#' @export
#' @examples
#'
#' # Get all options
#' kardl_get()
#' # Get specific options
#' kardl_get("maxlag", "mode")
#'
#' # Note: In interactive use, avoid calling kardl_get() directly to prevent
#' # cluttering the console.
#'
#' a <- kardl_get()
#' a$asym_suffix
#'
#' # To reset options and then get a default option:
#' mydefaults <- kardl_reset()
#' mydefaults$maxlag
#'
#' @return If no arguments are provided, returns all options as a list. If
#' specific option names are provided, returns their values.
#'
#' @seealso \code{\link{kardl_set}}, \code{\link{kardl_reset}}
#'
#' @srrstats {G2.3a} Use match.arg() or equivalent where applicable to only
#'   permit expected values.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
kardl_get <- function(...) {
  names_requested <- c(...)

  # Return all settings if no arguments
  if (length(names_requested) == 0) {
    return(as.list(.kardl_settings_env)) # nolint: return_linter.
  }

  # Check for invalid names
  invalid <- setdiff(names_requested, names(.kardl_settings_env_default))
  if (length(invalid) > 0) {
    stop(sprintf("Option(s) not found: %s", toString(invalid)),
      call. = FALSE
    )
  }

  # Extract requested values
  result <- lapply(names_requested, function(name) {
    .kardl_settings_env[[name]]
  })
  names(result) <- names_requested

  # Return single value directly if only one requested
  if (length(result) == 1) {
    result[[1]]
  } else {
    result
  }
}


#' Reset kardl Package Options to Default Values
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' This function resets kardl package options to their default values.
#'
#' @param exclude Character vector of setting names that should not be reset.
#' These settings retain their current values. By default, all settings are
#' reset.
#'
#' @return A list of the settings after reset, returned invisibly.
#' @export
#' @seealso \code{\link{kardl_set}}, \code{\link{kardl_get}}
#' @examples
#' kardl_set(criterion = "BIC", different_asym_lag = FALSE)
#'
#' # Reset all settings to defaults except "criterion"
#' kardl_reset(exclude = "criterion")
#'
#' # Get the current settings to verify the reset
#' print(kardl_get("criterion"))
#'
#' # This will show "BIC" since it was excluded from the reset,
#' # while other settings will be reset to their defaults.
#' print(kardl_get("different_asym_lag"))
kardl_reset <- function(exclude = NULL) {
  # Validate input
  if (!is.null(exclude) && !is.character(exclude)) {
    stop("`exclude` must be a character vector of setting names.")
  }

  # Get all setting names
  all_names <- names(.kardl_settings_env_default)

  # Check validity of exclude
  if (!is.null(exclude)) {
    invalid <- setdiff(exclude, all_names)
    if (length(invalid) > 0) {
      stop("Invalid setting(s) in `exclude`: ", toString(invalid))
    }
  }

  to_reset <- setdiff(all_names, exclude)
  rm(list = to_reset, envir = .kardl_settings_env)

  # Repopulate defaults only for those
  for (nm in to_reset) {
    .kardl_settings_env[[nm]] <- .kardl_settings_env_default[[nm]]
  }

  invisible(as.list(.kardl_settings_env))
}
