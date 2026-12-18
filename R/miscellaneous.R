#' Merge Lists with Priority to the First Argument
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The first list of values takes precedence. When both lists have items with
#' the same names, the values from the first list will be applied. In merging
#' the two lists, priority is given to the left list, so if there are
#' overlapping items, the corresponding value from the left list will be used
#' in the merged result.
#'
#' @param first The first list
#' @param second The second list
#' @param ... Additional lists to merge
#'
#' @return A merged list with unique names, prioritizing values from the first
#'         list in case of name conflicts.
#'
#' @export
#' @seealso \code{\link[base]{append}}
#'
#' @details
#' The \code{lmerge()} function is designed to merge multiple lists while
#' giving precedence to the values in the first list. This function is
#' particularly useful when you want to combine settings or parameters from
#' multiple sources while ensuring that the primary source (the first list)
#' takes priority over others.
#'
#' For right merge, a user can simply swap the order of the lists to give
#' priority to the second list. For example, \code{lmerge(b, a)} will prioritize
#' values from list \code{b} over those in list \code{a}.
#'
#' @examples
#'
#' a <- list(
#'   "a" = "first a", "b" = "second a",
#'   "c" = list("w" = 12, "k" = c(1, 3, 6))
#' )
#' b <- list("a" = "first b", "b" = "second b", "d" = 14, "e" = 45)
#' myMerged <- lmerge(a, b)
#' print(unlist(myMerged))
#'
#' # for right merge
#' myMerged <- lmerge(b, a)
#' print(unlist(myMerged))
#'
#' # for more than two lists
#' myMerged <- lmerge(a, b, c("v1" = 11, 22, 3, "v5" = 5))
#' print(unlist(myMerged))
#'
#' # for more than two lists with nested lists
#' m2 <- list(
#'   "m1" = "kk2",
#'   "m1.2.3" = list(
#'     "m1.1.1" = 333, "m.1.4" = 918,
#'     "m.1.5" = 982, "m.1.6" = 981,
#'     "m.1.7" = 928
#'   )
#' )
#' m3 <- list(
#'   "m1" = "kk23", "m2.3" = 2233,
#'   "m1.2.4" = list(
#'     "m1.1.1" = 333444, "m.1.5" = 982,
#'     "m.1.6" = 91, "m.1.7" = 928
#'   )
#' )
#' a <- c(32, 34, 542, "k" = 35)
#' b <- c(65, "k" = 34)
#'
#' h1 <- lmerge(a, m2)
#' print(unlist(h1))
#'
#' h2 <- lmerge(a, b, m2, m3, list("m1.1" = 4))
#' print(unlist(h2))
lmerge <- function(first, second, ...) {
  a <- first
  b <- second
  other_args <- list(...)
  for (v in seq_along(a)) {
    n <- names(a[v])
    if (isFALSE(is.list(b[n]))) {
      if (nzchar(n)) {
        no <- which(names(b) == n)
        if (length(no) > 0) {
          b <- b[-no]
        }
      }
    } else {
      b[n] <- NULL
    }
  }
  o <- c(a, b)
  if (length(other_args) > 0) {
    for (q in seq_along(other_args)) {
      b2 <- other_args[q][[1]]
      for (v in seq_along(o)) {
        n <- names(o[v])
        if (isFALSE(is.list(b2[n]))) {
          if (nzchar(n)) {
            no <- which(names(b2) == n)
            if (length(no) > 0) {
              b2 <- b2[-no]
            }
          }
        } else {
          b2[n] <- NULL
        }
      }
      o <- c(o, b2)
    }
  }
  o
}

#' Parse Formula Variables
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The \code{parse_formula()} function analyzes a given formula to identify and
#' extract variables that match specified patterns. It is particularly useful
#' for isolating variables enclosed within certain functions or constructs in
#' the formula, such as \code{asym()}, \code{det()}, or any user-defined
#' patterns.
#'
#' @param formula The initial formula for the model, typically specified using
#'        R's formula syntax (e.g., \code{y ~ x + f(x1 + x2)}).
#'
#' @return A list containing:
#' \itemize{
#' \item \code{response}: The response variable(s) extracted from the formula.
#' \item \code{intercept}: A logical value indicating whether the formula
#'       includes an intercept (default is TRUE).
#' \item \code{dot}: A logical value indicating whether the formula includes
#'       a dot (.) representing all other variables (default is FALSE).
#' \item \code{outside}: A vector of variables that are outside any specified
#'       patterns. It includes the variables that are not detected within the
#'       specified patterns in the formula.
#' \item \code{inside}: A list where each element corresponds to a detected
#'       pattern (e.g., function name) and contains the variables found inside
#'       that pattern. For example, if the formula includes
#'       \code{asym(x1 + x2)}, the \code{inside} list will have an element
#'       named "asym" containing the variables "x1" and "x2". This allows for
#'       easy identification of variables that are part of specific constructs
#'       in the formula.
#' }
#'
#' @export
#'
#' @seealso \code{\link[stats]{formula}} and \code{\link[base]{gregexpr}}
#'
#' @srrstats {G2.4c} Provide explicit conversion to character via as.character()
#'   (and not paste or paste0).
#' Evidence: R/prepare.R; R/miscellaneous.R.
#' @srrstats {G2.6} Software which accepts one-dimensional input should ensure
#'   values are appropriately pre-processed regardless of class structures.
#' Evidence: R/prepare.R; R/miscellaneous.R.
#' @srrstats {G2.3b} Either use tolower() or equivalent to ensure input of
#'   character parameters is not case dependent, or explicitly document that
#'   parameters are strictly case-sensitive.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @examples
#'
#' # Parse formulas containing various collection types like ()
#' formula_ <- y ~ x + det(s - gg - d) + asymS(d2 - rr + s) -
#'   mm(y1 + y2 + y3) + asym(k1 + k2 + k3) + trend - huseyin
#' # Extract variables
#' parse_formula_vars(formula_)
parse_formula_vars <- function(formula) {
  if (is.character(formula)) {
    formula <- as.formula(formula)
  }

  response <- all.vars(formula[[2]])
  rhs <- formula[[3]]

  res0 <- list(
    response = response,
    intercept = TRUE,
    dot = FALSE,
    outside = character(0),
    inside = list()
  )

  parse_rhs <- function(expr, current_fun = NULL, res) {
    # Symbol
    if (is.symbol(expr)) {
      v <- as.character(expr)

      if (v == ".") {
        res$dot <- TRUE
        return(res)
      }

      if (is.null(current_fun)) {
        res$outside <- unique(c(res$outside, v))
      } else {
        res$inside[[current_fun]] <-
          unique(c(res$inside[[current_fun]], v))
      }
      return(res)
    }

    # Numeric constants (0 or 1)
    if (is.numeric(expr)) {
      if (expr == 0) {
        res$intercept <- FALSE
      }
      return(res)
    }

    # Call
    if (is.call(expr)) {
      fname <- as.character(expr[[1]])

      # +
      if (fname == "+") {
        for (i in 2:length(expr)) {
          res <- parse_rhs(expr[[i]], current_fun, res)
        }
        return(res)
      }

      # -
      if (fname == "-") {
        res <- parse_rhs(expr[[2]], current_fun, res)
        if (length(expr) == 3) {
          if (is.numeric(expr[[3]]) && expr[[3]] == 1) {
            res$intercept <- FALSE
          } else {
            res <- parse_rhs(expr[[3]], current_fun, res)
          }
        }
        return(res)
      }

      # Function calls (myu(), hjj(), etc.)
      if (!(fname %in% c("*", "/", "^", ":"))) {
        if (is.null(res$inside[[fname]])) {
          res$inside[[fname]] <- character(0)
        }
        for (i in 2:length(expr)) {
          res <- parse_rhs(expr[[i]], fname, res)
        }
        return(res)
      }
    }

    res
  }

  parse_rhs(rhs, NULL, res0)
}


#' Batch Control
#'
#' The \code{batch_control()} function is designed to manage the execution of
#' tasks in batches. It calculates the starting and ending row indices for a
#' given batch based on the total number of tasks and the specified batch
#' format. The function supports both single batch execution (where all tasks
#' are processed at once) and multiple batch execution (where tasks are divided
#' into specified batches).
#'
#' @param spec A list containing the necessary information for batch control,
#' including:
#' \itemize{
#' \item \code{args_info$batch}: A string specifying the batch format.
#' \item \code{extracted_info$lag_rows_number}: The total number of tasks (rows)
#'  to be processed.
#' }
#' @return A list containing:
#' \itemize{
#' \item \code{start_row}: The starting row index for the current batch.
#' \item \code{end_row}: The ending row index for the current batch.
#' \item \code{batch_size}: The number of tasks in the current batch.
#' }
#' @noRd
#'

batch_control <- function(spec) {
  if (spec$args_info$batch == "1/1") {
    start_row <- 1
    end_row <- spec$extracted_info$lag_rows_number

    batch_size <- spec$extracted_info$lag_rows_number
  } else {
    if (!grepl("^\\d+/\\d+$", spec$args_info$batch)) {
      stop(
        "Invalid batch format. Use 'x/y', where x is the batch number and y ",
        "is the total number of batches.",
        call. = FALSE
      )
    }
    # Extract batch number and total batches
    batch_parts <- as.numeric(
      strsplit(spec$args_info$batch, "/", fixed = TRUE)[[1]]
    )
    current_batch <- batch_parts[1]
    total_batches <- batch_parts[2]

    # Validate batch numbers
    if (current_batch < 1 || current_batch > total_batches) {
      warning(
        "Batch number must be between 1 and the total number of batches. ",
        "Current batch changed to 1.",
        call. = FALSE
      )
      current_batch <- 1
    }

    # Calculate the range of tasks for the current batch
    batch_size <- ceiling(spec$extracted_info$lag_rows_number / total_batches)
    start_row <- (current_batch - 1) * batch_size + 1
    end_row <- min(
      current_batch * batch_size,
      spec$extracted_info$lag_rows_number
    )
    if (start_row > spec$extracted_info$lag_rows_number) {
      start_row <- end_row <- 0
    }
  }
  list(
    start_row = start_row,
    end_row = end_row,
    batch_size = batch_size
  )
}


#' Display Progress Bar
#'
#' The \code{progress_bar()} function provides a visual representation of the
#' progress of a task in the console. It calculates the percentage of completion
#'  based on the current and total values and displays a progress bar
#'  accordingly. The function also allows for additional strings to be displayed
#'   alongside the progress bar for more context.
#' @param current The current progress value (e.g., number of tasks completed).
#' @param total The total value representing the completion point (e.g., total
#' number of tasks).
#' @param additional_strings Optional additional strings to display alongside
#' the progress bar for more context.
#' @param verbose A logical value indicating whether to display the progress bar
#'  (default is TRUE to show progress).
#' @param use_message A logical value indicating whether to use the
#' \code{message()} function for output (CRAN-friendly but no overwrite) instead
#'  of \code{cat()} (which overwrites in the console). Default is FALSE, meaning
#'   \code{cat()} will be used for an overwriting progress bar.
#' @return Invisibly returns NULL. The primary purpose of this function is to
#' display the progress bar in the console, and it does not return any
#' meaningful value.
#' @noRd
#'

progress_bar <- function(
  current,
  total,
  additional_strings = "",
  verbose = TRUE,
  use_message = FALSE
) {
  if (!interactive()) {
    return(invisible())
  } # Skip in non-interactive environments

  percentage <- floor(current / total * 100)
  total_lines <- 50
  display_arr <- c(" ", "_", " ")
  if (current == total) {
    animate <- display_arr[3]
  } else {
    animate <- display_arr[(current %% 2) + 1]
  }

  the_first_times <- floor(percentage * total_lines / 100)
  the_second_times <- total_lines - the_first_times
  the_first_part <- strrep("#", the_first_times)
  the_second_part <- strrep(" ", the_second_times)
  txt <- sprintf(
    "%% %s [ %s%s%s ] %s/%s %s",
    percentage,
    the_first_part,
    animate,
    the_second_part,
    current,
    total,
    additional_strings
  )
  if (verbose) {
    if (use_message) {
      message(txt) # CRAN-friendly but no overwrite
    } else {
      cat("\r", txt) # Overwrite in console
      flush.console()
    }
  }
}

#' Replace Lag Variable in String
#'
#' The \code{replace_lag_var()} function is designed to replace placeholders
#' for variable names and lag values in a given string. It takes a string with
#' placeholders, a variable name (or vector of variable names), and a new lag
#' value, and returns the string with the placeholders replaced accordingly.
#' This function is particularly useful for dynamically generating strings that
#' involve lagged variables in time series analysis or similar contexts.
#'
#' @param string The input string containing placeholders for variable names
#'        and lag values. The placeholders should be in the format
#'        \code{var_name} for variable names and \code{lag} for lag values.
#' @param var_name A character vector of variable names to replace the
#'        \code{var_name} placeholder in the input string. If a single variable
#'        name is provided, it will replace the placeholder once. If a vector
#'        of variable names is provided, the function will return a vector of
#'        strings with each variable name replacing the placeholder in the
#'        input string.
#' @param new_lag A character or numeric value to replace the \code{lag}
#'        placeholder in the input string. This value will be used to indicate
#'        the lag value in the resulting string(s).
#'
#' @return A string or a vector of strings with the \code{var_name} and
#'         \code{lag} placeholders replaced by the provided variable names and
#'         lag value. If a single variable name is provided, the function
#'         returns a single string. If a vector of variable names is provided,
#'         the function returns a vector of strings, each with the
#'         corresponding variable name replaced in the input string.
#'
#' @noRd

replace_lag_var <- function(string, var_name, new_lag) {
  var_name <- as.character(var_name)

  if (length(var_name) == 1) {
    gsub(
      "{var_name}",
      var_name,
      gsub("{lag}", new_lag, string, fixed = TRUE),
      fixed = TRUE
    )
  } else {
    vapply(
      var_name,
      function(var) {
        gsub(
          "{var_name}",
          var,
          gsub("{lag}", new_lag, string, fixed = TRUE),
          fixed = TRUE
        )
      },
      character(1)
    )
  }
}
