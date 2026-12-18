#' Print method for kardl objects with wrapped output
#'
#' This function captures the output of the print method for kardl objects and
#' wraps lines that exceed a specified width. It is useful for ensuring that
#' printed output is readable and fits within a desired width, especially
#' in console environments.
#'
#' @param x The kardl object to be printed.
#' @param width The maximum width of the output lines. Lines exceeding this
#'  width will be wrapped. Default is 80 characters.
#' @param ... Additional arguments passed to the print method of the kardl
#'  object.
#'
#' @return Invisibly returns the original kardl object after printing.
#' @noRd

kardl_print_wrapped <- function(expr) {
  wrap_width <- kardl_get("print_wrap")

  if (is.null(wrap_width)) {
    force(expr)
  } else {
    out <- capture.output(force(expr))

    out <- unlist(lapply(out, function(line) {
      if (nchar(line, type = "width") > wrap_width) {
        strwrap(line, width = wrap_width, exdent = 2)
      } else {
        line
      }
    }), use.names = FALSE)

    cat(out, sep = "\n")
  }

  invisible(NULL)
}

#' Concatenates and prints text with optional wrapping
#'
#' This function concatenates the provided text arguments and prints them to
#' the console. If a wrapping width is set using
#' `kardl_set("print_wrap", width)`, the output will be wrapped to fit within
#' that width. Otherwise, it will print normally.
#'
#' @param ... Text arguments to be concatenated and printed.
#' @param sep A character string to separate the terms. Default is an empty
#' string.
#' @param fill A logical value indicating whether to fill the output. Default
#' is FALSE.
#' @param indent An integer specifying the number of spaces to indent the
#' output.
#'
#' @return Invisibly returns NULL after printing the concatenated text.
#' @noRd
kardl_cat <- function(..., sep = "\n", fill = FALSE, indent = 0L,
                      exdent = indent) {
  wrap_width <- kardl_get("print_wrap")

  txt <- paste(...)

  if (is.null(wrap_width)) {
    cat(strrep(" ", indent), txt, "\n", sep = "", fill = fill)
  } else {
    cat(
      strwrap(txt,
        width = wrap_width, indent = indent,
        exdent = exdent
      ),
      sep = sep,
      fill = fill
    )
  }

  invisible(NULL)
}
#' Print and summary methods for kardl objects
#' @description
#' These methods provide custom print and summary outputs for various kardl
#' object classes, including `
#' kardl_mplier`, `kardl_boot`, `kardl_longrun`, `kardl_symmetric`, and
#' `kardl_test`. The print methods display key information about the object,
#' while the summary methods provide detailed summaries of the results, i
#' ncluding statistical tests and decisions.
#'
#'
#' @export
#' @method print kardl_mplier
#' @noRd
print.kardl_mplier <- function(x, ...) {
  kardl_print_wrapped({
    cat("kardl Dynamic Multiplier Object\n")
    cat("Horizon:", x$horizon, "\n")
    print(x$mpsi, ...)
  })
  invisible(x)
}


#' @export
#' @method summary kardl_mplier
#' @noRd
summary.kardl_mplier <- function(object, ...) {
  out <- list(
    horizon = object$horizon,
    summary = summary(object$mpsi, ...)
  )
  class(out) <- "summary.kardl_mplier"
  out
}

#' @export
#' @method print summary.kardl_mplier
#' @noRd
print.summary.kardl_mplier <- function(x, ...) {
  kardl_print_wrapped({
    cat("Summary of Dynamic Multipliers\n")
    cat("Horizon:", x$horizon, "\n\n")
    print(x$summary, ...)
  })
  invisible(x)
}

#' @export
#' @method print kardl_boot
#' @noRd
print.kardl_boot <- function(x, ...) {
  kardl_print_wrapped({
    cat("kardl Bootstrap Results\n")
    cat("Confidence level:", x$level, "%\n")
    if (!is.null(x$bootstrap_info)) {
      cat(
        "Intervals:", x$bootstrap_info$interval,
        "for signed asymmetry differences\n"
      )
      cat(
        "Successful / failed replications:", x$bootstrap_info$successful,
        "/", x$bootstrap_info$failed, "\n"
      )
    }
    cat("Horizon:", x$horizon, "\n")
    print(x$mpsi, ...)
  })
  invisible(x)
}

#' @export
#' @method summary kardl_boot
#' @noRd
summary.kardl_boot <- function(object, ...) {
  out <- list(
    horizon = object$horizon,
    summary = summary(object$mpsi, ...)
  )
  class(out) <- "summary.kardl_boot"
  out
}

#' @export
#' @method print summary.kardl_boot
#' @noRd
print.summary.kardl_boot <- function(x, ...) {
  kardl_print_wrapped({
    cat("Summary of Dynamic Multipliers\n")
    cat("Horizon:", x$horizon, "\n\n")
    print(x$summary, ...)
  })
  invisible(x)
}

#' @export
#' @method plot kardl_mplier
#' @srrstats {TS5.0} Implement default plot methods for any implemented class
#'   system.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.
#' @srrstats {TS5.1} Multiplier plots use the horizon index on the horizontal
#'   axis. Calendar/frequency-specific automatic axis units are a separate
#'   unresolved requirement.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.
#' @srrstats {TS5.2} Multiplier plots use the horizon index on the horizontal
#'   axis. Calendar/frequency-specific automatic axis units are a separate
#'   unresolved requirement.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.
#' @srrstats {TS5.3} Ensure that units of the time, frequency, or index variable
#'   are printed by default on the axis.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.
#' @noRd
plot.kardl_mplier <- function(x, variables = "all", title = NULL, ...) {
  mpsi <- x$mpsi
  plots <- list()

  if (all(variables == "all")) {
    for (variable in x$vars$independent_vars) {
      plots[[variable]] <- mplierggplot(mpsi, x$vars, variable, title)
    }
  } else {
    for (variable in variables) {
      if (!variable %in% x$vars$independent_vars) {
        stop(
          variable,
          " is not exits among independent variables!",
          call. = FALSE
        )
      } else {
        plots[[variable]] <- mplierggplot(mpsi, x$vars, variable, title)
      }
    }
  }
  if (length(plots) > 1) {
    warning(
      "Multiple variables selected. Only the first one will be plotted.",
      call. = FALSE, ...
    )
  }
  print(plots[[1]])
  invisible(plots)
}

#' @export
#' @method print kardl_hypotheses
print.kardl_hypotheses <- function(x, ...) {
  display <- kardl_display_hypotheses(x)
  kardl_print_wrapped({
    cat("Hypotheses:\n\n")
    vars <- names(x[[1]])
    if (is.null(vars)) {
      cat(strwrap(display$H0, width = getOption("width")), "\n")
      cat(strwrap(display$H1, width = getOption("width")), "\n")
    } else {
      for (v in vars) {
        cat("\nVariable:", v, "\n")
        if (!is.null(x$H0[[v]])) {
          cat(
            strwrap(
              paste0("  H0: ", display$H0[[v]]),
              width = getOption("width")
            ),
            "\n"
          )
        }
        if (!is.null(x$H1[[v]])) {
          cat(strwrap(
            paste0("  H1: ", enc2utf8(display$H1[[v]])),
            width = getOption("width")
          ), "\n\n")
        }
      }
    }
  })
  invisible(x)
}


#' @export
#' @method print summary_kardl_longrun
#' @noRd
print.summary_kardl_longrun <- function(x, ...) {
  header <- function() {
    kardl_cat("Call:\n", paste(deparse(x$call), collapse = "\n"), "\n",
      sep = ""
    )

    cat("\nEstimation type:\n")
    cat(x$estimation_type, "\n")

    cat("\nCoefficients:\n")
  }
  if (kardl_get("lag_notation") == "kardl") {
    kardl_print_wrapped({
      header()
      printCoefmat(x$coefficients, ...)
    })
  } else {
    kardl_print_wrapped(header())
    coefficients <- x$coefficients
    rownames(coefficients) <- kardl_display_labels(
      rownames(coefficients),
      attr(x, "kardl_lag_terms", exact = TRUE)
    )
    printCoefmat(coefficients, ...)
  }

  invisible(x)
}

#' @export
#' @method print kardl_symmetric
#' @noRd
print.kardl_symmetric <- function(x, ...) {
  kardl_print_wrapped({
    cat("kardl Symmetry Test \n\n")
    if (!is.null(x$long_wald_summary) && nrow(x$long_wald_summary) > 0) {
      print(x$long_wald_summary, ...)
      cat("\n")
    }

    if (!is.null(x$short_wald_summary) && nrow(x$short_wald_summary) > 0) {
      print(x$short_wald_summary, ...)
      cat("\n")
    }
  })
  invisible(x)
}

#' @export
#' @method summary kardl_symmetric
#' @noRd
summary.kardl_symmetric <- function(object, level = 0.05, ...) {
  decision <- list()
  pval_type <- ifelse(object$type == "Chisq", "Pr(>Chisq)", "Pr(>F)")
  if (!is.null(object$long_wald_summary)) {
    decision$long_run <- list()
    for (v in rownames(object$long_wald_summary)) {
      temp_txt <- paste0(
        "Fail to Reject H0 at ",
        level * 100,
        "% level. ",
        "Indicating long-run symmetry for variable ",
        v,
        "."
      )
      if (object$long_wald_summary[v, pval_type] < level) {
        temp_txt <- paste0(
          "Reject H0 at ",
          level * 100,
          "% level. ",
          "Indicating long-run asymmetry for variable ",
          v,
          "."
        )
      }
      decision$long_run[[v]] <- temp_txt
    }
  }

  if (!is.null(object$short_wald_summary)) {
    decision$short_run <- list()
    for (v in rownames(object$short_wald_summary)) {
      temp_txt <- paste0(
        "Fail to Reject H0 at ",
        level * 100,
        "% level. ",
        "Indicating short-run symmetry for variable ",
        v,
        "."
      )
      if (object$short_wald_summary[v, pval_type] < level) {
        temp_txt <- paste0(
          "Reject H0 at ",
          level * 100,
          "% level. ",
          "Indicating short-run asymmetry for variable ",
          v,
          "."
        )
      }
      decision$short_run[[v]] <- temp_txt
    }
  }
  out <- list(
    long_wald_summary = object$long_wald_summary,
    short_wald_summary = object$short_wald_summary,
    long_hypotheses = object$long_hypotheses,
    short_hypotheses = object$short_hypotheses,
    type = object$type,
    decision = decision
  )
  class(out) <- "summary.kardl_symmetric"
  out
}

#' @export
#' @method print summary.kardl_symmetric
#' @noRd
print.summary.kardl_symmetric <- function(x,
                                          digits = getOption("digits"), ...) {
  long <- kardl_display_hypotheses(x$long_hypotheses)
  short <- kardl_display_hypotheses(x$short_hypotheses)
  cat("Symmetry Test Summary\n\n")
  if (!is.null(x$long_wald_summary) && nrow(x$long_wald_summary) > 0) {
    kardl_print_wrapped({
      print(x$long_wald_summary, ...)
    })

    cat("\nHypotheses:\n\n")

    for (v in rownames(x$long_wald_summary)) {
      kardl_cat(v, indent = 2)
      kardl_cat(paste0("H0: ", long$H0[[v]]), indent = 3)
      kardl_cat(paste0("H1: ", enc2utf8(long$H1[[v]])), indent = 3)
      kardl_cat(paste0("Decision: ", x$decision$long_run[[v]]), indent = 3)
      cat("\n")
    }
  }

  if (!is.null(x$short_wald_summary) && nrow(x$short_wald_summary) > 0) {
    cat("\n")
    kardl_print_wrapped({
      print(x$short_wald_summary, ...)
    })

    cat("\nHypotheses:\n\n")
    for (v in rownames(x$short_wald_summary)) {
      kardl_cat(v, indent = 2)
      kardl_cat(paste0("H0: ", short$H0[[v]]), indent = 3)
      kardl_cat(paste0("H1: ", enc2utf8(short$H1[[v]])),
        indent = 3
      )
      kardl_cat(paste0("Decision: ", x$decision$short_run[[v]]), indent = 3)

      cat("\n")
    }
  }

  invisible(x)
}

#' @export
#' @noRd
print.kardl_test_summary <- function(x, digits = getOption("digits"), ...) {
  hypotheses <- kardl_display_hypotheses(x$hypotheses)
  kardl_print_wrapped({
    cat("KARDL Bounds Test Summary\n\n")
    kardl_cat(x$method)
    cat("\n")
    stat_name <- names(x$statistic)
    kardl_cat(
      sprintf("%s statistic = %.*g", stat_name, digits, unname(x$statistic))
    )
    cat("\nCritical Values (I(0) & I(1) Bounds):\n")
    cv <- x$cr_vals
    rownames(cv) <- paste0(100 * as.numeric(rownames(cv)), "%")
    print(cv, digits = digits, ...)
    cat("\nDecision:\n")
    kardl_cat(x$decision, indent = 2)
    cat("\nComparison:\n")
    if (identical(stat_name, "t")) {
      kardl_cat(
        paste0(
          "Compare the signed t statistic in the negative rejection tail; ",
          "do not use its absolute value."
        ),
        indent = 2
      )
    } else {
      kardl_cat(
        paste0(
          "Above the I(1) bound rejects the joint level restriction; ",
          "below I(0) does not reject it. ",
          "Bounds and boundary equality are inconclusive."
        ),
        indent = 2
      )
    }
    cat("\nHypotheses:\n")
    kardl_cat(hypotheses$H0, indent = 2)
    kardl_cat(hypotheses$H1, indent = 2)
    cat("\nModel Details:\n")
    kardl_cat(sprintf("Number of regressors (k): %d", x$k), indent = 2)
    kardl_cat(paste("Case:", x$case_txt), indent = 2)
    if (!is.null(x$sample.size)) {
      kardl_cat(paste("Effective observations:", x$sample.size), indent = 2)
    }
    if (!is.null(x$critical_values)) {
      kardl_cat(paste("Critical-value source:", x$critical_values), indent = 2)
    }
    if (!is.null(x$critical_sample_size) && !is.na(x$critical_sample_size)) {
      kardl_cat(
        paste("Tabulated sample size:", x$critical_sample_size),
        indent = 2
      )
    }
    if (length(x$notes)) {
      cat("\nNotes:\n")
      for (note in x$notes) if (nzchar(note)) kardl_cat(note, indent = 2)
    }
  })
  invisible(x)
}


#' @export
#' @method print kardl_long_run
#' @noRd
print.kardl_long_run <- function(x, ...) {
  kardl_print_wrapped({
    cat("Long-run multiplier estimate\n")

    NextMethod() # continues with normal coefficient printing
    kardl_cat("Note:", attr(x, "note"), "\n")
  })
  invisible(x)
}

#' @export
#' @method plot kardl_long_run
#' @noRd
plot.kardl_long_run <- function(x, ...) {
  warning(
    "Residual diagnostic plots are meaningless for long-run estimators",
    call. = FALSE, ...
  )
  if (interactive()) {
    ans <- readline("Show plots anyway? (y/n): ")
    if (tolower(ans) != "y") {
      return(invisible(NULL))
    }
  }
  NextMethod("plot")
}


#' @export
#' @method print kardl_lm
#' @noRd
print.kardl_lm <- function(x, ...) {
  if (!is.null(x$est_info$original_call)) {
    display_model <- x
    display_model$call <- x$est_info$original_call
  } else {
    display_model <- x
  }
  class(display_model) <- setdiff(class(display_model), "kardl_lm")
  show_model <- function() {
    kardl_cat("Optimal lags for each variable (", x$args_info$criterion, "):\n")
    kardl_cat(
      toString(sprintf(
        "%s: %d",
        names(x$lag_info$opt_lag),
        x$lag_info$opt_lag
      )),
      "\n"
    )
    print(display_model, ...)
    if (!is.null(x$notes)) {
      cat("\nNotes:\n")
      for (note in x$notes) {
        kardl_cat(paste0("   \u2022 ", note), "\n", sep = "")
      }
      cat("\n")
    }
  }
  if (kardl_get("lag_notation") == "kardl") {
    kardl_print_wrapped(show_model())
  } else {
    names(display_model$coefficients) <- kardl_display_labels(
      names(display_model$coefficients), kardl_model_lag_terms(x)
    )
    kardl_print_at_width(show_model())
  }
  invisible(x)
}

#' @export
#' @method summary kardl_lm
#' @noRd
summary.kardl_lm <- function(object, ...) {
  result <- stats::summary.lm(object, ...)
  if (!is.null(object$est_info$original_call)) {
    result$call <- object$est_info$original_call
  }
  attr(result, "kardl_lag_terms") <- kardl_model_lag_terms(object)
  class(result) <- c("summary.kardl_lm", class(result))
  result
}

# Let base R lay out coefficient tables. Wrapping the resulting lines as
# prose can split a label or remove the spaces aligning numeric columns.
kardl_print_at_width <- function(expr) {
  width <- kardl_get("print_wrap")
  if (!is.null(width)) {
    old <- options(width = max(10L, min(width, 10000L)))
    on.exit(options(old))
  }
  force(expr)
}

#' @export
#' @method print summary.kardl_lm
#' @noRd
print.summary.kardl_lm <- function(x, ...) {
  display <- x
  class(display) <- setdiff(class(display), "summary.kardl_lm")
  if (kardl_get("lag_notation") == "kardl") {
    print(display, ...)
  } else {
    terms <- attr(x, "kardl_lag_terms", exact = TRUE)
    labels <- kardl_display_labels(names(x$aliased), terms)
    names(display$aliased) <- labels
    rownames(display$coefficients) <- labels[match(
      rownames(x$coefficients),
      names(x$aliased)
    )]
    if (!is.null(x$correlation)) {
      dimnames(display$correlation) <- rep(
        list(rownames(display$coefficients)), 2L
      )
    }
    kardl_print_at_width(print(display, ...))
  }
  invisible(x)
}

#' @export
#' @method print kardl_longrun
#' @noRd
print.kardl_longrun <- function(x, ...) {
  display <- x
  class(display) <- setdiff(
    class(display), c("kardl_longrun", "kardl_ecm_stage")
  )
  if (kardl_get("lag_notation") == "kardl") {
    print(display, ...)
  } else {
    source <- if (inherits(x, "kardl_ecm_stage")) x else x$original_model
    names(display$coefficients) <- kardl_display_labels(
      names(x$coefficients), kardl_model_lag_terms(source)
    )
    kardl_print_at_width(print(display, ...))
  }
  invisible(x)
}

#' @export
#' @method print kardl_ecm_stage
#' @noRd
print.kardl_ecm_stage <- print.kardl_longrun

#' @export
#' @method summary kardl_ecm_stage
#' @noRd
summary.kardl_ecm_stage <- summary.kardl_lm
