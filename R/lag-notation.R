# Reconstruct the transformations from the fit-time templates and variable
# roles. A supplied column or an asymmetric component can occupy a generated
# name, and custom templates can map distinct transformations to one column.
kardl_lag_terms <- function(info, settings, maxlag, source_names) {
  if (is.null(info$data) ||
      is.null(settings$long_coef) ||
      is.null(settings$short_coef) ||
      is.null(maxlag) ||
      !length(info$long_run_vars) ||
      !length(info$short_run_vars) ||
      !length(source_names)
  ) {
    return(NULL)
  }

  terms_at <- function(template, variables, lag, difference) {
    data.frame(
      name = unname(replace_lag_var(template, variables, lag)),
      variable = variables, lag = lag, difference = difference,
      stringsAsFactors = FALSE
    )
  }
  short <- lapply(seq.int(0L, maxlag), function(lag) {
    terms_at(settings$short_coef, info$short_run_vars, lag, TRUE)
  })
  terms <- unique(rbind(
    terms_at(settings$long_coef, info$long_run_vars, 1L, FALSE),
    do.call(rbind, short)
  ))
  components <- unlist(lapply(1:2, function(i) {
    if (length(info$all_asym_vars)) {
      paste0(
        settings$asym_prefix[i], info$all_asym_vars, settings$asym_suffix[i]
      )
    }
  }), use.names = FALSE)
  ambiguous <- duplicated(terms$name) | duplicated(terms$name, fromLast = TRUE)
  terms[
    !ambiguous & terms$name %in% colnames(info$data) &
      !terms$name %in% c(source_names, components, info$deterministic), ,
    drop = FALSE
  ]
}

kardl_model_lag_terms <- function(model) {
  recorded <- attr(model, "kardl_lag_terms", exact = TRUE)
  if (!is.null(recorded)) {
    return(recorded)
  }
  info <- model$extracted_info
  if (!is.null(info$lag_terms)) {
    return(info$lag_terms)
  }

  # Earlier fits retained the prepared data and its source variables.
  kardl_lag_terms(
    info, model$settings, model$args_info$maxlag,
    c(info$all_vars, info$deterministic)
  )
}

kardl_display_labels <- function(labels, terms) {
  style <- kardl_get("lag_notation")
  if (style == "kardl" || !length(labels) || !NROW(terms)) {
    return(labels)
  }

  quote_symbol <- function(x) {
    deparse(as.name(x), backtick = TRUE)
  }
  index <- match(labels, terms$name)
  quoted <- terms$name != make.names(terms$name)
  if (any(quoted)) {
    missing <- is.na(index)
    index[missing] <- which(quoted)[match(
      labels[missing],
      vapply(terms$name[quoted], quote_symbol, character(1))
    )]
  }
  display <- labels
  delta <- if (l10n_info()[["UTF-8"]]) "\u0394" else "D "
  for (i in which(!is.na(index))) {
    term <- terms[index[i], ]
    variable <- term$variable
    if (variable != make.names(variable)) {
      variable <- quote_symbol(variable)
    }
    lag <- term$lag
    difference <- term$difference
    display[i] <- switch(style,
      dynlm = {
        inner <- if (difference) paste0("d(", variable, ")") else variable
        if (lag > 0L) paste0("L(", inner, ", ", lag, ")") else inner
      },
      eviews = {
        inner <- if (lag > 0L) paste0(variable, "(-", lag, ")") else variable
        if (difference) paste0("D(", inner, ")") else inner
      },
      stata = {
        prefix <- if (lag == 0L) {
          ""
        } else if (lag == 1L) {
          "L"
        } else {
          paste0("L", lag)
        }
        paste0(prefix, if (difference) "D", ".", variable)
      },
      math = paste0(
        if (difference) delta, variable, "[t",
        if (lag > 0L) paste0("-", lag), "]"
      )
    )
  }

  # Keep distinct coefficients distinguishable even in the display notation.
  conflict <- duplicated(display) | duplicated(display, fromLast = TRUE) |
    (display != labels & display %in% labels)
  display[conflict] <- labels[conflict]
  display
}

kardl_display_hypotheses <- function(x) {
  terms <- attr(x, "kardl_lag_terms", exact = TRUE)
  if (kardl_get("lag_notation") == "kardl" || !NROW(terms)) {
    return(x)
  }

  # Hypotheses enclose each canonical coefficient name in Coef(...).
  # Replace whole tokens in a single pass, including names shared by prefixes.
  # Format each distinct coefficient once even when a restriction repeats it.
  format_text <- function(text) {
    tokens <- gregexpr("Coef\\([^()]*\\)", text)
    regmatches(text, tokens) <- lapply(
      regmatches(text, tokens),
      function(token) {
        if (!length(token)) {
          return(token)
        }
        labels <- substring(token, 6L, nchar(token) - 1L)
        keys <- unique(labels)
        mapped <- kardl_display_labels(keys, terms)[match(labels, keys)]
        paste0("Coef(", mapped, ")")
      }
    )
    text
  }
  for (part in names(x)) {
    x[[part]] <- if (is.list(x[[part]])) {
      lapply(x[[part]], format_text)
    } else {
      format_text(x[[part]])
    }
  }
  x
}
