# Construct one response-row set after all histories have been generated.
.kardl_common_selection <- function(spec) {
  mode <- spec$args_info$mode
  if (!is.character(mode) || !mode %in% c("quick", "grid", "grid_custom")) {
    stop(
      "selection_sample = 'common' requires an automatic search mode.",
      call. = FALSE
    )
  }
  ceiling <- as.integer(spec$args_info$maxlag) - as.integer(mode != "quick")
  pre <- make_longrun_model(spec)
  info <- spec$extracted_info
  full_formula <- stats::as.formula(paste0(
    pre$ls_dependent, "~",
    paste(pre$ls_longrun, make_shortrun_model(
      info$short_run_vars,
      rep(ceiling, length(info$short_run_vars)), info$deterministic
    ), sep = "+")
  ))
  frame <- stats::model.frame(full_formula,
    data = info$data,
    na.action = stats::na.pass
  )
  rows <- which(stats::complete.cases(frame))
  if (!length(rows)) {
    stop(
      "No common complete response rows remain for this search.",
      call. = FALSE
    )
  }
  times <- spec$args_info$data_ts_info$data_time
  if (is.null(times)) times <- seq_len(NROW(info$data))
  list(
    policy = "common", mode = as.character(mode), lag_ceiling = ceiling,
    rows = as.integer(rows), n = length(rows), original_n = NROW(info$data),
    response_time = as.numeric(times[rows])
  )
}

# Return only response rows; retain full original histories in the model spec.
.kardl_common_selection_data <- function(spec) {
  data <- as.data.frame(spec$extracted_info$data)
  rownames(data) <- as.character(seq_len(nrow(data)))
  data[spec$selection_info$rows, , drop = FALSE]
}
