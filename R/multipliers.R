#' Compute Dynamic Multipliers for KARDL Models
#' @description
#' `r lifecycle::badge('superseded')`
#'
#' Computes cumulative dynamic multipliers from fitted KARDL models.
#' The method supports linear, asymmetric, and mixed asymmetric
#' specifications estimated using the `kardl()` framework. Dynamic
#' multipliers can be computed from objects of class `kardl_lm`
#' as well as from long-run representations obtained via
#' `kardl_longrun()`, using the corresponding S3 methods.
#'
#' @param kardl_model An object of class \code{kardl_lm} or
#'   \code{kardl_longrun}, representing a fitted KARDL model or its
#'   long-run representation.
#' @param horizon Non-negative integer. Last response period to compute;
#'        output includes periods \code{0:horizon} (\code{horizon + 1} rows).
#'        The default is \code{80} observation periods, retained for
#'        compatibility.
#'        It is a fixed computational window, not a convergence criterion.
#'        Choose an explicit horizon for the data frequency and question, and
#'        extend it to assess convergence for persistent fitted dynamics.
#' @param min_prob Numeric. Minimum p-value threshold for including coefficients
#'        in the calculation. Coefficients with p-values above this threshold
#'        will be set to zero. Default is \code{0} (no threshold). This
#'        parameter allows users to control the inclusion of coefficients in
#'        the calculation based on their statistical significance. Setting a
#'        threshold can help focus the analysis on more relevant variables,
#'        but it may also exclude potentially important effects if set too
#'        stringently.
#' @param ... Additional arguments (currently not used).
#'
#' @return A list of class \code{kardl_mplier} containing:
#' \itemize{
#'   \item \strong{mpsi}: Matrix of cumulative dynamic multipliers.
#'   \item \strong{omega}: Vector of omega coefficients (persistence structure).
#'   \item \strong{lambda}: Matrix of short-run dynamic coefficients.
#'   \item \strong{horizon}: Last response period computed.
#'   \item \strong{vars}: Extracted model variable structure.
#' }
#'
#' @details
#' For a two-stage \code{ecm()} fit, the error-correction residual is expanded
#' using the stored first-stage regression and the fitted adjustment
#' coefficient. The resulting paths describe that fitted two-stage ECM;
#' \code{min_prob} must be zero for these objects. The negative-component
#' path reports the response to a unit decrease; \code{_dif} is the positive
#' path plus this signed negative path. No interval inference is performed
#' by \code{mplier()}.
#'
#' Horizon length depends on persistence as well as lag order. For the stable
#' model \eqn{y_t = \phi y_{t-1} + (1-\phi)x_t + u_t}, a permanent unit
#' increase in \eqn{x} from period zero has response
#' \eqn{m_h = 1-\phi^{h+1}} and long-run limit one. At \eqn{\phi=0.99},
#' about 44.3 percent of the adjustment remains at period 80; at
#' \eqn{\phi=0.5} the remaining gap is negligible. Thus even a first-order
#' model can require a long horizon. A longer horizon cannot make unstable
#' dynamics converge. Periods follow the observation frequency: 12 periods
#' are one year for monthly observations and three years for quarterly data.
#'
#' The asymmetry structure is determined internally:
#' \itemize{
#'   \item Variables in \code{extracted_info$asym_short_vars} are treated as
#'   asymmetric in the short run.
#'   \item Variables in \code{extracted_info$asym_long_vars} are treated as
#'   asymmetric in the long run.
#' }
#'
#' This allows four possible configurations:
#' \itemize{
#'   \item \strong{LL}: Linear in both short-run and long-run
#'   \item \strong{NN}: Asymmetric in both short-run and long-run
#'   \item \strong{SA}: Short-run linear, long-run asymmetric
#'   \item \strong{AS}: Short-run asymmetric, long-run linear
#' }
#'
#' When a component is linear, the same coefficient path is used for both
#' positive and negative changes. When asymmetric, separate positive and
#' negative effects are computed.
#'
#' The \code{mplier} function computes dynamic multipliers based on the
#' coefficients and lag structure of a model estimated using the \code{kardl}
#' package. The function extracts necessary information from the model, such
#' as coefficients, lag structure, and variable names, to compute the dynamic
#' multipliers. It calculates the short-run coefficients, Lambda values, and
#' omega values based on the model's parameters and lag structure. The output
#' includes a matrix of dynamic multipliers (mpsi), which can be used for
#' further analysis or visualization. The dynamic multipliers provide insight
#' into how changes in the independent variables affect the dependent variable
#' over time, allowing for a deeper understanding of the relationships captured
#' by the model. The function also allows users to set a minimum p-value
#' threshold for including coefficients in the calculation, providing
#' flexibility in focusing on statistically significant effects.
#'
#' For each component, let \eqn{g_h} be the level response to a one-period
#' unit change in that component, holding the conditioning paths fixed.
#' The level-form distributed-lag coefficients \eqn{\lambda_h} and
#'  autoregressive coefficients \eqn{\omega_j} give
#' \deqn{g_h = \lambda_h + \sum_{j=1}^{\min(h,p_y)} \omega_j g_{h-j},
#' \qquad M_h = \sum_{s=0}^{h} g_s.}
#' Here \eqn{p_y} is the number of level-form dependent lags,
#' \eqn{\lambda_h=0} beyond the distributed-lag order, and the autoregressive
#' sum is empty at \eqn{h=0}. The implementation first computes \eqn{g_h},
#' then cumulatively sums it to obtain the permanent-unit-change response
#' \eqn{M_h}. This distinguishes the impulse recursion from the cumulative
#' path returned to users.
#'
#' For asymmetric regressors, the positive path is \eqn{M_h^+}; the displayed
#' negative path is \eqn{-M_h^-}, the response to a unit decrease. The
#' \code{_dif} path equals \eqn{M_h^+-M_h^-}. Stable unfiltered dynamics and
#' a well-defined normalization are needed for the derivative paths to
#' converge to their corresponding long-run slopes. Coefficient filtering
#' through \code{min_prob} changes the fitted polynomial and is not justified
#' by the cited theory as a general inference procedure.
#'
#' @section Conditional paths and identification:
#' These paths propagate a specified regressor change through the fitted
#' equation, holding the other conditioning paths fixed. They are not identified
#' structural shock responses by default. A policy-rate regressor or its signed
#' partial sums do not supply an exogenous monetary-policy shock. A causal
#' interpretation requires a separate defended identification design; the
#' package does not provide an instrumental-variable or jointly identified
#' structural system. See the scope section of \code{\link{kardl}}.
#'
#' @section Methodological basis:
#' Shin, Yu, and Greenwood-Nimmo (2014) develop asymmetric dynamic multipliers
#' and their long-run limits in the NARDL framework. The recursion and sign
#' convention above explain how this function represents those quantities.
#' The two-stage \code{ecm()} extension expands its stored generated residual;
#' it returns paths for that fitted equation and does not transfer unrestricted
#' bounds distributions or bootstrap coverage to it.
#' @references
#' Shin, Y., Yu, B., and Greenwood-Nimmo, M. (2014). Modelling asymmetric
#' cointegration and dynamic multipliers in a nonlinear ARDL framework.
#' In R. C. Sickles and W. C. Horrace (eds.), \emph{Festschrift in Honor of
#' Peter Schmidt: Econometric Methods and Applications}, pp. 281--314.
#' Springer. \doi{10.1007/978-1-4899-8008-3_9}.
#' @seealso \code{\link{bootstrap}}
#'
#' @import stats msm
#'
#' @srrstats {G1.3} All statistical terminology should be clarified and
#'   unambiguously defined.
#' Evidence: R/; man/; vignettes/intro.Rmd.
#' @srrstats {G2.0} Implement assertions on lengths of inputs, particularly
#'   through asserting that inputs expected to be single- or multi-valued are
#'   indeed so.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G3.1a} The ability to use arbitrarily specified covariance methods
#'   should be documented (typically in examples or vignettes).
#' Evidence: R/longrun.R; R/tests.R; R/multipliers.R.
#' @srrstats {TS4.2} Results use documented kardl_lm, kardl_longrun,
#'   kardl_mplier, kardl_boot and test classes with extraction methods.
#'   Returning the input data class is not required for the chosen alternative.
#' Evidence: R/extract.R; R/kardl.R; R/longrun.R; R/multipliers.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {TS4.3} Return values should explicitly include all appropriate
#'   units and/or time scales.
#' Evidence: R/extract.R; R/multipliers.R; R/prepare.R.
#' @srrstats {TS5.0} Implement default plot methods for any implemented class
#'   system.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.

#' @export
#'
#' @examples
#'
#' # This example demonstrates how to use the mplier function to calculate
#' # dynamic multipliers from a model estimated using the kardl package.
#' # The example includes fitting a model with the kardl function,
#' # calculating the multipliers, and visualizing the results using both
#' # base R plotting and ggplot2.
#'
#' # Calculating dynamic multipliers for a linear model in short and long run
#' # (NN)
#'
#' kardl_model <- kardl(DriversKilled ~ PetrolPrice, Seatbelts)
#' m <- mplier(kardl_model, 40)
#' head(m$mpsi)
#' plot(m)
#'
#' # Calculating dynamic multipliers for a model with
#' # Short-run linear, long-run asymmetric (SA)
#' kardl_model <- kardl(DriversKilled ~ lasym(PetrolPrice), Seatbelts)
#' m <- mplier(kardl_model, horizon = 40, min_prob = 0)
#' head(kardl_extract(m, "multipliers"))
#' plot(m)
#'
#' # Calculating dynamic multipliers for a model with
#' # Short-run asymmetric, long-run linear (AS)
#' kardl_model <- kardl(DriversKilled ~ sasym(PetrolPrice), Seatbelts)
#' m <- mplier(kardl_model, 40)
#' plot(m)
#'
#' # Calculating dynamic multipliers for a model with
#' # asymmetric effects in both short and long run (NN)
#' kardl_model <- kardl(DriversKilled ~ asym(PetrolPrice) + drivers, Seatbelts)
#' m <- mplier(kardl_model, 40)
#' plot(m)
#'
#' # The multipliers matrix contains the cumulative dynamic multipliers for each
#' # variable and time horizon. The omega vector contains the persistence
#' # structure of the model, while the lambda matrix contains the short-run
#' # dynamic coefficients. You can inspect these components to understand the
#' # dynamics captured by the model.
#'
#' head(kardl_extract(m, "multipliers"))
#' head(kardl_extract(m, "omega"))
#' head(kardl_extract(m, "lambda"))
#'
#' # For plotting specific variables, you can specify them in the plot
#' # function. For example, to plot the multipliers for the variable "drivers":
#'
#' plot(m, variable = "drivers", title = "Dynamic Multipliers for drivers")
#'
#' # To plot the multipliers for the variable "PetrolPrice" without a title,
#' # you can use:
#' plot(m, variable = "PetrolPrice", title = "")
#'
mplier <- function(kardl_model, horizon = 80, min_prob = 0, ...) {
  UseMethod("mplier")
}

#' Method for mplier when the input is not a kardl_lm object
#'
#' This method is called when the `mplier` function is invoked with an object
#' that is not of class `kardl_lm`. It stops execution and provides an
#' informative error message, guiding the user to first estimate a model
#' using the `kardl()` function before attempting to compute dynamic
#' multipliers.
#' @noRd
#' @exportS3Method
mplier.default <- function(kardl_model, horizon = 80, min_prob = 0, ...) {
  stop(
    "mplier() requires a kardl_lm object. ",
    "Please estimate a model using kardl() first.",
    call. = FALSE
  )
}

#' Long-Run Dynamic Multipliers for kardl_longrun Objects
#'
#' This method computes cumulative dynamic multipliers for a model estimated
#' using the `kardl` package, specifically for objects of class `kardl_longrun`.
#' It extracts the original model from the `kardl_longrun` object and calls the
#' `mplier.kardl_lm` method to compute the dynamic multipliers based on the
#' original model's coefficients and lag structure.
#'
#'
#'
#' @export
#' @method  mplier kardl_longrun
#' @noRd
mplier.kardl_longrun <- function(kardl_model, horizon = 80, min_prob = 0, ...) {
  mplier.kardl_lm(kardl_model$original_model,
    horizon = horizon,
    min_prob = min_prob, ...
  )
}

#' Compute Dynamic Multipliers for kardl Models
#'
#' This method computes cumulative dynamic multipliers for a model estimated
#' using the `kardl` package. It extracts necessary information from the model,
#' such as coefficients, lag structure, and variable names, to compute the
#' dynamic multipliers. The function calculates the short-run coefficients,
#' Lambda values, and omega values based on the model's parameters and lag
#' structure. The output includes a matrix of dynamic multipliers (mpsi),
#' which can be used for further analysis or visualization.
#'
#' @export
#' @noRd
#' @method mplier kardl_lm

mplier.kardl_lm <- function(kardl_model, horizon = 80, min_prob = 0, ...) {
  if (length(horizon) != 1L || !is.numeric(horizon) ||
        !is.finite(horizon) || horizon < 0 || horizon != floor(horizon)) {
    stop("'horizon' must be a single non-negative integer.", call. = FALSE)
  }
  if (length(min_prob) != 1L || !is.numeric(min_prob) ||
        !is.finite(min_prob) || min_prob < 0 || min_prob > 1) {
    stop("'min_prob' must be a single number between 0 and 1.", call. = FALSE)
  }
  vars <- kardl_model$extracted_info
  lags <- kardl_model$lag_info$opt_lag
  params <- stats::coef(kardl_model)
  depvar <- replace_lag_var(
    .kardl_settings_env$long_coef,
    vars$dependent_var, 1
  )

  if (identical(kardl_model$est_info$type, "ecm")) {
    if (min_prob != 0) {
      stop(
        "For ecm() models, use min_prob = 0; coefficient filtering is not ",
        "supported.",
        call. = FALSE
      )
    }
    stage <- kardl_model$ecm$ecm_l
    if (is.null(stage) || !"EcmRes" %in% names(params)) {
      stop(
        "The ECM object lacks its first-stage fit or adjustment coefficient.",
        call. = FALSE
      )
    }
    level_names <- replace_lag_var(
      .kardl_settings_env$long_coef,
      vars$long_run_vars[-1], 1
    )
    # EcmRes = y[t-1] - intercept - sum(b[i] * x[i,t-1]).
    adjustment <- params[["EcmRes"]]
    params <- params[names(params) != "EcmRes"]
    params[depvar] <- adjustment
    params[level_names] <- -adjustment * stats::coef(stage)[level_names]
  } else if (min_prob > 0) {
    tab <- summary(kardl_model)$coefficients
    excluded <- rownames(tab)[!is.na(tab[, 4]) & tab[, 4] > min_prob]
    params[excluded] <- 0
  }
  if (!depvar %in% names(params) || any(!is.finite(params))) {
    stop(
      "Multipliers require finite, identifiable coefficients and a ",
      "lagged-level adjustment term.",
      call. = FALSE
    )
  }
  # Match each lag by name, preserving zero gaps and the zero-lag case.
  p <- as.integer(lags[[vars$dependent_var]])
  lag_names <- function(x, indices) {
    vapply(indices, function(j) {
      replace_lag_var(.kardl_settings_env$short_coef, x, j)
    }, character(1), USE.NAMES = FALSE)
  }
  gamma_names <- lag_names(vars$dependent_var, seq_len(p))
  gamma <- numeric(length(gamma_names))
  present <- gamma_names %in% names(params)
  gamma[present] <- unname(params[gamma_names[present]])
  omega <- c(1 + unname(params[depvar]), rep(0, p))
  if (p > 0L) {
    omega[seq_len(p)] <- omega[seq_len(p)] + gamma
    omega[seq_len(p) + 1L] <- omega[seq_len(p) + 1L] - gamma
  }

  # Keep the entire distributed-lag polynomial even for a short requested
  # horizon.
  n_poly <- max(2L, horizon + 1L, max(lags) + 2L)
  n_vars <- length(vars$independent_vars)
  path_names <- unlist(lapply(vars$independent_vars, function(x) {
    paste0(
      .kardl_settings_env$asym_prefix, x,
      .kardl_settings_env$asym_suffix
    )
  }), use.names = FALSE)
  lambda <- matrix(0,
    nrow = n_poly, ncol = 2L * n_vars,
    dimnames = list(NULL, path_names)
  )
  for (v in seq_len(n_vars)) {
    x <- vars$independent_vars[v]
    components <- path_names[(2L * v - 1L):(2L * v)]
    for (side in 1:2) {
      sr <- if (x %in% vars$asym_short_vars) components[side] else x
      lr <- if (x %in% vars$asym_long_vars) components[side] else x
      q <- as.integer(lags[[sr]])
      beta_names <- lag_names(sr, 0:q)
      level_name <- replace_lag_var(.kardl_settings_env$long_coef, lr, 1)
      if (!level_name %in% names(params)) {
        stop(
          "The fitted model is missing a required level coefficient.",
          call. = FALSE
        )
      }
      beta <- numeric(length(beta_names))
      present <- beta_names %in% names(params)
      beta[present] <- unname(params[beta_names[present]])
      col <- 2L * v - 2L + side
      lambda[seq_along(beta), col] <- beta
      lambda[seq_along(beta) + 1L, col] <-
        lambda[seq_along(beta) + 1L, col] - beta
      lambda[2L, col] <- lambda[2L, col] + params[[level_name]]
    }
  }

  impulse <- matrix(0, nrow = horizon + 1L, ncol = ncol(lambda))
  for (h in 0:horizon) {
    impulse[h + 1L, ] <- lambda[h + 1L, ]
    if (h > 0L) {
      j <- seq_len(min(h, length(omega)))
      impulse[h + 1L, ] <- impulse[h + 1L, ] +
        as.vector(omega[j] %*% impulse[h + 1L - j, , drop = FALSE])
    }
  }
  cumulative <- apply(impulse, 2, cumsum)
  dim(cumulative) <- dim(impulse)
  mpsi <- matrix(0, nrow = horizon + 1L, ncol = 1L + 3L * n_vars)
  mpsi[, 1L] <- 0:horizon
  output_names <- "h"
  for (v in seq_len(n_vars)) {
    pos <- cumulative[, 2L * v - 1L]
    neg <- cumulative[, 2L * v]
    mpsi[, (3L * v - 1L):(3L * v + 1L)] <- cbind(pos, -neg, pos - neg)
    output_names <- c(
      output_names, path_names[(2L * v - 1L):(2L * v)],
      paste0(vars$independent_vars[v], "_dif")
    )
  }

  colnames(mpsi) <- output_names
  structure(list(
    call = match.call(), mpsi = mpsi, omega = omega,
    lambda = lambda, horizon = horizon, vars = vars
  ), class = "kardl_mplier")
}


#' Bootstrap Confidence Intervals for Dynamic Multipliers
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' This function computes bootstrap confidence intervals (CI) for dynamic
#' multipliers of a specified variable in a model estimated using the
#' \code{kardl} package. The bootstrap method generates resampled datasets to
#' estimate the variability of the dynamic multipliers, providing upper and
#' lower bounds for the confidence interval.
#'
#' @param kardl_model An object of class `kardl_lm` or `kardl_longrun`
#'   produced by the \code{\link{kardl}} or \code{\link{kardl_longrun}}
#'   functions. This object provides the model information used to
#'   compute the dynamic multipliers.
#' @param horizon Non-negative integer. Last response period to compute;
#'        includes periods \code{0:horizon}. Default is \code{80} observation
#'        periods, matching \code{\link{mplier}}. This fixed window does not
#'        guarantee convergence; choose it for the data frequency and question,
#'        and extend it when assessing persistent dynamics.
#' @param replications An integer indicating the number of bootstrap
#'        replications to perform. Higher values reduce resampling Monte Carlo
#'        error and increase computational time; nominal coverage is not
#'        guaranteed. Must be at least 2. Default is \code{100}, retained
#'        for compatibility; use at least 1,000 for reported interval inference.
#' @param level A numeric value specifying the nominal confidence level for the
#'        intervals, in percent (95 means 95 percent, not 0.95). Must be
#'        strictly between 0 and 100. Default is \code{95}.
#' @param min_prob Must be \code{0}. Coefficient filtering is unsupported for
#'        bootstrap inference; use the unfiltered fitted specification.
#' @param seed An optional integer to set the random seed for reproducibility
#'        of the bootstrap results. If not provided, the bootstrap will use
#'        the current random state.
#' @param ... Additional arguments (currently not used).
#'
#' @seealso \code{\link{mplier}} for calculating dynamic multipliers
#'
#' @return A list containing the following elements:
#' \itemize{
#' \item \strong{mpsi}: A data frame containing the dynamic multiplier
#'       estimates along with their upper and lower confidence intervals for
#'       each variable and time horizon.
#' \item \strong{level}: The confidence level used for the intervals (e.g 95).
#' \item \strong{horizon}: The horizon over which the multipliers were computed
#'       (e.g., 40).
#' \item \strong{vars}: A list of variable information extracted from the
#'       model, including dependent variable, independent variables,
#'       asymmetric variables, and deterministic terms.
#' \item \strong{replications}: Requested replication count; see
#'       \code{bootstrap_info} for the number actually performed.
#' \item \strong{type}: A character string indicating the type of analysis,
#'       in this case "bootstrap".
#' \item \strong{draws}: Array (period, asymmetric variable, replication)
#'       containing the resampled signed multiplier differences.
#' \item \strong{bootstrap_info}: Resampling/interval method, targets, seed,
#'       elapsed seconds, sample rows, and successful/failed replication counts.
#' }
#'
#' @details
#'
#' Bootstrap intervals currently require an unrestricted model fitted with
#' \code{kardl()}; two-stage \code{ecm()} fits are not supported. Point
#' multipliers for two-stage ECMs remain available through \code{mplier()}.
#'
#' The target for each regressor asymmetric in either run is its \code{_dif}
#' path: positive-unit response plus signed negative-unit response.
#' Equivalently,
#' this is the positive multiplier derivative minus the negative-component
#' derivative. Intervals are for this signed difference, not for each path,
#' an absolute difference, a long-run ratio, or a cointegration statistic.
#'
#' The recursive residual bootstrap centers the fitted OLS residuals and samples
#' them independently with replacement. Each simulation starts from the observed
#' pre-sample dependent levels and propagates the fitted difference equation.
#' Regressor/partial-sum paths, intercept (if present), trend, deterministic
#' controls, estimation sample, and selected lag structure are held fixed.
#' Dependent levels and lagged differences are rebuilt recursively; OLS then
#' refits the same design specification, without repeating lag selection.
#' Pointwise percentile limits use \code{stats::quantile(type = 7)} at the
#' two tail probabilities implied by \code{level}.
#'
#' A bounds rejection does not rule out degenerate level relationships; see
#' the corresponding section of \code{\link{pssf}}. These multiplier intervals
#' do not supply the extra regressor-level test or bootstrap critical values
#' for cointegration, and cannot identify a missing long-run relation.
#'
#' This conditional model-based procedure presumes suitable exogenous
#' conditioning regressors and independently distributed, homoskedastic
#' innovations. It does not supply a simultaneous band, account for
#' lag-selection
#' uncertainty, or provide heteroskedasticity-robust bootstrap cointegration
#' testing. General residual/percentile bootstrap principles are described by
#' Davison and Hinkley (1997); that reference is not a proof of coverage for
#' every NARDL or near-unit-root specification.
#'
#' Only finite, full-rank, unweighted OLS fits without offsets and with a
#' contiguous estimation sample and complete initial dependent observations
#' are supported. A failed/non-finite replication aborts with its index;
#' failed draws are not discarded or retried. Purely symmetric models return
#' point paths without resampling/intervals (successful count zero).
#'
#' @section Recorded coverage limitation:
#' A two-seed experiment uses 250 outer samples per seed/sample-size/truth
#' group, effective n = 80/200 and symmetric/asymmetric truths fitted with full
#' asymmetry, an intercept and fixed difference lags (1,0,0). For each fit,
#' 500 draws construct nominal 95 percent pointwise intervals at horizons 0:24.
#' At horizon 24, coverage ranges across seeds and truths from 80.0 to 85.2
#' percent at n = 80 and 86.8 to 88.8 percent at n = 200. For example,
#' 80.0 percent has an unadjusted 95 percent Wilson Monte Carlo interval of
#' 74.6 to 84.5 percent. The all-25 intersection is 58.0 to 80.0 percent,
#' a descriptive frequency rather than a simultaneous confidence level.
#' Paired stresses retain the original shocks, fixed lags and bootstrap
#' settings.
#' A midpoint doubling of response-innovation standard deviation gives
#' horizon-24
#' coverage of 78.4 to 85.2 percent at n = 80 and 86.8 to 88.0 at n = 200.
#' With constant variance and slower adjustment (-0.05 instead of -0.2),
#' coverage is 62.4 to 68.0 percent and 61.2 to 80.8 percent, respectively.
#' Long-run and impact slopes stay fixed; the transient target is recomputed
#' using (1 + adjustment)^h. Every earlier baseline record reproduces exactly.
#' The slower-adjustment comparison retains all 641 unstable bootstrap refits
#' among two million refits; no unstable draw is discarded or retried.
#' Sixteen selected installed full-array comparisons and complete independent
#' summary checks support each paired study, not a second complete refit replay.
#' These are bounded stress results, not a general persistence/variance effect,
#' nominal-coverage guarantee, simultaneous band or robust correction.
#'
#' More replications reduce resampling Monte Carlo error; they do not establish
#' nominal coverage. This records undercoverage in the recorded Gaussian
#' families,
#' not a universal failure rate, calibrated correction or empirical coverage.
#' Worked examples retain 1,000 draws. The installed validation note describes
#' the design and evidence limits; locate it with
#' \code{system.file("VALIDATION.md", package = "kardl")}.
#'
#' @section Methodological basis:
#' Shin, Yu, and Greenwood-Nimmo (2014) define the underlying asymmetric
#' multiplier quantities. Davison and Hinkley (1997) supply general
#' model-based residual resampling and percentile-interval principles. The
#' algorithm and scope above describe this package's specific implementation;
#' neither citation is a claim of validated coverage for every specification.
#'
#' @references
#' Shin, Y., Yu, B., and Greenwood-Nimmo, M. (2014). Modelling asymmetric
#' cointegration and dynamic multipliers in a nonlinear ARDL framework.
#' In R. C. Sickles and W. C. Horrace (eds.), \emph{Festschrift in Honor of
#' Peter Schmidt: Econometric Methods and Applications}, pp. 281--314.
#' Springer. \doi{10.1007/978-1-4899-8008-3_9}.
#'
#' Davison, A. C. and Hinkley, D. V. (1997).
#' \emph{Bootstrap Methods and their Application}. Cambridge University Press.
#' \doi{10.1017/CBO9780511802843}.
#' @srrstats {G5.5} Correctness tests should be run with a fixed random seed.
#' Evidence: tests/testthat/test-multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#' @srrstats {G5.6} Parameter recovery tests should test that the implementation
#'   produces expected results given data with known properties.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
#' @srrstats {G3.1} Statistical software which relies on covariance calculations
#'   should enable users to choose between different algorithms for calculating
#'   covariances, and should not rely solely on covariances from the stats::cov
#'   function.
#' Evidence: R/longrun.R; R/tests.R; R/multipliers.R.
#' @srrstats {TS4.2} Results use documented kardl_lm, kardl_longrun,
#'   kardl_mplier, kardl_boot and test classes with extraction methods.
#'   Returning the input data class is not required for the chosen alternative.
#' Evidence: R/extract.R; R/kardl.R; R/longrun.R; R/multipliers.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {G5.9} A machine-epsilon relative perturbation check compares one
#'   fixed Seatbelts specification and its bootstrap output. No global
#'   robustness guarantee is inferred.
#' Evidence: tests/testthat/test-multipliers.R.
#' @import ggplot2
#' @export
#'
#' @examples
#'
#' # Example usage of the bootstrap function
#'
#' # Fit a model using kardl
#' kardl_model <- kardl(
#'   DriversKilled ~ PetrolPrice + drivers + asy(PetrolPrice) +
#'     det(law) + trend,
#'   Seatbelts,
#'   mode = c(1, 2, 3, 0)
#' )
#'
#' # API smoke example only: five draws are not enough for interval inference.
#' # Use at least 1,000 replications for reported results.
#' boot <- bootstrap(kardl_model,
#'   horizon = 40, level = 95, min_prob = 0,
#'   replications = 5, seed = 123L
#' )
#' # The boot object will include all plots for the specified variables
#' # Displaying the boot object provides an overview of its components.
#' names(boot)
#'
#' # Inspect the first few rows of the dynamic multiplier estimates.
#' head(kardl_extract(boot, "multipliers"))
#'
#' summary(boot)
#'
#' # Retrieve plots generated during the bootstrap process.
#' # Accessing all plots
#' plot(boot)
#'
#' # Accessing the plot for a specific variable by its name.
#' plot(boot, variable = "drivers")
#' plot(boot, variable = "PetrolPrice")
#'
#' # You can also specify a title for the plot.
#' plot(boot,
#'   variable = "PetrolPrice",
#'   title = "Dynamic Multipliers for PetrolPrice"
#' )
#'
#' # To remove the title from the plot, you can set the title argument
#' # to an empty string.
#' plot(boot, variable = "drivers", title = "")
#'
#' @examplesIf requireNamespace("magrittr", quietly = TRUE)
#' library(magrittr)
#'
#' # API smoke example only; increase replications for interval inference.
#' Seatbelts %>%
#'   kardl(DriversKilled ~ drivers + asym(PetrolPrice) + trend,
#'     maxlag = 2,
#'     data = .
#'   ) %>%
#'   bootstrap(replications = 5) %>%
#'   plot(variable = "PetrolPrice")
bootstrap <- function(kardl_model,
                      horizon = 80,
                      replications = 100,
                      level = 95,
                      min_prob = 0,
                      seed = NULL,
                      ...) {
  UseMethod("bootstrap")
}

#' Method for bootstrap when the input is not a kardl_lm object
#'
#' This method is called when the `bootstrap` function is invoked with an object
#' that is not of class `kardl_lm`. It stops execution and provides an
#' informative error message, guiding the user to first estimate a model
#' using the `kardl()` function before attempting to compute bootstrap
#' confidence  intervals for dynamic multipliers.
#'
#' @noRd
#' @exportS3Method
bootstrap.default <- function(kardl_model,
                              horizon = 80,
                              replications = 100,
                              level = 95,
                              min_prob = 0,
                              seed = NULL,
                              ...) {
  stop(
    "bootstrap() requires a kardl_lm object. ",
    "Please estimate a model using kardl() first.",
    call. = FALSE
  )
}

#' Bootstrap Confidence Intervals for Dynamic Multipliers of kardl_longrun
#' Models
#'
#' This method computes bootstrap confidence intervals for dynamic multipliers
#' of a model estimated using the `kardl` package, specifically for objects of
#' class `kardl_longrun`.
#'
#' @export
#' @method  bootstrap kardl_longrun
#' @noRd
bootstrap.kardl_longrun <- function(
  kardl_model,
  horizon = 80,
  replications = 100,
  level = 95,
  min_prob = 0,
  seed = NULL,
  ...
) {
  bootstrap.kardl_lm(kardl_model$original_model,
    horizon = horizon,
    replications = replications, level = level,
    min_prob = min_prob, seed = seed, ...
  )
}


# Freeze the fitted equation, conditioning sample, and exogenous design.
.kardl_bootstrap_plan <- function(fit) {
  if (!is.null(fit$weights) || !is.null(fit$offset)) {
    stop(
      "Residual bootstrap currently requires unweighted OLS without offsets.",
      call. = FALSE
    )
  }
  x <- stats::model.matrix(fit)
  b <- stats::coef(fit)
  rows <- suppressWarnings(as.integer(rownames(fit$model)))
  e <- as.numeric(stats::residuals(fit))
  if (length(rows) != nrow(x) || anyNA(rows) ||
        any(diff(rows) != 1L) || length(e) != nrow(x) ||
        any(!is.finite(x)) || any(!is.finite(e)) ||
        any(!is.finite(b)) || fit$rank != ncol(x) || fit$df.residual <= 0) {
    stop(
      "Residual bootstrap requires a finite, full-rank fit on contiguous ",
      "observations with positive residual degrees of freedom.",
      call. = FALSE
    )
  }
  dep <- fit$extracted_info$dependent_var
  y <- as.numeric(fit$extracted_info$data[, dep])
  p <- as.integer(fit$lag_info$opt_lag[[dep]])
  long_name <- replace_lag_var(fit$settings$long_coef, dep, 1)
  short_names <- vapply(seq_len(p), function(j) {
    replace_lag_var(fit$settings$short_coef, dep, j)
  }, character(1))
  dynamic <- match(c(long_name, short_names), colnames(x))
  if (anyNA(dynamic) || min(rows) < p + 2L || max(rows) > length(y) ||
        any(!is.finite(y[seq_len(max(rows))]))) {
    stop(
      "Residual bootstrap requires identifiable dependent lags and complete ",
      "initial observations.",
      call. = FALSE
    )
  }
  # All non-dependent columns, including intercept, trend, and controls, stay
  # fixed.
  fixed <- if (ncol(x) > length(dynamic)) {
    as.vector(x[, -dynamic, drop = FALSE] %*% b[-dynamic])
  } else {
    rep(0, nrow(x))
  }
  list(
    x = x, b = b, rows = rows, y = y, p = p, dynamic = dynamic,
    fixed = fixed, residuals = e - mean(e), residual_mean = mean(e)
  )
}

# Simulate the difference equation from the same initial levels at every call.
.kardl_bootstrap_refit <- function(plan, innovations) {
  if (length(innovations) != length(plan$rows) ||
        any(!is.finite(innovations))) {
    stop(
      "Bootstrap innovations must be finite and match the estimation sample.",
      call. = FALSE
    )
  }
  y <- plan$y
  x <- plan$x
  dy <- numeric(length(plan$rows))
  for (i in seq_along(plan$rows)) {
    t <- plan$rows[i]
    dynamic <- c(y[t - 1L], if (plan$p > 0L) {
      j <- seq_len(plan$p)
      y[t - j] - y[t - j - 1L]
    })
    x[i, plan$dynamic] <- dynamic
    dy[i] <- plan$fixed[i] +
      sum(dynamic * plan$b[plan$dynamic]) +
      innovations[i]
    y[t] <- y[t - 1L] + dy[i]
    if (!is.finite(y[t])) {
      stop("Non-finite simulated dependent path.", call. = FALSE)
    }
  }
  refit <- stats::lm.fit(x, dy)
  if (refit$rank != ncol(x) || any(!is.finite(refit$coefficients))) {
    stop("Bootstrap refit is not finite and full rank.", call. = FALSE)
  }
  list(coefficients = refit$coefficients, levels = y, design = x, response = dy)
}

#' Bootstrap Confidence Intervals for Dynamic Multipliers of kardl Models
#'
#' This method computes bootstrap confidence intervals for dynamic multipliers
#' of a model estimated using the `kardl` package. It generates resampled
#' datasets to estimate the variability of the dynamic multipliers, providing
#' upper and lower bounds for the confidence interval.
#'
#' @export
#' @noRd
#' @method bootstrap kardl_lm

bootstrap.kardl_lm <- function(
  kardl_model,
  horizon = 80,
  replications = 100,
  level = 95,
  min_prob = 0,
  seed = NULL,
  ...
) {
  if (identical(kardl_model$est_info$type, "ecm")) {
    stop("bootstrap() does not yet support two-stage ecm() fits. ",
      "Fit an unrestricted model with kardl() for bootstrap intervals.",
      call. = FALSE
    )
  }
  if (length(replications) != 1L || !is.numeric(replications) ||
        !is.finite(replications) || replications < 2 ||
        replications != floor(replications) ||
        replications > .Machine$integer.max) {
    stop(
      "'replications' must be a single integer of at least 2.",
      call. = FALSE
    )
  }
  if (length(level) != 1L || !is.numeric(level) || !is.finite(level) ||
        level <= 0 || level >= 100) {
    stop(
      "'level' must be a single percentage strictly between 0 and 100 ",
      "(e.g., 95).",
      call. = FALSE
    )
  }
  if (length(min_prob) != 1L || !is.numeric(min_prob) ||
        !is.finite(min_prob) || min_prob != 0) {
    stop(
      "Bootstrap intervals require min_prob = 0; coefficient filtering is ",
      "not supported.",
      call. = FALSE
    )
  }
  if (!is.null(seed) &&
      (length(seed) != 1L || !is.numeric(seed) || !is.finite(seed) ||
         seed != floor(seed) || abs(seed) > .Machine$integer.max)
  ) {
    stop("'seed' must be NULL or a single finite integer.", call. = FALSE)
  }
  point <- mplier(kardl_model, horizon = horizon, min_prob = 0)
  vars <- kardl_model$extracted_info
  targets <- unique(c(vars$asym_long_vars, vars$asym_short_vars))
  mpsi <- as.data.frame(point$mpsi)
  plan <- .kardl_bootstrap_plan(kardl_model)
  started <- proc.time()[["elapsed"]]
  draws <- array(
    NA_real_,
    c(horizon + 1L, length(targets), replications),
    dimnames = list(
      as.character(0:horizon), targets, as.character(seq_len(replications))
    )
  )
  if (!is.null(seed)) set.seed(seed)
  if (length(targets)) {
    for (r in seq_len(replications)) {
      result <- tryCatch(
        {
          idx_draw <- sample.int(length(plan$residuals), replace = TRUE)
          innovations <- plan$residuals[idx_draw]
          refit <- .kardl_bootstrap_refit(plan, innovations)
          replica <- kardl_model
          replica$coefficients <- refit$coefficients
          paths <- mplier(replica, horizon = horizon, min_prob = 0)$mpsi
          values <- paths[, paste0(targets, "_dif"), drop = FALSE]
          if (any(!is.finite(values))) {
            stop("Non-finite multiplier path.", call. = FALSE)
          }
          values
        },
        error = function(e) {
          stop(
            "Bootstrap replication ", r, " failed: ", conditionMessage(e),
            ". No intervals returned; failed draws are not discarded or ",
            "retried.",
            call. = FALSE
          )
        }
      )
      draws[, , r] <- result
    }
    probs <- c((1 - level / 100) / 2, (1 + level / 100) / 2)
    for (v in seq_along(targets)) {
      sample_paths <- matrix(
        draws[, v, ],
        nrow = horizon + 1L,
        ncol = replications
      )
      limits <- t(apply(sample_paths, 1L, stats::quantile,
        probs = probs, type = 7, names = FALSE
      ))
      mpsi[[paste0(targets[v], "_CI_upper")]] <- limits[, 2L]
      mpsi[[paste0(targets[v], "_CI_lower")]] <- limits[, 1L]
    }
  }
  completed <- if (length(targets)) replications else 0L
  info <- list(
    method = paste0(
      "recursive centered-residual bootstrap; ",
      "fixed regressor paths and selected lags"
    ),
    interval = "pointwise percentile", quantile_type = 7L,
    target = if (length(targets)) paste0(targets, "_dif") else character(0),
    requested = replications,
    successful = completed, failed = 0L, seed = seed,
    elapsed_seconds = unname(proc.time()[["elapsed"]] - started),
    sample_rows = plan$rows,
    residual_mean_before_centering = plan$residual_mean,
    note = if (!length(targets)) {
      "No asymmetric variables: no resampling or intervals computed."
    } else {
      paste0(
        "Conditional on observed regressors, initial observations, and ",
        "selected specification; not a simultaneous band or robust ",
        "cointegration test."
      )
    }
  )
  structure(list(
    mpsi = mpsi, level = level, horizon = horizon, vars = vars,
    replications = replications, type = "bootstrap", draws = draws,
    bootstrap_info = info
  ), class = c("kardl_boot", "kardl_mplier"))
}

#' Plot Dynamic Multipliers with ggplot2
#'
#' This function creates a ggplot visualization of the dynamic multipliers for
#' a specified variable from a model estimated using the \code{kardl} package.
#' The plot includes lines for positive and negative changes, as well as
#' confidence intervals if available. The function allows for customization of
#' colors, line types, and legend formatting to enhance the interpretability
#' of the results.
#'
#' @param mpsi A data frame containing the dynamic multipliers and confidence
#'        intervals for the specified variable. This data frame is typically
#'        generated by the \code{bootstrap} function.
#' @param vars A list of variable information extracted from the model,
#'        including dependent variable, independent variables, asymmetric
#'        variables, and deterministic terms. This information is used to
#'        label the plot appropriately.
#' @param var_name A character string specifying the name of the variable for
#'        which the dynamic multipliers are being plotted. This variable should
#'        be one of the independent variables in the model, and it is used to
#'        construct the plot labels and legend.
#'
#' @return A ggplot object visualizing the dynamic multipliers for the
#'         specified variable, including lines for positive and negative
#'         changes, as well as confidence intervals if available. The plot is
#'         formatted with appropriate labels, colors, and legend to enhance
#'         interpretability.
#'
#' @import ggplot2
#' @noRd

mplierggplot <- function(mpsi, vars, var_name, title = NULL) {
  x_p <- paste0(
    .kardl_settings_env$asym_prefix[1],
    var_name,
    .kardl_settings_env$asym_suffix[1]
  )
  x_n <- paste0(
    .kardl_settings_env$asym_prefix[2],
    var_name,
    .kardl_settings_env$asym_suffix[2]
  )

  x_diff <- paste0(var_name, "_dif")
  upper_ci <- paste0(var_name, "_CI_upper")
  lower_ci <- paste0(var_name, "_CI_lower")

  p <- ggplot(mpsi, aes(x = .data$h)) +
    geom_line(aes(y = .data[[x_p]], color = "Positive")) +
    geom_line(aes(y = .data[[x_n]], color = "Negative"))

  my_breaks <- c("Difference", "Positive", "Negative")
  labels <- c(
    "Difference" = "Difference",
    "Positive" = "Positive Change",
    "Negative" = "Negative Change"
  )
  values <- c(
    # Specify colors for each legend item
    "Difference" = alpha("black", 1),
    "Positive" = alpha("blue", 1),
    "Negative" = alpha("red", 1)
  )
  color <- c("black", "blue", "red")
  fill <- c("transparent", "transparent", "transparent")
  linetype <- c(2, 1, 1)
  size <- c(8, 8, 8) # Increases the width of the legend key

  if (upper_ci %in% colnames(mpsi)) {
    # !is.null(mpsi[[upper_ci]])){

    p <- p +
      geom_ribbon(
        aes(
          ymin = .data[[lower_ci]],
          ymax = .data[[upper_ci]],
          color = "CI"
        ),
        fill = "blue",
        alpha = 0.2
      )

    my_breaks <- c(my_breaks, "CI")
    labels["Difference"] <- "Asymmetry"
    labels <- c(labels, "CI" = "Pointwise CI (asymmetry)")
    values <- c(values, "CI" = alpha("blue", 0.2))
    color <- c(color, "transparent")
    fill <- c(fill, "blue")
    linetype <- c(linetype, 0)
    size <- c(size, 8)
  }
  if (is.null(title)) {
    title <- paste0(
      "Cumulative effect of ",
      var_name,
      " on ",
      vars$dependent_var
    )
  }

  p <- p +
    geom_line(
      aes(y = .data[[x_diff]], color = "Difference"),
      linetype = "dashed"
    ) +
    scale_colour_manual(
      name = "",
      breaks = my_breaks,
      labels = labels,
      values = values
    ) +
    scale_x_continuous(limits = c(0, nrow(mpsi) - 1), expand = c(0, 0)) +
    labs(x = "time", y = "") +
    ggtitle(title) +
    guides(
      color = guide_legend(
        override.aes = list(
          color = color,
          fill = fill,
          linetype = linetype,
          size = size
        )
      )
    ) +
    theme_bw() +
    theme(
      legend.key.width = unit(0, "cm"),
      legend.position = "bottom",
      legend.margin = margin(t = 0, unit = "cm")
    )

  p
}
