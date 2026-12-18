#' Compute Long-Run Multipliers from a kardl Model
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' This function calculates the long-run parameters of a KARDL model estimated
#' using the \code{kardl} function. The long-run parameters are calculated by
#' dividing the negative of the coefficients of the independent variables by
#' the coefficient of the dependent variable. If an intercept is included in
#' the model, it is also standardized by dividing it by the negative of the
#' long-run parameter of the dependent variable.
#' @details
#' For objects fitted by \code{ecm()}, long-run multipliers are the slopes
#' of the stored first-stage level regression. Their summary uses that
#' regression's conventional covariance matrix and residual degrees of
#' freedom, rather than the unrestricted-ECM delta-method calculation.
#' These conventional summaries do not establish cointegration or supply
#' heteroskedasticity/serial-correlation robust inference. For these objects,
#' a covariance matrix supplied to \code{summary()} must refer to the
#' first-stage long-run slopes, with matching row and column names.
#'
#' For unrestricted conditional ECM fits, the summary calculates standard
#' errors of the normalized long-run multipliers using the delta method, which
#' accounts for the covariance between the
#' coefficients. The fitted values and residuals of the long-run model are
#' calculated based on the original data and the long-run multipliers.
#'
#' The function returns an object of class \code{kardl_longrun}, which contains
#' the long-run multipliers, their standard errors, t-statistics, p-values,
#' fitted values, residuals, and other relevant information for further
#' analysis and diagnostics.
#'
#' Note that the fitted values and residuals from the long-run model are not
#' centered (i.e., they do not have a mean of zero) by design, which means that
#' diagnostic plots and residual-based tests may not be valid for this model.
#' The primary focus of this function is on the estimation of the long-run
#' multipliers and their associated statistics.
#'
#' The long-run multipliers are calculated using the formula:
#' \deqn{LRM_i = -\frac{\eta_i}{\eta_0}}.
#'
#' t-values and p-values are calculated using the standard errors obtained from
#' the delta method, which accounts for the covariance between the coefficients.
#' Delta method formula for standard errors of long-run multipliers:
#' \deqn{SE(LR_i) = \sqrt{(A^2) \cdot Var(\eta_i) + 2 \cdot A \cdot B \cdot
#' Cov(\eta_i, \eta_0) + (B^2) \cdot Var(\eta_0)}}
#' where \deqn{A = \frac{\partial LRM_i}{\partial \eta_i} = -\frac{1}{\eta_0}}
#' and \deqn{B = \frac{\partial LRM_i}{\partial \eta_0} =
#' \frac{\eta_i}{\eta_0^2}}.
#' Hence, \eqn{\eta_i} is the coefficient of the independent variable and
#' \eqn{\eta_0} is the coefficient of the dependent variable in the original
#' KARDL model.
#' @param kardl_model An object of class \code{kardl_lm} estimated using
#'        \code{kardl()} or the supported two-stage \code{ecm()} route.
#' @param ... Additional arguments (currently not used).
#'
#' @return An object of class \code{kardl_longrun}, which is a list containing:
#' \itemize{
#'    \item \code{coefficients}: A named vector of long-run multipliers.
#'    \item \code{residuals}: A vector of residuals from the long-run model.
#'    \item \code{effects}: A vector of effects from the long-run model.
#'    \item \code{rank}: The rank of the long-run model.
#'    \item \code{fitted.values}: A vector of fitted values from the long-run
#'          model.
#'    \item \code{assign}: A vector indicating the assignment of coefficients
#'          to terms in the long-run model.
#'    \item \code{qr}: The QR decomposition of the design matrix of the
#'          long-run model.
#'    \item \code{df.residual}: The degrees of freedom of the residuals of the
#'          long-run model.
#'    \item \code{xlevels}: A list of factor levels used in the long-run model.
#'    \item \code{call}: The matched call used to create the long-run model.
#'    \item \code{terms}: The terms object of the long-run model.
#'    \item \code{model}: The data frame used in the long-run model.
#' }
#'
#' @export
#' @import stats
#' @importFrom msm deltamethod
#'
#' @srrstats {G1.3} All statistical terminology should be clarified and
#'   unambiguously defined.
#' Evidence: R/; man/; vignettes/intro.Rmd.
#' @srrstats {G2.0} Implement assertions on lengths of inputs, particularly
#'   through asserting that inputs expected to be single- or multi-valued are
#'   indeed so.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G3.1} Statistical software which relies on covariance calculations
#'   should enable users to choose between different algorithms for calculating
#'   covariances, and should not rely solely on covariances from the stats::cov
#'   function.
#' Evidence: R/longrun.R; R/tests.R; R/multipliers.R.
#' @srrstats {G3.1a} The ability to use arbitrarily specified covariance methods
#'   should be documented (typically in examples or vignettes).
#' Evidence: R/longrun.R; R/tests.R; R/multipliers.R.
#' @srrstats {TS4.2} Results use documented kardl_lm, kardl_longrun,
#'   kardl_mplier, kardl_boot and test classes with extraction methods.
#'   Returning the input data class is not required for the chosen alternative.
#' Evidence: R/extract.R; R/kardl.R; R/longrun.R; R/multipliers.R;
#'   tests/testthat/test-extract.R.
#' @srrstats {TS4.0b} Results use documented kardl_lm, kardl_longrun,
#'   kardl_mplier, kardl_boot and test classes with extraction methods.
#'   Returning the input data class is not required for the chosen alternative.
#' Evidence: R/extract.R; R/kardl.R; R/longrun.R; R/multipliers.R;
#'   tests/testthat/test-extract.R.
#' @section Methodological basis:
#' The coefficient-ratio normalization is the ARDL long-run mapping described
#' by Pesaran and Shin (1999), extended to positive/negative components by
#' Shin, Yu, and Greenwood-Nimmo (2014). Oehlert (1992) describes the delta
#' method used to approximate the covariance of smooth coefficient functions;
#' the derivatives above specify its application here. Delta-method accuracy
#' is a local approximation and can be poor when the adjustment denominator
#' is near zero. It does not establish cointegration. The separate two-stage
#' route uses the first-stage regression covariance, as documented above.
#' @references
#' Pesaran, M. H. and Shin, Y. (1999). An autoregressive distributed-lag
#' modelling approach to cointegration analysis. In S. Strom (ed.),
#' \emph{Econometrics and Economic Theory in the 20th Century}, pp. 371--413.
#' Cambridge University Press. \doi{10.1017/CCOL521633230.011}.
#'
#' Shin, Y., Yu, B., and Greenwood-Nimmo, M. (2014). Modelling asymmetric
#' cointegration and dynamic multipliers in a nonlinear ARDL framework.
#' In R. C. Sickles and W. C. Horrace (eds.), \emph{Festschrift in Honor of
#' Peter Schmidt: Econometric Methods and Applications}, pp. 281--314.
#' Springer. \doi{10.1007/978-1-4899-8008-3_9}.
#'
#' Oehlert, G. W. (1992). A note on the delta method. The American
#' Statistician, 46(1), 27--29. \doi{10.1080/00031305.1992.10475842}.
#' @seealso \code{\link{kardl}}, \code{\link{pssf}}, \code{\link{psst}}
#'
#' @examples
#'
#' kardl_model <- kardl(
#'   DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
#'     deterministic(law) + trend,
#'   Seatbelts,
#'   mode = c(1, 2, 3, 0)
#' )
#' long <- kardl_longrun(kardl_model)
#'
#' # Calculate the long-run multipliers
#' long
#'
#' # Details of the long-run multipliers
#' summary(long)
#'
#' # Using magrittr
#' @examplesIf requireNamespace("magrittr", quietly = TRUE)
#' library(magrittr)
#' Seatbelts %>%
#'   kardl(
#'     DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
#'       deterministic(law) + trend,
#'     mode = c(1, 2, 3, 0), data = .
#'   ) %>%
#'   kardl_longrun() %>%
#'   summary()
kardl_longrun <- function(kardl_model, ...) {
  UseMethod("kardl_longrun")
}

#' @exportS3Method
kardl_longrun.default <- function(kardl_model, ...) {
  stop(
    "kardl_longrun() requires a kardl_lm object. ",
    "Please estimate a model using kardl() first.",
    call. = FALSE
  )
}


#' Compute Long-Run Multipliers from a kardl Model
#'
#' This function calculates the long-run parameters of a KARDL model estimated
#' using the \code{kardl} function. The long-run parameters are calculated by
#' dividing the negative of the coefficients of the independent variables by
#' the coefficient of the dependent variable. If an intercept is included in
#' the model, it is also standardized by dividing it by the negative of the
#' long-run parameter of the dependent variable.
#'
#' @noRd
#' @export
#' @method  kardl_longrun kardl_lm

kardl_longrun.kardl_lm <- function(kardl_model, ...) {
  ecm_source <- NULL
  if (identical(kardl_model$est_info$type, "ecm")) {
    ecm_source <- kardl_model
    stage <- kardl_model$ecm$ecm_l
    if (is.null(stage)) {
      stop("The ECM object lacks its first-stage long-run fit.", call. = FALSE)
    }
    level_names <- replace_lag_var(
      .kardl_settings_env$long_coef,
      kardl_model$extracted_info$long_run_vars, 1
    )
    slopes <- stats::coef(stage)[level_names[-1]]
    if (any(!is.finite(slopes))) {
      stop(
        "Long-run multipliers require identifiable first-stage coefficients.",
        call. = FALSE
      )
    }
    # Reuse the long-run result constructor with normalized level coefficients.
    # Inference below uses the first-stage covariance, not an invented ECM
    # ratio.
    kardl_model$coefficients <- c(stats::setNames(-1, level_names[1]), slopes)
    kardl_model$model <- stats::model.frame(stage)
  }
  obj_coef <- kardl_model$coefficients

  my_vars <- replace_lag_var(
    .kardl_settings_env$long_coef,
    kardl_model$extracted_info$long_run_vars,
    1
  )

  my_dep <- my_vars[1]
  my_indep_vars <- my_vars[-1]
  my_assign <- rep(1, length(my_indep_vars))

  multipliers_coef <- -obj_coef[my_indep_vars] / obj_coef[my_dep]

  my_data <- kardl_model$model[, my_vars, drop = FALSE]
  my_data <- as.data.frame(my_data)

  indep_matrix <- as.matrix(
    my_data[, !names(my_data) %in% my_dep, drop = FALSE]
  )
  fitted_values <- indep_matrix %*% as.vector(multipliers_coef)
  residuals_values <- as.numeric(my_data[, my_dep] - fitted_values)

  tol <- 1e-7
  qr_x <- qr(indep_matrix, tol = tol, LAPACK = FALSE)
  qr_x$tol <- tol

  qty <- qr.qty(qr_x, my_data[, my_dep])
  eff <- numeric(length(my_data[, my_dep]))
  eff[qr_x$pivot[1:qr_x$rank]] <- qty[1:qr_x$rank]
  eff[-seq_len(ncol(qr_x$qr))] <- qty[-(1:qr_x$rank)]
  names(eff) <- names(multipliers_coef)

  my_terms <- as.formula(
    paste(my_dep, "~", paste(my_indep_vars, collapse = " + "), "-1")
  )
  proper_terms <- terms(my_terms, data = my_data)

  lm_obj <- list(
    original_model = kardl_model,
    coefficients = multipliers_coef,
    residuals = residuals_values,
    effects = eff,
    rank = length(multipliers_coef),
    fitted.values = as.vector(fitted_values),
    assign = my_assign,
    qr = qr_x,
    df.residual = length(residuals_values) - length(multipliers_coef),
    xlevels = kardl_model$xlevels,
    call = match.call(),
    terms = proper_terms,
    model = my_data,
    depvar = my_dep,
    indepvars = my_indep_vars
  )

  class(lm_obj) <- c("kardl_longrun", "lm")

  if (!is.null(ecm_source)) {
    lm_obj$original_model <- ecm_source
    lm_obj$longrun_vcov <- stats::vcov(stage)[my_indep_vars, my_indep_vars,
      drop = FALSE
    ]
    lm_obj$inference_df <- stats::df.residual(stage)
  }

  attr(lm_obj, "estimation_type") <- "Long-run multipliers"
  warning(
    "Coefficients, standard errors, t-statistics and p-values are reliably ",
    "estimated.\n",
    "Fitted values and residuals are NOT centered (E(u) \u2260 0 by design) ",
    "\u2192 diagnostic plots and residual-based tests are invalid.",
    call. = FALSE
  )

  lm_obj
}


#' @import stats
#' @export
#' @method  summary kardl_longrun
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
#' @noRd
summary.kardl_longrun <- function(object, vcov = NULL, ...) {
  obj_coef <- object$original_model$coefficients

  if (!is.null(object$longrun_vcov)) {
    vcov_matrix <- if (is.null(vcov)) object$longrun_vcov else vcov
  } else if (is.null(vcov)) {
    vcov_matrix <- stats::vcov(object$original_model)
  } else {
    vcov_matrix <- vcov
  }


  my_dep <- object$depvar

  multipliers_coef <- object$coefficients

  first_part <- -1 / obj_coef[my_dep]

  lr_var <- if (!is.null(object$longrun_vcov)) {
    diag(
      vcov_matrix[
        names(multipliers_coef), names(multipliers_coef),
        drop = FALSE
      ]
    )
  } else {
    vapply(
      names(multipliers_coef),
      function(i) {
        second_part <- obj_coef[i] / (obj_coef[my_dep]^2)
        (first_part^2) *
          vcov_matrix[i, i] +
          2 * first_part * second_part * vcov_matrix[i, my_dep] +
          (second_part^2) * vcov_matrix[my_dep, my_dep]
      },
      numeric(1)
    )
  }

  multipliers_coef_se <- sqrt(as.vector(lr_var))
  tvals <- multipliers_coef / multipliers_coef_se
  pvals <- 2 * stats::pt(-abs(tvals),
    df = if (is.null(object$inference_df)) {
      stats::df.residual(object$original_model)
    } else {
      object$inference_df
    }
  )

  coef_table <- cbind(
    Estimate = multipliers_coef,
    `Std. Error` = multipliers_coef_se,
    `t value` = tvals,
    `Pr(>|t|)` = pvals
  )

  ans <- list(
    call = object$call,
    coefficients = coef_table,
    sigma = sqrt(
      sum(object$residuals^2) / object$df.residual
    ),
    df = c(
      object$rank,
      object$df.residual,
      length(object$coefficients)
    ),
    r.squared = NA_real_,
    adj.r.squared = NA_real_,
    fstatistic = NA,
    cov.unscaled = NA,
    estimation_type = attr(object, "estimation_type")
  )

  class(ans) <- c("summary_kardl_longrun", "summary.lm")
  attr(ans, "kardl_lag_terms") <- kardl_model_lag_terms(object$original_model)

  ans
}
