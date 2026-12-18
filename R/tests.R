.kardl_bounds_decision <- function(statistic, critical, significance,
                                   t_tail = FALSE) {
  if (length(statistic) != 1L || !is.finite(statistic)) {
    stop("The bounds statistic must be a finite scalar.", call. = FALSE)
  }
  significance <- as.character(significance)
  level_names <- rownames(critical)
  if (significance == "auto") {
    ordered <- level_names[order(as.numeric(level_names))]
    reject <- vapply(ordered, function(s) {
      if (t_tail) {
        statistic < critical[s, "U"]
      } else {
        statistic > critical[s, "U"]
      }
    }, logical(1))
    significance <- if (any(reject)) {
      ordered[which(reject)[1]]
    } else {
      level_names[which.max(as.numeric(level_names))]
    }
  }
  row <- which(abs(as.numeric(level_names) - as.numeric(significance)) < 1e-12)
  if (length(row) != 1L) {
    stop(
      "Significance level unavailable in this critical-value table.",
      call. = FALSE
    )
  }
  lower <- critical[row, "L"]
  upper <- critical[row, "U"]
  reject <- if (t_tail) statistic < upper else statistic > upper
  nonreject <- if (t_tail) statistic > lower else statistic < lower
  code <- if (reject) 1 else if (nonreject) -1 else 0
  percent <- format(100 * as.numeric(significance), trim = TRUE)
  conclusion <- if (code == 1) {
    paste0(
      "Reject H0: the tested restriction is rejected; a cointegration ",
      "conclusion requires the remaining testing sequence and assumptions."
    )
  } else if (code == -1) {
    paste0(
      "Fail to reject H0: insufficient evidence against the tested ",
      "restriction; this does not establish absence of cointegration."
    )
  } else {
    "Inconclusive: the statistic lies within or on the critical bounds."
  }
  list(
    statistic = statistic,
    decision = paste0(conclusion, " (", percent, "% level)"),
    numeric_decision = code, significance_level = significance
  )
}

#' Generate Hypothesis Statements for Bounds Tests
#'
#' Internal function to create formatted null and alternative hypothesis
#' statements for coefficient-based tests in the kardl framework. Used
#' primarily in bounds testing and cointegration procedures.
#'
#' @param var_names Character vector of variable names to be included in the
#'   hypothesis statements.
#' @param ... Additional arguments (currently unused).
#'
#' @return A list of class `kardl_hypotheses` containing:
#'   \item{H0}{Character string describing the null hypothesis that all
#'     specified coefficients equal zero.}
#'   \item{H1}{Character string describing the alternative hypothesis that
#'     not all specified coefficients are zero.}
#'
#' @details
#' This function constructs human-readable hypothesis statements for testing
#' the significance of model coefficients. For a single variable, it creates
#' a simple equality/inequality statement. For multiple variables, it creates
#' a joint hypothesis statement indicating that not all coefficients are zero.
#'
#' The returned object has class `kardl_hypotheses` which has its own print
#' method for clean display.
#'
#' @srrstats {G1.3} All statistical terminology should be clarified and
#'   unambiguously defined.
#' Evidence: R/; man/; vignettes/intro.Rmd.
#' @srrstats {G2.4c} Provide explicit conversion to character via as.character()
#'   (and not paste or paste0).
#' Evidence: R/prepare.R; R/miscellaneous.R.
#' @keywords internal
#' @noRd
kardl_hypotheses <- function(var_names, ...) {
  h0 <- paste0(
    "H0: Coef(",
    paste(var_names, collapse = ") = Coef("),
    ") = 0"
  )

  h1 <- paste0(
    "H1: ",
    ifelse(
      length(var_names) > 1,
      paste0(
        "Not all of ",
        paste0("Coef(", var_names, ")", collapse = ", "),
        " are zero."
      ),
      paste0("Coef(", var_names, ") \u2260 0")
    )
  )
  structure(
    list(H0 = h0, H1 = h1),
    class = c("kardl_hypotheses", "list")
  )
}


#' @export
#' @noRd
summary.kardl_test <- function(object, ...) {
  if (!inherits(object, "kardl_test") || !inherits(object, "htest")) {
    stop(
      "Input object must be of class 'kardl_test' and 'htest' ",
      call. = FALSE
    )
  }
  if (!object$test.func %in% c("pssf", "psst", "narayan")) {
    stop(
      "kardl_decision() is only applicable to test objects from ",
      "pssf, psst, or narayan functions.",
      call. = FALSE
    )
  }
  test_cr_vals <- kardl_critvals(object)
  test_decision <- if (object$test.func == "psst") {
    psst_decision(object$statistic[["t"]], test_cr_vals$crit_vals, object$sig)
  } else {
    pssf_decision(object$statistic[["F"]], test_cr_vals$crit_vals, object$sig)
  }
  notes <- unique(c(object$notes, test_cr_vals$note))
  case_txt <- switch(object$case,
    "1" = "I",
    "2" = "II",
    "3" = "III",
    "4" = "IV",
    "5" = "V"
  )
  structure(
    list(
      statistic = object$statistic,
      case_txt = case_txt,
      case = object$case,
      sample.size = object$sample.size,
      critical_values = test_cr_vals$critical_values,
      critical_sample_size = test_cr_vals$critical_sample_size,
      var_names = object$var_names,
      decision = test_decision$decision,
      hypotheses = object$hypotheses,
      method = object$method,
      numeric_decision = test_decision$numeric_decision,
      significance_level = test_decision$significance_level,
      cr_vals = test_cr_vals$crit_vals,
      k = test_cr_vals$k,
      notes = if (exists("notes")) notes else NULL
    ),
    class = c("kardl_test_summary", "list")
  )
}

#' Make a Decision Using Narayan F Critical Values
#'
#' Internal function to interpret the Narayan F-statistic against critical
#' value bounds and produce a statistical decision regarding cointegration.
#'
#' @param f_stat Numeric. The computed F-statistic from the bounds test.
#' @param cr_vals Data frame containing lower (L) and upper (U) critical
#'   value bounds for different significance levels.
#' @param signif_level Character string specifying the significance level.
#'   Either "auto" for automatic selection based on the test statistic,
#'   or a specific value like "0.10", "0.05", or "0.01".
#'
#' @return A list containing:
#'   \item{statistic}{The input F-statistic.}
#'   \item{decision}{Character string describing the test decision.}
#'   \item{numeric_decision}{Numeric code: 1 (reject H0), 0 (inconclusive),
#'     or -1 (fail to reject H0).}
#'   \item{significance_level}{The significance level used for the decision.}
#'
#' @details
#' This function interprets F bounds using the selected finite-sample table:
#' \itemize{
#'   \item If F-statistic > upper bound: reject the joint coefficient null
#'   \item If F-statistic < lower bound: do not reject the coefficient null
#'   \item If lower bound <= F-statistic <= upper bound: inconclusive
#' }
#'
#' When signif_level is "auto", the function selects the most stringent
#' significance level at which the null can be rejected.
#'
#' @srrstats {G1.3} All statistical terminology should be clarified and
#'   unambiguously defined.
#' Evidence: R/; man/; vignettes/intro.Rmd.
#' @srrstats {G2.3b} Either use tolower() or equivalent to ensure input of
#'   character parameters is not case dependent, or explicitly document that
#'   parameters are strictly case-sensitive.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G3.0} Statistical software should never compare floating point
#'   numbers for equality. All numeric equality comparisons should either ensure
#'   that they are made between integers, or use appropriate tolerances for
#'   approximate equality.
#' Evidence: R/; tests/testthat/.
#' @keywords internal
#' @noRd
narayan_decision <- function(f_stat, cr_vals, signif_level) {
  .kardl_bounds_decision(f_stat, cr_vals, signif_level)
}

#' Make Statistical Decision for Pesaran-Shin-Smith F-test
#'
#' Internal function to interpret the Pesaran-Shin-Smith F-statistic against
#' critical value bounds and produce a statistical decision regarding
#' cointegration.
#'
#' @param pss_f_stat Numeric. The computed F-statistic from the PSS bounds
#'   test.
#' @param cr_vals Data frame containing lower (L) and upper (U) critical
#'   value bounds for different significance levels (0.10, 0.05, 0.025, 0.01).
#' @param signif_level Character string specifying the significance level.
#'   Either "auto" for automatic selection based on the test statistic,
#'   or a specific value like "0.10", "0.05", "0.025", or "0.01".
#'
#' @return A list containing:
#'   \item{statistic}{The input F-statistic.}
#'   \item{decision}{Character string describing the test decision.}
#'   \item{numeric_decision}{Numeric code: 1 (reject H0), 0 (inconclusive),
#'     or -1 (fail to reject H0).}
#'   \item{significance_level}{The significance level used for the decision.}
#'
#' @details
#' This function implements the decision rule for the PSS F-test bounds test:
#' \itemize{
#'   \item If F-statistic > upper bound: reject the joint coefficient null
#'   \item If F-statistic < lower bound: do not reject the coefficient null
#'   \item If lower bound <= F-statistic <= upper bound: inconclusive
#' }
#'
#' The PSS F-test supports four significance levels (10%, 5%, 2.5%, and 1%),
#' providing more granular decision-making than the t-test version.
#'
#' @srrstats {G1.3} All statistical terminology should be clarified and
#'   unambiguously defined.
#' Evidence: R/; man/; vignettes/intro.Rmd.
#' @srrstats {G2.3a} Use match.arg() or equivalent where applicable to only
#'   permit expected values.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G3.0} Statistical software should never compare floating point
#'   numbers for equality. All numeric equality comparisons should either ensure
#'   that they are made between integers, or use appropriate tolerances for
#'   approximate equality.
#' Evidence: R/; tests/testthat/.
#' @keywords internal
#' @noRd
pssf_decision <- function(pss_f_stat, cr_vals, signif_level) {
  .kardl_bounds_decision(pss_f_stat, cr_vals, signif_level)
}

#' Make Statistical Decision for Pesaran-Shin-Smith t-test
#'
#' Internal function to interpret the Pesaran-Shin-Smith t-statistic against
#' critical value bounds and produce a statistical decision regarding the
#' significance of the error correction term in cointegration testing.
#'
#' @param pss_t_stat Numeric. The computed t-statistic from the PSS bounds test.
#' @param psst_cr_vals Data frame containing lower (L) and upper (U) critical
#'   value bounds for different significance levels (0.10, 0.05, 0.025, 0.01).
#' @param signif_level Character string specifying the significance level.
#'   Either "auto" for automatic selection based on the test statistic,
#'   or a specific value like "0.10", "0.05", "0.025", or "0.01".
#'
#' @return A list containing:
#'   \item{statistic}{The input t-statistic.}
#'   \item{decision}{Character string describing the test decision.}
#'   \item{numeric_decision}{Numeric code: 1 (reject H0), 0 (inconclusive),
#'     or -1 (fail to reject H0).}
#'   \item{significance_level}{The significance level used for the decision.}
#'
#' @details
#' This function implements the decision rule for the PSS t-test bounds test.
#' Note that t-statistics are typically negative when testing the error
#' correction term, so the decision rules are:
#' \itemize{
#'   \item If t-statistic < lower bound: reject null, conclude cointegration
#'   \item If t-statistic > upper bound: fail to reject null, no cointegration
#'   \item If lower bound <= t-statistic <= upper bound: inconclusive
#' }
#'
#' The PSS t-test provides an alternative to the F-test, focusing on the
#' significance of the lagged level of the dependent variable in the ARDL
#' specification.
#'
#' @srrstats {G1.3} All statistical terminology should be clarified and
#'   unambiguously defined.
#' Evidence: R/; man/; vignettes/intro.Rmd.
#' @srrstats {G2.3a} Use match.arg() or equivalent where applicable to only
#'   permit expected values.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G3.0} Statistical software should never compare floating point
#'   numbers for equality. All numeric equality comparisons should either ensure
#'   that they are made between integers, or use appropriate tolerances for
#'   approximate equality.
#' Evidence: R/; tests/testthat/.
#' @keywords internal
#' @noRd
psst_decision <- function(pss_t_stat, psst_cr_vals, signif_level) {
  .kardl_bounds_decision(pss_t_stat, psst_cr_vals, signif_level, t_tail = TRUE)
}

#' Extract Critical Values for KARDL Bounds Tests
#'
#' Internal function to retrieve the appropriate critical values for
#' the Pesaran-Shin-Smith F-test, Pesaran-Shin-Smith t-test, or Narayan bounds
#' test based on the test object. This function checks the class and test type
#' of the input object and then extracts the critical values from the
#' corresponding tables, adjusting for the number of regressors and observations
#'  as needed.
#'
#'  @param x An object of class 'kardl_test
#'  @param ... Additional arguments (currently unused).
#'  @return A list of class 'kardl_critvals' containing the critical values,
#'  test function type, number of regressors, and any notes regarding
#'  adjustments made for the critical values.
#'
#' @noRd
kardl_critvals <- function(x, ...) {
  if (!inherits(x, "kardl_test") || !inherits(x, "htest")) {
    stop(
      "Input object must be of class 'kardl_test' and 'htest'.",
      call. = FALSE
    )
  }
  if (!x$test.func %in% c("pssf", "psst", "narayan")) {
    stop("Unknown test function for extracting critical values.", call. = FALSE)
  }
  k <- x$k
  source <- x$critical_values
  if (is.null(source)) {
    source <- if (x$test.func == "narayan") "narayan" else "pss"
  }
  if (length(k) != 1L || !is.finite(k) || k < 0 || k != floor(k) || k > 10) {
    stop(
      "Critical values require an integer k from 0 to 10; k is not truncated.",
      call. = FALSE
    )
  }
  notes <- character()
  table_n <- NA_real_
  if (x$test.func == "psst") {
    crit_vals <- psst_critvals(x$case, k)
  } else if (source == "narayan") {
    n <- x$n
    if (!is.finite(n) || n < 30 || n > 80 || k > 7 || !x$case %in% 2:5) {
      stop(
        "This specification is outside the implemented Narayan table; ",
        "use PSS critical values.",
        call. = FALSE
      )
    }
    table_n <- if (is.null(x$critical_sample_size)) {
      5 * floor(n / 5)
    } else {
      x$critical_sample_size
    }
    crit_vals <- narayan_critvals(x$case, k, as.integer((table_n - 25) / 5))
  } else {
    crit_vals <- pssf_critvals(x$case, k)
  }
  structure(
    list(
      crit_vals = crit_vals, test.func = x$test.func,
      k = k, note = notes, critical_values = source,
      critical_sample_size = table_n
    ),
    class = c("kardl_critvals", "list")
  )
}


#' Symmetry Test for Nonlinear kardl Models
#' @description
#' `r lifecycle::badge('superseded')`
#'
#' This function performs symmetry tests on non-linear KARDL models to assess
#' whether the effects of positive and negative changes in independent variables
#' are statistically different.
#'
#' @details
#' The tests assess equality of the included positive/negative long-run
#' slopes and equality of the sums of short-run difference coefficients.
#' They do not test for every form of nonlinearity. Non-rejection is not
#' proof of symmetry, and cumulative short-run symmetry does not require
#' coefficient equality at each individual lag.
#'
#' The symmetry test is a statistical procedure used to assess the presence of
#' symmetry in the relationship between variables in a model. It is particularly
#' useful in econometric analysis, where it helps to identify whether the
#' effects of changes in one variable on another are symmetric or asymmetric.
#' The test involves estimating a model that includes both positive and negative
#' components of the variables and then performing a Wald test to determine if
#' the coefficients of these components are significantly different from each
#' other.
#' If the test indicates significant differences, it suggests that the
#' relationship is asymmetric, meaning that the impact of increases and
#' decreases in the variables differs.
#' This test returns results for both long-run and short-run variables in a
#' KARDL model. Where applicable, it provides the Wald test statistics,
#' p-values, degrees of freedom, sum of squares, and mean squares for each
#' variable tested.
#' If the null hypothesis of symmetry is rejected, it indicates that the effects
#' of positive and negative changes in the variable are significantly different,
#' suggesting an asymmetric relationship.
#'
#' The non-linear model with one asymmetric variables is specified as follows:
#' \deqn{
#'  \Delta{y_{t}} = \psi + \eta_{0}y_{t - 1} + \eta^{+}_{1} x^{+}_{t - 1}
#'  + \eta^{-}_{1} x^{-}_{t - 1} + \sum_{j = 1}^{p}{\gamma_{j}\Delta y_{t - j}}
#'  + \sum_{j = 0}^{q}{\beta^{+}_{j}\Delta x^{+}_{t - j}}
#'  + \sum_{j = 0}^{m}{\beta^{-}_{j}\Delta x^{-}_{t - j}} + e_{t}
#' }
#'
#' This function performs the symmetry test both for long-run and short-run
#' variables in a kardl model. It uses the \code{\link[nlWaldTest]{nlWaldtest}}
#' function from the \pkg{nlWaldTest} package for long-run variables and the
#' \code{\link[car]{linearHypothesis}} function from the \pkg{car} package for
#' short-run variables.
#'
#' \strong{Long-run symmetry (ratio parameterisation)}
#'
#' The long-run test is performed on the long-run coefficients
#' (ratio form) rather than on the unrestricted level coefficients:
#' \deqn{
#'     H_{0}: -\frac{\eta^{+}_{1}}{\eta_{0}} = -\frac{\eta^{-}_{1}}{\eta_{0}}
#' }
#' \deqn{
#'     H_{1}: -\frac{\eta^{+}_{1}}{\eta_{0}} \neq -\frac{\eta^{-}_{1}}{\eta_{0}}
#' }
#' For \eqn{\eta_0 \neq 0}, this null is algebraically equivalent to
#' \eqn{\eta_1^{+} = \eta_1^{-}}. The implemented Wald statistic uses the
#' gradient of the ratio-form restriction. Wald statistics are not invariant
#' to nonlinear reparameterisation, so its finite-sample value can differ
#' from that obtained from the linear coefficient-difference restriction.
#' This implementation does not establish superior size or power for either
#' parameterisation. Near-zero adjustment coefficients can make the ratio
#' and its local approximation unreliable.
#'
#' \strong{Short-run symmetry}
#'
#' The short-run hypotheses are:
#' \deqn{
#'   H_{0}: \sum_{j = 0}^{q}{\beta^{+}_{j}} = \sum_{j = 0}^{m}{\beta^{-}_{j}}
#' }
#' \deqn{
#'   H_{1}: \sum_{j = 0}^{q}{\beta^{+}_{j}} \neq \sum_{j = 0}^{m}{\beta^{-}_{j}}
#' }
#' Note that the lag orders \eqn{q} and \eqn{m} may differ when
#' \code{different_asym_lag = TRUE} (the default). In that case the restriction
#' compares the cumulative sum of the positive-branch coefficients with the
#' cumulative sum of the negative-branch coefficients, which may contain an
#' unequal number of terms. This is a cumulative restriction, not equality
#' of the coefficients at every lag. The test statistic does not adjust for
#' the fact that the lag structure itself was selected on the same sample.
#'
#' @param kardl_model An object of class \code{kardl_lm} produced by
#'   \code{\link{kardl}} or an object of class \code{kardl_longrun}
#'   produced by \code{\link{kardl_longrun}}.
#' @param selected_vars A character vector specifying the names of the variables
#'  to be included in the symmetry test. If NULL (the default), all eligible
#'  variables will be tested. The variable names should match those used in the
#'   KARDL model, and they can be either long-run or short-run variables. If any
#'   specified variable is not found in the model, an error will be raised.
#' @param component A character string specifying which component(s) of the
#'   model to test for symmetry. The options are "both" (default), "shortrun",
#'   or "longrun". If "both" is selected, the function will perform symmetry
#'   tests for both long-run and short-run variables. If "shortrun" is selected,
#'   only short-run variables will be tested, and if "longrun" is selected, only
#'   long-run variables will be tested. Invalid values will result in an error.
#' @param type A character string specifying the type of test statistic to be
#'   used in the Wald tests. The options are "F" (default) or "Chisq". If "F" is
#'   selected, the function will perform an F-test, which is appropriate for
#'   smaller sample sizes. If "Chisq" is selected, the function will perform a
#'   chi-squared test, which is more suitable for larger sample sizes. Invalid
#'   values will result in an error.
#' @param ... Additional arguments to be passed to the underlying test
#'   functions, such as \code{\link[nlWaldTest]{nlWaldtest}} for long-run tests
#'   or \code{\link[car]{linearHypothesis}} for short-run tests. These arguments
#'   can include options for controlling the behavior of the tests, such as
#'   specifying the type of test statistic or adjusting for multiple
#'   comparisons.
#'
#' @return A list with class "kardl" containing the following components:
#' \itemize{
#' \item \code{long_wald_summary:} A data frame containing the Wald test results
#'  for the long-run variables, including F-statistic, p-value, degrees of
#'  freedom, and residual degrees of freedom.
#' \item \code{long_hypotheses:} A list containing the null and alternative
#'   hypotheses for the long-run variables.
#' \item \code{short_wald_summary:} A data frame containing the Wald test
#' results for the short-run variables, including F-statistic, p-value, degrees
#' of freedom, residual degrees of freedom, and sum of squares.
#' \item \code{short_hypotheses:} A list containing the null and alternative
#'   hypotheses for the short-run variables.
#' }
#' @srrstats {G1.0} Primary method references are in estimation, bounds,
#'   symmetry, long-run and bootstrap help; no new estimator is claimed.
#' Evidence: R/kardl.R; R/tests.R; R/longrun.R; R/multipliers.R.
#' @srrstats {G1.1} The package implements established single-equation methods
#'   with an R formula workflow. Prior software overlap is acknowledged; no
#'   unique component-lag capability or performance superiority is claimed.
#' Evidence: README.md; vignettes/intro.Rmd; ../manuscript/article.Rnw.
#' @srrstats {G1.3} All statistical terminology should be clarified and
#'   unambiguously defined.
#' Evidence: R/; man/; vignettes/intro.Rmd.
#' @srrstats {G2.0} Implement assertions on lengths of inputs, particularly
#'   through asserting that inputs expected to be single- or multi-valued are
#'   indeed so.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G2.3} For univariate character input, restrict values to expected
#'   options and handle or document case sensitivity.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#' @export
#'
#' @import nlWaldTest
#' @importFrom car linearHypothesis
#' @section Methodological basis:
#' The symmetry restrictions follow Shin, Yu, and Greenwood-Nimmo (2014).
#' Long-run restrictions are tested as nonlinear functions of estimated
#' coefficients; short-run restrictions compare included coefficient sums.
#' The Wald calculation uses the fitted coefficient covariance and a local
#' approximation for nonlinear restrictions. The selected F or chi-squared
#' reference is not a bootstrap test of cointegration.
#'
#' @references
#' Shin, Y., Yu, B., and Greenwood-Nimmo, M. (2014). Modelling asymmetric
#' cointegration and dynamic multipliers in a nonlinear ARDL framework.
#' In R. C. Sickles and W. C. Horrace (eds.), \emph{Festschrift in Honor of
#' Peter Schmidt: Econometric Methods and Applications}, pp. 281--314.
#' Springer. \doi{10.1007/978-1-4899-8008-3_9}.
#' @seealso \code{\link{kardl}}, \code{\link{pssf}}, \code{\link{psst}},
#'   \code{\link{ecm}}, \code{\link{narayan}}
#' @examples
#' kardl_model <- kardl(
#'   DriversKilled ~ Lasym(drivers + PetrolPrice) + Sas(PetrolPrice) +
#'     deterministic(law) + trend,
#'   Seatbelts
#' )
#' ast <- symmetrytest(kardl_model)
#' ast
#' # Detailed results of the test:
#' summary(ast)
#' # The null hypothesis of the test is that the model is symmetric, while the
#' # alternative hypothesis is that the model is asymmetric. The test statistic
#' # and p-value are provided in the output. If the p-value is less than a
#' # chosen significance level (e.g., 0.05), we reject the null hypothesis and
#' # conclude that there is evidence of asymmetry in the model.
#'
#' # The default significance level is 0.05, but you can specify a different
#' # level using the 'level' argument in the summary function. For example, to
#' # use a significance level of 0.01, you can use the following code:
#' summary(ast, level = 0.01)
#'
#' # To get symmetry test results in long-run, you can use the following code:
#' kardl_extract(ast, what = "long_wald_summary")
#'
#' # To get symmetry test results in short-run, you can use the following code:
#' kardl_extract(ast, what = "short_wald_summary")
#'
#' # To get the null and alternative hypotheses of the test in long-run,
#' # you can use the following code:
#' kardl_extract(ast, what = "long_hypotheses")
#'
#' # To get the null and alternative hypotheses of the test in short-run,
#' # you can use the following code:
#' kardl_extract(ast, what = "short_hypotheses")
#'
#' # Alternatively, you can also use the symmetrytest function with the
#' # component argument to specify whether you want to test for long-run or
#' # short-run symmetry. For example, to test for long-run symmetry, you can use
#' # the following code:
#' symmetrytest(kardl_model, component = "longrun")
#'
#' # To test for short-run symmetry, you can use the following code:
#' symmetrytest(kardl_model, component = "shortrun")
#'
#' # If you want to test for symmetry with respect to a specific variable,
#' # you can use the selected_vars argument in the symmetrytest function. For
#' # example, to test for symmetry with respect to the drivers variable, you can
#' # use the following code:
#' symmetrytest(kardl_model, selected_vars = "drivers")
#'
#' # To test for symmetry with respect to multiple variables, you can provide
#' # a vector of variable names to the selected_vars argument. For example, to
#' # test for symmetry with respect to both drivers and PetrolPrice, you can use
#' # the following code:
#' symmetrytest(kardl_model, selected_vars = c("drivers", "PetrolPrice"))
#'
#' # Finally, you can also specify the type of test statistic to be used in the
#' # symmetry test. By default, the function uses the Wald test F statistic,
#' # but you can also choose to use the chi-squared test statistic.
#' # For example, to use the chi-squared test statistic, you can use the
#' # following code:
#' symmetrytest(kardl_model, type = "Chisq")
symmetrytest <- function(kardl_model,
                         selected_vars = NULL,
                         component = "both",
                         type = "F",
                         ...) {
  UseMethod("symmetrytest")
}

#' @exportS3Method
symmetrytest.default <- function(kardl_model,
                                 selected_vars = NULL,
                                 component = "both",
                                 type = "F",
                                 ...) {
  stop(
    "symmetrytest() requires a kardl_lm object. ",
    "Please estimate a model using kardl() first.",
    call. = FALSE
  )
}

#' @export
#' @method symmetrytest kardl_longrun
symmetrytest.kardl_longrun <- function(
  kardl_model,
  selected_vars = NULL,
  component = "both",
  type = "F",
  ...
) {
  symmetrytest.kardl_lm(
    kardl_model = kardl_model$original_model,
    selected_vars = selected_vars,
    component = component,
    type = type,
    ...
  )
}

#' Symmetry Test for Nonlinear KARDL Models
#'
#' This function performs symmetry tests on non-linear KARDL models to assess
#' whether the effects of positive and negative changes in independent variables
#' are statistically different. The function evaluates both long-run and
#' short-run variables in the model, providing Wald test statistics, p-values,
#' degrees of freedom, and sum of squares where applicable. The null hypothesis
#' of the test is that the model is symmetric, while the alternative hypothesis
#' is that the model is asymmetric. If the p-value is less than a chosen
#' significance level, we reject the null hypothesis and conclude that there is
#' evidence of asymmetry in the model. The function allows users to specify
#' which variables to test for symmetry, whether to test long-run or short-run
#' components, and the type of test statistic to use (F or chi-squared).
#' Additional arguments can be passed to the underlying test functions for
#' further customization.
#'
#' @param kardl_model The KARDL model object to be tested for symmetry.
#' @param selected_vars A character vector specifying the names of the variables
#' to be included in the symmetry test. If NULL (the default), all eligible
#' variables will be tested. The variable names should match those used in the
#' KARDL model, and they can be either long-run or short-run variables.
#' @param component A character string specifying which component(s) of the
#' model to test for symmetry. The options are "both" (default),
#' "shortrun", or "longrun". If "both" is selected, the function will perform
#'  symmetry  tests for both long-run and short-run variables. If "shortrun" is
#'  selected, only short-run variables will be tested, and if "longrun" is
#'  selected, only long-run variables will be tested. Invalid values will result
#'   in an error.
#' @param type A character string specifying the type of test statistic to be
#' used in the Wald tests. The options are "F" (default) or "Chisq". If "F" is
#' selected, the function will perform an F-test, which is appropriate for
#' smaller sample sizes. If "Chisq" is selected, the function will perform a
#' chi-squared test, which is more suitable for larger sample sizes. Invalid
#' values will result in an error.
#' @param ... Additional arguments to be passed to the underlying test
#' functions, such as \code{\link[nlWaldTest]{nlWaldtest}} for long-run tests or
#'  \code{\link[car]{linearHypothesis}} for short-run tests. These arguments can
#'   include options for controlling the behavior of the tests, such as
#'  specifying the type of test statistic or adjusting for multiple comparisons.
#'
#' @noRd
#' @method symmetrytest kardl_lm
#'
#' @export
symmetrytest.kardl_lm <- function(
  kardl_model,
  selected_vars = NULL,
  component = "both",
  type = "F",
  ...
) {
  component <- match.arg(
    tolower(component),
    choices = c("both", "shortrun", "longrun")
  )
  # to let users input "f" or "chisq" in any case format,
  # we will standardize the input to "F" or "Chisq"
  new_type <- paste0(
    toupper(substr(type, 1, 1)),
    tolower(substr(type, 2, nchar(type)))
  )
  type <- match.arg(new_type, choices = c("F", "Chisq"))

  if (!inherits(kardl_model, "kardl_lm")) {
    stop("Not suitable input.", call. = FALSE)
  }

  if (kardl_model$est_info$type == "ecm") {
    stop("Symmetry test is not suitable for ECM models.", call. = FALSE)
  }

  coef_names <- names(kardl_model$coefficients)
  kardl_wald <- list()

  #--------------------------------------------------
  # Variable selection
  #--------------------------------------------------
  all_sr_vars <- kardl_model$extracted_info$asym_short_vars
  all_lr_vars <- kardl_model$extracted_info$asym_long_vars
  all_testable_vars <- unique(c(all_sr_vars, all_lr_vars))

  if (is.null(selected_vars)) {
    selected_vars <- all_testable_vars
  } else {
    if (!is.character(selected_vars)) {
      stop("'selected_vars' must be NULL or a character vector.", call. = FALSE)
    }
    bad_vars <- setdiff(selected_vars, all_testable_vars)
    if (length(bad_vars) > 0) {
      stop(
        "These variables are not available for symmetry testing: ",
        toString(bad_vars),
        call. = FALSE
      )
    }
  }

  selected_sr_vars <- intersect(selected_vars, all_sr_vars)
  selected_lr_vars <- intersect(selected_vars, all_lr_vars)

  #--------------------------------------------------
  # Long-run symmetry
  #--------------------------------------------------
  if (component %in% c("both", "longrun") && length(selected_lr_vars) > 0) {
    long_wald_tests <- list()

    long_wald_summary <- data.frame()
    long_hypotheses <- list(H0 = list(), H1 = list())

    long_dep <- replace_lag_var(
      .kardl_settings_env$long_coef,
      kardl_model$extracted_info$dependent_var,
      1
    )

    dependent_id <- which(long_dep == coef_names)

    if (length(dependent_id) == 0) {
      stop(
        "Long-run dependent variable coefficient was not found.",
        call. = FALSE
      )
    }

    ms_res <- deviance(kardl_model) / df.residual(kardl_model)

    long_as <- data.frame()

    for (x in selected_lr_vars) {
      pos_param <- replace_lag_var(
        .kardl_settings_env$long_coef,
        paste0(
          .kardl_settings_env$asym_prefix[1],
          x,
          .kardl_settings_env$asym_suffix[1]
        ),
        1
      )
      neg_param <- replace_lag_var(
        .kardl_settings_env$long_coef,
        paste0(
          .kardl_settings_env$asym_prefix[2],
          x,
          .kardl_settings_env$asym_suffix[2]
        ),
        1
      )

      pos_index <- which(pos_param == coef_names)
      neg_index <- which(neg_param == coef_names)

      if (length(pos_index) == 0 || length(neg_index) == 0) {
        next
      }

      long_as <- rbind(
        long_as,
        data.frame(
          var_name = x,
          pos_param = pos_param,
          pos_index = pos_index,
          neg_param = neg_param,
          neg_index = neg_index,
          stringsAsFactors = FALSE
        )
      )
    }

    if (nrow(long_as) > 0) {
      for (v in seq_len(nrow(long_as))) {
        x <- long_as[v, ]

        l_test <- paste0(
          "-b[",
          x$pos_index,
          "]/b[",
          dependent_id,
          "] = -b[",
          x$neg_index,
          "]/b[",
          dependent_id,
          "]"
        )

        long_hypotheses$H0[[x$var_name]] <- paste0(
          "- Coef(",
          x$pos_param,
          ")/Coef(",
          long_dep,
          ") = - Coef(",
          x$neg_param,
          ")/Coef(",
          long_dep,
          ")"
        )
        long_hypotheses$H1[[
          x$var_name
        ]] <- "The positive and negative long-run multipliers differ."
        class(long_hypotheses) <- c("kardl_hypotheses", "list")

        if (identical(type, "F")) {
          # include ... in nlWaldtest
          new_lw <- nlWaldtest(kardl_model, texts = l_test, df2 = TRUE, ...)
          long_wald_tests[[x$var_name]] <- new_lw
          f_val <- unname(new_lw$statistic[["F"]])
          df1 <- unname(new_lw$parameter[[1]])

          sum_sq_approx <- f_val * df1 * ms_res
          mean_sq_approx <- f_val * ms_res

          long_wald_summary <- rbind(
            long_wald_summary,
            data.frame(
              Df = df1,
              `Sum of Sq` = sum_sq_approx,
              `Mean Sq` = mean_sq_approx,
              `F value` = f_val,
              `Pr(>F)` = new_lw$p.value,
              row.names = x$var_name,
              check.names = FALSE
            )
          )
        } else {
          new_lw <- nlWaldtest(kardl_model, texts = l_test)
          long_wald_tests[[x$var_name]] <- new_lw
          chisq_val <- unname(new_lw$statistic[[1]])
          df1 <- unname(new_lw$parameter[[1]])

          long_wald_summary <- rbind(
            long_wald_summary,
            data.frame(
              Df = df1,
              Chisq = chisq_val,
              `Pr(>Chisq)` = new_lw$p.value,
              row.names = x$var_name,
              check.names = FALSE
            )
          )
        }
      }

      if (nrow(long_wald_summary) > 0) {
        if (identical(type, "F")) {
          class(long_wald_summary) <- c("anova", "data.frame")
          attr(long_wald_summary, "note") <- paste0(
            "Long-run tests based on normalized",
            "coefficients."
          )
        } else {
          class(long_wald_summary) <- c("anova", "data.frame")
        }
        attr(long_wald_summary, "heading") <- "Long-run:"
        attr(long_wald_summary, "type") <- "Symmetry Test"
        attr(long_wald_summary, "method") <- paste("Wald Test", type)
        attr(long_wald_summary, "signif.legend") <-
          "Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1"

        kardl_wald$long_wald_summary <- long_wald_summary
        kardl_wald$long_hypotheses <- long_hypotheses
      }
    }
  }

  #--------------------------------------------------
  # Short-run symmetry
  #--------------------------------------------------
  if (component %in% c("both", "shortrun") && length(selected_sr_vars) > 0) {
    short_wald_tests <- list()
    short_wald_summary <- data.frame()
    short_hypotheses <- list(H0 = list(), H1 = list())

    for (v in selected_sr_vars) {
      coef_pos <- coef_neg <- neg_hyp <- pos_hyp <- character(0)

      for (i in 0:kardl_model$args_info$maxlag) {
        pos_lagged <- replace_lag_var(
          .kardl_settings_env$short_coef,
          paste0(
            .kardl_settings_env$asym_prefix[1],
            v,
            .kardl_settings_env$asym_suffix[1]
          ),
          i
        )
        neg_lagged <- replace_lag_var(
          .kardl_settings_env$short_coef,
          paste0(
            .kardl_settings_env$asym_prefix[2],
            v,
            .kardl_settings_env$asym_suffix[2]
          ),
          i
        )

        if (pos_lagged %in% coef_names) {
          coef_pos <- c(coef_pos, pos_lagged)
          pos_hyp <- c(pos_hyp, paste0("Coef(", pos_lagged, ")"))
        }
        if (neg_lagged %in% coef_names) {
          coef_neg <- c(coef_neg, neg_lagged)
          neg_hyp <- c(neg_hyp, paste0("Coef(", neg_lagged, ")"))
        }
      }

      if (length(coef_pos) == 0 || length(coef_neg) == 0) {
        next
      }

      sw <- paste0(
        paste(coef_pos, collapse = " + "),
        " = ",
        paste(coef_neg, collapse = " + ")
      )

      sh_pos_h0 <- paste(pos_hyp, collapse = " + ")
      sh_neg_h0 <- paste(neg_hyp, collapse = " + ")

      short_hypotheses$H0[[v]] <- paste0(sh_pos_h0, " = ", sh_neg_h0)
      short_hypotheses$H1[[v]] <- enc2utf8(paste0(
        sh_pos_h0,
        " \u2260 ", sh_neg_h0
      ))
      class(short_hypotheses) <- c("kardl_hypotheses", "list")

      sw2 <- car::linearHypothesis(
        kardl_model,
        hypothesis.matrix = sw,
        test = if (identical(type, "F")) "F" else "Chisq",
        ...
      )
      short_wald_tests[[v]] <- sw2

      if (identical(type, "F")) {
        short_wald_summary <- rbind(
          short_wald_summary,
          data.frame(
            Df = sw2[2, 3],
            `Sum of Sq` = sw2[2, 4],
            `Mean Sq` = sw2[2, 4] / sw2[2, 3],
            `F value` = sw2[2, 5],
            `Pr(>F)` = sw2[2, 6],
            row.names = v,
            check.names = FALSE
          )
        )
      } else {
        short_wald_summary <- rbind(
          short_wald_summary,
          data.frame(
            Df = sw2[2, "Df"],
            `Sum of Sq` = sw2[2, "Sum of Sq"],
            Chisq = sw2[2, "Chisq"],
            `Pr(>Chisq)` = sw2[2, "Pr(>Chisq)"],
            row.names = v,
            check.names = FALSE
          )
        )
      }
    }

    if (nrow(short_wald_summary) > 0) {
      class(short_wald_summary) <- c("anova", "data.frame")
      attr(short_wald_summary, "signif.legend") <-
        "Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1"
      attr(short_wald_summary, "heading") <- "Short-run:"
      attr(short_wald_summary, "type") <- "Symmetry Test"
      attr(short_wald_summary, "method") <- paste("Wald Test", type)

      kardl_wald$short_wald_summary <- short_wald_summary
      kardl_wald$short_hypotheses <- short_hypotheses
    }
  }

  #--------------------------------------------------
  # Final checks
  #--------------------------------------------------
  if (length(kardl_wald) == 0) {
    stop(
      "No valid symmetry test could be computed for the requested component",
      " and variables.",
      call. = FALSE
    )
  }

  kardl_wald$long_wald_tests <- if (exists("long_wald_tests")) {
    long_wald_tests
  } else {
    NULL
  }
  kardl_wald$short_wald_tests <- if (exists("short_wald_tests")) {
    short_wald_tests
  } else {
    NULL
  }
  kardl_wald$component <- component
  kardl_wald$vars <- selected_vars
  kardl_wald$type <- type
  kardl_wald$call <- match.call()

  for (component in intersect(
    c("long_hypotheses", "short_hypotheses"),
    names(kardl_wald)
  )) {
    attr(kardl_wald[[component]], "kardl_lag_terms") <-
      kardl_model_lag_terms(kardl_model)
  }
  class(kardl_wald) <- c("kardl_symmetric", "list")
  kardl_wald
}


# Preserve explicit deterministic hypotheses; auto selects only the default
# unrestricted specification, never the restricted cases II or IV.
.kardl_bounds_case <- function(model, case, statistic = c("F", "t")) {
  statistic <- match.arg(statistic)
  if (length(case) != 1L || is.na(case) ||
        !case %in% c(1, 2, 3, 4, 5, "auto")) {
    stop("Invalid 'case' specification; use 1--5 or 'auto'.", call. = FALSE)
  }
  has_intercept <- "(Intercept)" %in% names(stats::coef(model))
  generated_trend <- isTRUE(model$extracted_info$trend)
  trend_coefficient <- "trend" %in% names(stats::coef(model))
  automatic <- identical(case, "auto")
  if (automatic) {
    if (trend_coefficient && !generated_trend) {
      stop("A supplied deterministic(trend) requires an explicit PSS case; ",
        "auto cannot decide whether that control represents a linear trend.",
        call. = FALSE
      )
    }
    case <- if (!has_intercept) 1 else if (generated_trend) 5 else 3
  } else {
    case <- as.numeric(case)
  }
  if (statistic == "t" && case %in% c(2, 4)) {
    stop("PSS t bounds are not implemented for restricted cases 2 or 4; ",
      "the requested case is not replaced by case 3 or 5.",
      call. = FALSE
    )
  }
  compatible <- if (case == 1) {
    !has_intercept && !generated_trend
  } else if (case %in% c(2, 3)) {
    has_intercept && !generated_trend
  } else {
    has_intercept && trend_coefficient
  }
  if (!compatible) {
    stop(
      "PSS case ", case, " is incompatible with the fitted intercept/trend. ",
      "Cases I, II/III, and IV/V require respectively no intercept/trend, ",
      "an intercept without a generated trend, and an intercept plus a ",
      "trend coefficient. Refit or choose a compatible case explicitly; ",
      "no case substitution is made.",
      call. = FALSE
    )
  }
  note <- if (automatic) {
    paste0(
      "Automatic deterministic case ", case,
      " uses the fitted intercept/generated-trend convention; it does not ",
      "select restricted deterministic hypotheses or verify their economic ",
      "suitability."
    )
  } else {
    character()
  }
  list(case = case, notes = note)
}

.kardl_bounds_ps_notes <- function(kardl_model, k) {
  if (!length(kardl_model$extracted_info$all_asym_vars)) {
    return(character())
  }
  paste0(
    "Partial-sum specification: table k = ", k,
    " counts included regressor-level columns (excluding y and ",
    "deterministic controls); a long-run positive/negative pair counts ",
    "twice, short-run-only asymmetry does not. This is the package's ",
    "lookup convention, not specification-specific PSS/Narayan calibration. ",
    "The joint level test does not test separate cointegrating ",
    "relationships for the components."
  )
}

# Bounds inference requires the fitted coefficient vector to be identifiable.
.kardl_bounds_check_design <- function(model) {
  coefficients <- stats::coef(model)
  if (anyNA(coefficients) || model$rank < length(coefficients)) {
    stop(
      "Bounds inference requires a full-rank fitted design without aliased ",
      "coefficients. Check sign-regime variation and redundant regressors; ",
      "refit a justified specification. No columns are dropped or table k ",
      "changed automatically.",
      call. = FALSE
    )
  }
  if (stats::df.residual(model) <= 0) {
    stop("Bounds inference requires positive residual degrees of freedom. ",
      "Use more observations or refit a justified smaller specification.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

.kardl_f_bounds <- function(kardl_model, case, signif_level, critical_values,
                            entry = "pssf") {
  if (length(case) != 1L || is.na(case) ||
        !case %in% c(1, 2, 3, 4, 5, "auto")) {
    stop("Invalid 'case' specification.", call. = FALSE)
  }
  valid_levels <- c("auto", "0.10", "0.1", "0.05", "0.025", "0.01")
  if (length(signif_level) != 1L || is.na(signif_level) ||
        !as.character(signif_level) %in% valid_levels) {
    stop("Invalid significance level.", call. = FALSE)
  }
  signif_level <- as.character(signif_level)
  critical_values <- match.arg(critical_values, c("auto", "pss", "narayan"))
  if (identical(kardl_model$est_info$type, "ecm")) {
    stop("Bounds statistics require the unrestricted model fitted by kardl(); ",
      "PSS critical values are not validated here for a two-stage ECM.",
      call. = FALSE
    )
  }
  .kardl_bounds_check_design(kardl_model)
  resolved_case <- .kardl_bounds_case(kardl_model, case, "F")
  case <- resolved_case$case
  notes_array <- resolved_case$notes
  longrun_names <- replace_lag_var(
    .kardl_settings_env$long_coef,
    kardl_model$extracted_info$long_run_vars, 1
  )
  if (case == 2) longrun_names <- c(longrun_names, "(Intercept)")
  if (case == 4) longrun_names <- c(longrun_names, "trend")
  if (!all(longrun_names %in% names(stats::coef(kardl_model)))) {
    stop(
      "The requested level restriction is not present in the fitted model.",
      call. = FALSE
    )
  }
  k <- as.numeric(length(kardl_model$extracted_info$long_run_vars) - 1L)
  notes_array <- c(notes_array, .kardl_bounds_ps_notes(kardl_model, k))
  if (k < 0 || k > 10) {
    stop(
      "PSS critical values are available only for k = 0,...,10; ",
      "no k truncation is applied.",
      call. = FALSE
    )
  }
  n <- as.numeric(stats::nobs(kardl_model))
  eligible <- n >= 30 && n <= 80 && case %in% 2:5 &&
    k <= 7 && signif_level != "0.025"
  requested <- critical_values
  source <- if (requested == "auto") {
    if (eligible) "narayan" else "pss"
  } else {
    requested
  }
  if (source == "narayan" && !eligible) {
    if (case == 1 || signif_level == "0.025") {
      stop(
        "Narayan critical values do not cover case 1 or the 2.5% level; ",
        "use critical_values = 'pss'.",
        call. = FALSE
      )
    }
    source <- "pss"
    notes_array <- c(
      notes_array,
      paste0(
        "Narayan critical values are unavailable for this fitted ",
        "sample/regressor count; using PSS asymptotic critical values ",
        "without truncating n or k."
      )
    )
  }
  if (requested == "auto" && !eligible) {
    notes_array <- c(
      notes_array,
      paste0(
        "Automatic selection uses PSS asymptotic critical values because ",
        "the fitted specification is outside the implemented Narayan ",
        "table's coverage."
      )
    )
  }
  table_n <- if (source == "narayan") 5 * floor(n / 5) else NA_real_
  if (source == "narayan" && table_n != n) {
    notes_array <- c(notes_array, paste0(
      "Using the preceding tabulated sample size n = ",
      table_n, " for the effective n = ", n,
      "; no interpolation or conservativeness guarantee is implied."
    ))
  }
  if (n < 30) {
    notes_array <- c(
      notes_array,
      paste0(
        "No implemented finite-sample table covers n < 30; ",
        "asymptotic reference values may be a poor approximation."
      )
    )
  }
  f_model <- car::linearHypothesis(kardl_model,
    unique(paste(longrun_names, "= 0")),
    test = "F"
  )
  method <- if (source == "narayan") {
    "Bounds F-statistic with Narayan (2005) finite-sample critical values"
  } else {
    "Bounds F-statistic with PSS (2001) asymptotic critical values"
  }
  hypotheses <- kardl_hypotheses(longrun_names)
  attr(hypotheses, "kardl_lag_terms") <- kardl_model_lag_terms(kardl_model)
  alt_text <- paste0(
    "At least one coefficient in the joint level restriction is nonzero"
  )
  structure(list(
    type = "cointegration", case = case,
    statistic = c(F = f_model$F[2]), method = method,
    alternative = alt_text,
    data.name = deparse(substitute(kardl_model)), sample.size = n,
    hypotheses = hypotheses, var_names = longrun_names,
    k = k, n = n, sig = signif_level, notes = notes_array, test.func = entry,
    critical_values = source, critical_sample_size = table_n,
    requested_critical_values = requested
  ), class = c("kardl_test", "htest"))
}

#' Bounds F-Statistic and Critical-Value Selection
#'
#' Compute the joint lagged-level F-statistic of an unrestricted conditional
#' ECM fitted by \code{kardl()}. Critical values can be selected automatically
#' from the implemented Narayan finite-sample table or the PSS asymptotic table.
#'
#' @param kardl_model A \code{kardl_lm} object from \code{kardl()}, or its
#'   \code{kardl_longrun} representation. Two-stage \code{ecm()} fits are not
#'   supported.
#' @param case Deterministic case 1--5 or \code{"auto"}. Automatic selection
#'   uses case 1 without an intercept, case 3 with an intercept/no trend, and
#'   case 5 with an intercept/generated trend. This is a convention, not a
#'   test selecting deterministic restrictions. Explicit compatible choices
#'   are preserved; incompatible ones raise an error without substitution.
#'   Cases 2 and 4 include the restricted intercept or trend in the F null.
#'   A generated trend without an intercept is unsupported. A supplied
#'   deterministic(trend) requires an explicit case; cases 4/5 require its
#'   fitted coefficient named trend, and the user must ensure it is a linear
#'   time trend. Restricted cases 2/4 have no implemented PSS t bounds.
#'   Users must justify the deterministic specification economically.
#' @param signif_level Numeric/character significance level: 0.10, 0.05,
#'   0.025, 0.01, or \code{"auto"}. The latter reports the most stringent
#'   available rejection level (or the largest level if none rejects); it
#'   is not an estimated p-value. Prespecify a level for confirmatory work.
#' @param critical_values One of \code{"auto"}, \code{"pss"}, \code{"narayan"}.
#'   Automatic selection uses Narayan values only when effective \code{nobs()}
#'   is 30--80, case is 2--5, k is 0--7, and the requested level is not 0.025.
#'   Otherwise it uses PSS asymptotic values, recording why. For Narayan,
#'   non-tabulated n uses the preceding multiple of five, without interpolation
#'   or a guarantee of conservativeness. Requests outside the finite-sample
#'   n/k range fall back to PSS with a note. Explicit Narayan requests for
#'   case 1 or 0.025 are rejected. PSS tables cover k = 0--10; k is not capped.
#' @param ... Additional arguments (currently unused).
#'
#' @section Hypothesis testing:
#' The null sets all included lagged-level coefficients to zero, together
#' with the restricted intercept (case 2) or trend (case 4). The alternative
#' is that at least one tested coefficient is nonzero, not an unconditional
#' assertion of cointegration. Above the F I(1) bound rejects, below I(0)
#' does not reject, and the intervening region including equality at either
#' bound is inconclusive. The auxiliary signed t statistic and remaining
#' assumptions/degenerate cases must be considered before equilibrium inference.
#' Non-rejection does not establish the absence of cointegration. The bounds
#' reference assumes the relevant I(0)/I(1) setting and excludes I(2) variables.
#'
#' @section Degenerate level relationships:
#' Write the conditional ECM level terms as
#' \eqn{\pi_y y_{t-1} + \boldsymbol{\pi}_x' x_{t-1}}. The joint F null
#' sets both \eqn{\pi_y} and \eqn{\boldsymbol{\pi}_x} to zero, with any
#' restricted deterministic term. Rejection alone cannot determine which
#' part drives the result.
#'
#' If \eqn{\pi_y=0}, normalization to long-run slopes is undefined. A joint
#' F rejection accompanied by a non-rejecting/inconclusive dependent-level
#' t result does not establish an adjusting level relation. Finite-sample
#' non-rejection is not proof that a population coefficient is exactly zero.
#'
#' If \eqn{\boldsymbol{\pi}_x=0} but \eqn{\pi_y<0}, the dependent
#' variable can be stationary by itself: joint F and dependent-level t tests
#' may both reject without a nontrivial cointegrating relation with the
#' regressors. The possibility of I(0) regressors does not remove the need
#' to assess the dependent variable and the contribution of regressor levels.
#' See McNown, Sam, and Goh (2018) for these distinct degeneracies and an
#' additional lagged-regressor-level test within a bootstrap ARDL framework.
#'
#' This package does not automatically diagnose degeneracy or implement that
#' additional calibrated level test. A partial F test of regressor levels has
#' a different null from \code{pssf()}; do not reuse the joint PSS/Narayan
#' critical values or ordinary OLS p-values as a validated substitute.
#' Assess integration/specification and use a justified testing sequence
#' before interpreting long-run ratios. \code{\link{bootstrap}} supplies
#' conditional multiplier-contrast intervals, not bootstrap cointegration
#' critical values or a remedy for an unidentified long-run relation.
#'
#' @return A \code{kardl_test}/\code{htest} list with \code{statistic},
#'   \code{case}, \code{hypotheses}, effective \code{n}/\code{sample.size},
#'   \code{k}, \code{sig}, \code{notes}, and the selected \code{critical_values}
#'   source and \code{critical_sample_size} (NA for asymptotic values).
#'   \code{summary()} adds critical bounds and the conditional decision.
#' @section Estimable fitted design:
#' Bounds inference requires a full-rank fitted design without aliased
#' coefficients and positive residual degrees of freedom. All F/t entry
#' points, including long-run representations, reject unavailable designs
#' before computing statistics or reference decisions. Check sign-regime
#' variation and redundant controls and refit a substantively justified
#' specification; no columns are dropped or table k reduced automatically.
#' Passing this check does not establish adequate regime support, weak
#' identification, exogeneity, integration assumptions or test calibration.
#'
#' @section Partial-sum specifications:
#' For asymmetric fits, notes report the table-index convention explicitly:
#' k counts included regressor-level columns, excluding the dependent level
#' and deterministic controls. A long-run positive/negative pair counts twice;
#' short-run-only asymmetry leaves a single regressor level. This is a package
#' lookup convention, not a specification-specific calibration result.
#' Partial sums have related increments and can have opposing deterministic
#' drifts, so table transcription agreement does not establish nominal size
#' for every NARDL specification. The joint level restriction is not a separate
#' cointegration test for each component. See Shin, Yu, and Greenwood-Nimmo
#' (2014), \doi{10.1007/978-1-4899-8008-3_9}, for the nonlinear framework;
#' the package does not claim that this expanded k rule is universally implied
#' by that reference. Multiplier bootstrap intervals do not calibrate bounds
#' tests.
#'
#' @section Methodological basis:
#' Pesaran, Shin, and Smith (2001), Tables CI(i)--CI(v), supply the asymptotic
#' F reference values for the five deterministic cases. Narayan (2005),
#' Appendix pp. 1987--1990, supplies the implemented finite-sample case II--V
#' values. These references support the specified bounds framework, not an
#' unconditional cointegration conclusion for every fitted regression. The
#' automatic lookup and rounding rules above are implementation choices.
#'
#' @references
#' Pesaran, M. H., Shin, Y., and Smith, R. J. (2001). Bounds testing approaches
#' to the analysis of level relationships. Journal of Applied Econometrics,
#' 16, 289--326. \doi{10.1002/jae.616}.
#'
#' Narayan, P. K. (2005). The saving and investment nexus for China: evidence
#' from cointegration tests. Applied Economics, 37, 1979--1990.
#' \doi{10.1080/00036840500278103}.
#'
#' McNown, R., Sam, C. Y., and Goh, S. K. (2018). Bootstrapping the
#' autoregressive distributed lag test for cointegration. Applied Economics,
#' 50(13), 1509--1521. \doi{10.1080/00036846.2017.1366643}.
#' @importFrom car linearHypothesis
#' @seealso \code{\link{psst}}, \code{\link{narayan}}
#' @examples
#'
#' # A counterexample: independent stationary y and a random-walk x.
#' # This is an illustration, not an implemented degeneracy test.
#' set.seed(20261021L)
#' degenerate_n <- 400L
#' degenerate_x <- cumsum(stats::rnorm(degenerate_n))
#' degenerate_y <- as.numeric(stats::arima.sim(list(ar = 0.4),
#'   n =
#'     degenerate_n
#' ))
#' degenerate_data <- ts(cbind(y = degenerate_y, x = degenerate_x))
#' degenerate_fit <- kardl(y ~ x, degenerate_data, mode = c(1, 0))
#' degenerate_F <- pssf(degenerate_fit,
#'   case = 3, signif_level = .05,
#'   critical_values = "pss"
#' )
#' degenerate_t <- psst(degenerate_fit, case = 3, signif_level = .05)
#' c(F = unname(degenerate_F$statistic), t = unname(degenerate_t$statistic))
#'
#' # Both restrictions reject here, although y has no population x-level effect.
#' # Read the Degenerate level relationships section before interpreting them.
#'
#'
#' kardl_model <- kardl(
#'   DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
#'     deterministic(law) + trend,
#'   Seatbelts,
#'   mode = c(1, 2, 3, 0)
#' )
#' my_pssF <- pssf(kardl_model, case = "auto", signif_level = "auto")
#' # Getting the results of the test.
#' my_pssF
#' # Getting details of the test.
#' my_summary <- summary(my_pssF)
#' my_summary
#'
#' # Getting the critical values of the test.
#' kardl_extract(my_summary, what = "critical_values")
#'
#' # Using magrittr :
#'
#' @examplesIf requireNamespace("magrittr", quietly = TRUE)
#' library(magrittr)
#' Seatbelts %>%
#'   kardl(
#'     DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
#'       deterministic(law) + trend,
#'     mode = c(1, 2, 3, 0), data = .
#'   ) %>%
#'   pssf()
#'
#' # Getting details of the test results using magrittr:
#' Seatbelts %>%
#'   kardl(
#'     DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
#'       deterministic(law) + trend,
#'     mode = c(1, 2, 3, 0), data = .
#'   ) %>%
#'   pssf() %>%
#'   summary()
#'
#' @export
#'
pssf <- function(kardl_model,
                 case = "auto",
                 signif_level = "auto",
                 critical_values = "auto",
                 ...) {
  UseMethod("pssf")
}

#' @export
#' @method pssf kardl_longrun
pssf.kardl_longrun <- function(
  kardl_model, case = "auto", signif_level = "auto",
  ...
) {
  pssf.kardl_lm(
    kardl_model = kardl_model$original_model,
    case = case,
    signif_level = signif_level,
    ...
  )
}


#' @exportS3Method
pssf.default <- function(kardl_model,
                         case = "auto",
                         signif_level = "auto",
                         ...) {
  stop(
    "pssf() requires a kardl_lm object. ",
    "Please estimate a model using kardl() first.",
    call. = FALSE
  )
}

#' @export
#' @method pssf kardl_lm
pssf.kardl_lm <- function(kardl_model, case = "auto", signif_level = "auto",
                          critical_values = "auto", ...) {
  result <- .kardl_f_bounds(kardl_model, case, signif_level, critical_values)
  result$data.name <- deparse(substitute(kardl_model))
  result
}

#' Bounds F-Statistic Using Narayan Finite-Sample Critical Values
#'
#' Compatibility wrapper for the shared \code{pssf()} F-statistic calculation
#' with \code{critical_values = "narayan"}. Narayan (2005) supplies
#' finite-sample
#' critical values; this is not a distinct cointegration test. The same sample,
#' restriction, table-coverage, fallback, and interpretation rules apply.
#' @inheritSection pssf Degenerate level relationships
#' @inheritParams pssf
#' @inheritSection pssf Hypothesis testing
#' @inherit pssf return
#' @export
#' @section Estimable fitted design:
#' Bounds inference requires a full-rank fitted design without aliased
#' coefficients and positive residual degrees of freedom. All F/t entry
#' points, including long-run representations, reject unavailable designs
#' before computing statistics or reference decisions. Check sign-regime
#' variation and redundant controls and refit a substantively justified
#' specification; no columns are dropped or table k reduced automatically.
#' Passing this check does not establish adequate regime support, weak
#' identification, exogeneity, integration assumptions or test calibration.
#'
#' @section Partial-sum specifications:
#' For asymmetric fits, notes report the table-index convention explicitly:
#' k counts included regressor-level columns, excluding the dependent level
#' and deterministic controls. A long-run positive/negative pair counts twice;
#' short-run-only asymmetry leaves a single regressor level. This is a package
#' lookup convention, not a specification-specific calibration result.
#' Partial sums have related increments and can have opposing deterministic
#' drifts, so table transcription agreement does not establish nominal size
#' for every NARDL specification. The joint level restriction is not a separate
#' cointegration test for each component. See Shin, Yu, and Greenwood-Nimmo
#' (2014), \doi{10.1007/978-1-4899-8008-3_9}, for the nonlinear framework;
#' the package does not claim that this expanded k rule is universally implied
#' by that reference. Multiplier bootstrap intervals do not calibrate bounds
#' tests.
#'
#' @section Methodological basis:
#' The joint-level F statistic is the PSS statistic (Pesaran, Shin, and Smith,
#' 2001); only the requested finite-sample reference values come from Narayan
#' (2005), Appendix pp. 1987--1990. Fallback does not recalculate the statistic
#' or create a second independent test.
#'
#' @references
#' Pesaran, M. H., Shin, Y., and Smith, R. J. (2001). Bounds testing approaches
#' to the analysis of level relationships. Journal of Applied Econometrics,
#' 16(3), 289--326. \doi{10.1002/jae.616}.
#'
#' Narayan, P. K. (2005). The saving and investment nexus for China: evidence
#' from cointegration tests. Applied Economics, 37(17), 1979--1990.
#' \doi{10.1080/00036840500278103}.
#'
#' McNown, R., Sam, C. Y., and Goh, S. K. (2018). Bootstrapping the
#' autoregressive distributed lag test for cointegration. Applied Economics,
#' 50(13), 1509--1521. \doi{10.1080/00036846.2017.1366643}.
#' @seealso \code{\link{pssf}}, \code{\link{psst}}
#' @examples

#' kardl_model<-kardl(
#'                    DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice)+
#'                        deterministic(law)+trend,
#'                    Seatbelts,
#'                    mode=c(1,2,3,0))
#' # my_test<-narayan(kardl_model, case=3, signif_level="auto")
#' my_test<-narayan(kardl_model, case="auto", signif_level="auto")
#' # Getting the results of the test.
#' my_test
#' # Getting details of the test.
#' my_summary<-summary(my_test)
#' my_summary
#'
#' # Getting the critical values of the test.
#' kardl_extract(my_summary, what = "critical_values")
#'
#'
#'
#'
#' # Using magrittr :
#'
#' @examplesIf requireNamespace("magrittr", quietly = TRUE)
#' library(magrittr)
#' Seatbelts %>%
#'   kardl(
#'     DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
#'       deterministic(law) + trend,
#'     mode = c(1, 2, 3, 0), data = .
#'   ) %>%
#'   narayan()
#'
#' # Getting details of the test results using magrittr:
#' Seatbelts %>%
#'   kardl(
#'     DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
#'       deterministic(law) + trend,
#'     mode = c(1, 2, 3, 0), data = .
#'   ) %>%
#'   narayan() %>%
#'   summary()
#'
narayan <- function(kardl_model,
                    case = "auto", signif_level = "auto", ...) {
  UseMethod("narayan")
}

#' @exportS3Method
narayan.default <- function(kardl_model,
                            case = "auto", signif_level = "auto", ...) {
  stop(
    "narayan() requires a kardl_lm object. ",
    "Please estimate a model using kardl() first.",
    call. = FALSE
  )
}

#' @export
#' @method narayan kardl_longrun
#'
narayan.kardl_longrun <- function(kardl_model,
                                  case = "auto", signif_level = "auto", ...) {
  narayan.kardl_lm(
    kardl_model = kardl_model$original_model,
    case = case,
    signif_level = signif_level,
    ...
  )
}


#' Narayan Bounds Test
#'
#' @param kardl_model An object of class \code{kardl_lm} produced by
#'   \code{\link{kardl}} or an object of class \code{kardl_longrun}
#'   produced by \code{\link{kardl_longrun}}.
#' @param case Numeric or character. Specifies the case of the test to be used
#' in the function.
#' @param signif_level Character or numeric. Specifies the significance level to
#'  be used in the function.
#' @param ... Additional arguments passed to methods.
#' @return A `kardl_test` object.
#' @noRd
#' @export
#' @method narayan kardl_lm
narayan.kardl_lm <- function(kardl_model, case = "auto",
                             signif_level = "auto", ...) {
  if (length(case) != 1L || is.na(case) || !case %in% c(2, 3, 4, 5, "auto")) {
    stop(
      "Invalid 'case' specification for Narayan critical values; ",
      "use cases 2-5.",
      call. = FALSE
    )
  }
  result <- .kardl_f_bounds(
    kardl_model, case, signif_level, "narayan",
    entry = "narayan"
  )
  result$data.name <- deparse(substitute(kardl_model))
  result
}


#' Auxiliary PSS t-Bounds Statistic
#'
#' Compute the signed t-statistic on the lagged dependent level in the
#' unrestricted conditional ECM. This is an auxiliary part of the bounds
#' testing sequence, not an independent test establishing cointegration.
#' The null sets that coefficient to zero; the alternative is negative.
#' Compare t in its negative tail: below the I(1) value rejects, above the
#' I(0) value does not reject, and the interval including either bound is
#' inconclusive. No absolute-value comparison is used.
#' @inheritSection pssf Degenerate level relationships
#' @inheritParams pssf
#' @param vcov Optional coefficient covariance matrix. Conventional PSS
#'   reference values are not automatically calibrated for an alternative
#'   covariance estimator; supplying one does not establish robust inference.
#' @details
#' PSS t-reference tables are asymptotic. Only compatible cases 1, 3, and 5
#' are supported. Explicit cases 2/4 are rejected, not relabelled as 3/5.
#' Incompatible fitted intercept/trend choices also raise an error. Do not
#' silently pair a restricted-case F result with a different-case t result.
#' Two-stage \code{ecm()} residual fits are rejected because the reference
#' distribution used here is not validated for that estimator.
#' @return A \code{kardl_test}/\code{htest} object with the signed statistic,
#'   coefficient hypotheses, case, regressor count, and effective sample size.
#' @export
#' @importFrom stats vcov
#' @importFrom lmtest coeftest
#' @seealso \code{\link{pssf}}, \code{\link{narayan}}
#' @section Estimable fitted design:
#' Bounds inference requires a full-rank fitted design without aliased
#' coefficients and positive residual degrees of freedom. All F/t entry
#' points, including long-run representations, reject unavailable designs
#' before computing statistics or reference decisions. Check sign-regime
#' variation and redundant controls and refit a substantively justified
#' specification; no columns are dropped or table k reduced automatically.
#' Passing this check does not establish adequate regime support, weak
#' identification, exogeneity, integration assumptions or test calibration.
#'
#' @section Partial-sum specifications:
#' For asymmetric fits, notes report the table-index convention explicitly:
#' k counts included regressor-level columns, excluding the dependent level
#' and deterministic controls. A long-run positive/negative pair counts twice;
#' short-run-only asymmetry leaves a single regressor level. This is a package
#' lookup convention, not a specification-specific calibration result.
#' Partial sums have related increments and can have opposing deterministic
#' drifts, so table transcription agreement does not establish nominal size
#' for every NARDL specification. The joint level restriction is not a separate
#' cointegration test for each component. See Shin, Yu, and Greenwood-Nimmo
#' (2014), \doi{10.1007/978-1-4899-8008-3_9}, for the nonlinear framework;
#' the package does not claim that this expanded k rule is universally implied
#' by that reference. Multiplier bootstrap intervals do not calibrate bounds
#' tests.
#'
#' @section Methodological basis:
#' Pesaran, Shin, and Smith (2001), Tables CII(i), CII(iii), and CII(v),
#' provide the asymptotic t reference values for cases I, III, and V.
#' The coefficient and negative-tail comparison above specify what is tested.
#' These tables are not Narayan finite-sample t values and are not a
#' calibration for arbitrary covariance estimators or generated ECM residuals.
#'
#' @references
#' Pesaran, M. H., Shin, Y., and Smith, R. J. (2001). Bounds testing approaches
#' to the analysis of level relationships. Journal of Applied Econometrics,
#' 16, 289--326. \doi{10.1002/jae.616}.
#'
#' McNown, R., Sam, C. Y., and Goh, S. K. (2018). Bootstrapping the
#' autoregressive distributed lag test for cointegration. Applied Economics,
#' 50(13), 1509--1521. \doi{10.1080/00036846.2017.1366643}.
#' @examples

#' kardl_model<-kardl(
#'                    DriversKilled~PetrolPrice+drivers+asym(PetrolPrice)+
#'                          deterministic(law)+trend,
#'                    Seatbelts,
#'                    mode=c(1,2,3,0))
#' my_test<-psst(kardl_model)
#' # Getting the results of the test.
#' my_test
#' # Getting details of the test.
#' my_summary<-summary(my_test)
#' my_summary
#'
#' # Getting the critical values of the test.
#' kardl_extract(my_summary, what = "critical_values")
#'
#' # Using a robust variance-covariance matrix for the test:
#' if (requireNamespace("sandwich", quietly = TRUE)) {
#'     vcov_matrix <- sandwich::vcovHC(kardl_model)
#'     my_test_robust <- psst(kardl_model,
#'                            case = "auto",
#'                            signif_level =0.01,
#'                            vcov = vcov_matrix)
#'   my_test_robust
#' }
#'
#'
#' # Using magrittr :
#'
#' @examplesIf requireNamespace("magrittr", quietly = TRUE)
#' library(magrittr)
#' Seatbelts %>%
#'   kardl(
#'     DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
#'       deterministic(law) + trend,
#'     mode = c(1, 2, 3, 0), data = .
#'   ) %>%
#'   psst()
#'
#' # Getting details of the test results using magrittr:
#' Seatbelts %>%
#'   kardl(
#'     DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
#'       deterministic(law) + trend,
#'     mode = c(1, 2, 3, 0), data = .
#'   ) %>%
#'   psst() %>%
#'   summary()
#'
psst <- function(kardl_model, case = "auto",
                 signif_level = "auto", vcov = NULL, ...) {
  UseMethod("psst")
}
#' Default method for psst function
#'
#' This function is called when the input object is not of class 'kardl_lm'.
#'
#' @noRd
#' @export
psst.default <- function(kardl_model, case = "auto",
                         signif_level = "auto", vcov = NULL, ...) {
  stop(
    "psst() requires a kardl_lm object. ",
    "Please estimate a model using kardl() first.",
    call. = FALSE
  )
}

#' @export
#' @method psst kardl_longrun
psst.kardl_longrun <- function(kardl_model, case = "auto",
                               signif_level = "auto", vcov = NULL, ...) {
  psst.kardl_lm(
    kardl_model = kardl_model$original_model,
    case = case,
    signif_level = signif_level, vcov = vcov,
    ...
  )
}

#' Pesaran, Shin, and Smith t Bounds Test
#'
#' This function performs the Pesaran, Shin, and Smith (PSS) t Bound test to
#' assess the presence of a long-term relationship (cointegration) between
#' variables in the context of an autoregressive distributed lag (ARDL) model.
#' @param kardl_model An object of class \code{kardl_lm} produced by
#'   \code{\link{kardl}} or an object of class \code{kardl_longrun}
#'   produced by \code{\link{kardl_longrun}}.
#' @param ... Additional arguments passed to methods.
#' @return A `kardl_test` object.
#' @method psst kardl_lm
#' @noRd
#' @export
psst.kardl_lm <- function(kardl_model, case = "auto", signif_level = "auto",
                          vcov = NULL,
                          ...) {
  if (identical(kardl_model$est_info$type, "ecm")) {
    stop(
      "PSS t-bounds critical values are not validated here for a two-stage ",
      "ECM; fit the unrestricted model with kardl().",
      call. = FALSE
    )
  }
  .kardl_bounds_check_design(kardl_model)
  valid_levels <- c("auto", "0.10", "0.1", "0.05", "0.025", "0.01")
  if (length(signif_level) != 1L || is.na(signif_level) ||
        !as.character(signif_level) %in% valid_levels) {
    stop("Invalid significance level.", call. = FALSE)
  }
  signif_level <- as.character(signif_level)
  resolved_case <- .kardl_bounds_case(kardl_model, case, "t")
  case <- resolved_case$case
  notes_array <- resolved_case$notes

  if (!is.null(vcov)) {
    vcov_matrix <- vcov
  } else {
    vcov_matrix <- stats::vcov(kardl_model, ...)
  }
  coef_test <- lmtest::coeftest(kardl_model, vcov = vcov_matrix, ...)

  if (kardl_model$est_info$type == "ecm") {
    test_var_name <- "EcmRes"
  } else {
    test_var_name <- replace_lag_var(
      .kardl_settings_env$long_coef,
      kardl_model$extracted_info$dependent_var,
      1
    )
  }

  pss_t_stat <- coef_test[test_var_name, 3]
  k <- length(kardl_model$extracted_info$long_run_vars) - 1

  notes_array <- c(notes_array, .kardl_bounds_ps_notes(kardl_model, k))

  hypotheses <- structure(
    list(
      H0 = paste0("H0: Coef(", test_var_name, ") = 0"),
      H1 = paste0("H1: Coef(", test_var_name, ") < 0")
    ),
    class = c("kardl_hypotheses", "list"),
    kardl_lag_terms = kardl_model_lag_terms(kardl_model)
  )
  structure(
    list(
      type = "cointegration",
      case = case,
      statistic = c("t" = pss_t_stat),
      method = "PSS auxiliary t-bounds statistic on the lagged dependent level",
      alternative = "The lagged-dependent-level coefficient is negative",
      data.name = deparse(substitute(kardl_model)),
      sample.size = as.numeric(stats::nobs(kardl_model)),
      hypotheses = hypotheses,
      var_names = test_var_name,
      k = k,
      n = as.numeric(stats::nobs(kardl_model)),
      sig = signif_level,
      notes = notes_array,
      test.func = "psst"
    ),
    class = c("kardl_test", "htest")
  )
}
