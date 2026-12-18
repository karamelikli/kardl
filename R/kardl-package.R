#' @section Methods and references:
#' \describe{
#' \item{Estimation}{\code{\link{kardl}} connects linear ARDL, unrestricted
#' conditional ECM, and partial-sum NARDL specifications to their sources.}
#' \item{Two-stage ECM}{\code{\link{ecm}} gives the separate residual-based
#' estimation background and its inference limits.}
#' \item{Bounds evidence}{\code{\link{pssf}}, \code{\link{psst}}, and
#' \code{\link{narayan}} identify statistics and asymptotic/finite-sample
#' tables.}
#' \item{Long-run and dynamic effects}{\code{\link{kardl_longrun}} documents
#' normalization and the delta method; \code{\link{mplier}} documents response
#' recursion and the signed negative path.}
#' \item{Symmetry and uncertainty}{\code{\link{symmetrytest}} documents
#' coefficient restrictions; \code{\link{bootstrap}} documents conditional
#' residual resampling and pointwise percentile intervals.}
#' }
#' The references are linked to the procedures they describe. They do not
#' validate every package option or replace specification checks.
#'
#' @section Scope and empirical limits:
#' \code{\link{kardl}} documents the conditional single-equation assumptions,
#' integration/deterministic choices, stability, breaks, high-dimensional
#' search limits, and absence of structural shock identification or heavy-tail
#' robust estimation. \code{\link{mplier}} returns conditional regressor-change
#' paths; \code{\link{bootstrap}} describes its independent homoskedastic
#' residual-resampling assumptions. These facilities do not validate a causal
#' design, arbitrary covariance changes, or a forecasting exercise.
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom lifecycle deprecated
## usethis namespace: end
NULL
