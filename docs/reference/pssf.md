# Bounds F-Statistic and Critical-Value Selection

Compute the joint lagged-level F-statistic of an unrestricted
conditional ECM fitted by
[`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md).
Critical values can be selected automatically from the implemented
Narayan finite-sample table or the PSS asymptotic table.

## Usage

``` r
pssf(
  kardl_model,
  case = "auto",
  signif_level = "auto",
  critical_values = "auto",
  ...
)
```

## Arguments

- kardl_model:

  A `kardl_lm` object from
  [`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md),
  or its `kardl_longrun` representation. Two-stage
  [`ecm()`](https://karamelikli.github.io/kardl/reference/ecm.md) fits
  are not supported.

- case:

  Deterministic case 1–5 or `"auto"`. Automatic selection uses case 1
  without an intercept, case 3 with an intercept/no trend, and case 5
  with an intercept/generated trend. This is a convention, not a test
  selecting deterministic restrictions. Explicit compatible choices are
  preserved; incompatible ones raise an error without substitution.
  Cases 2 and 4 include the restricted intercept or trend in the F null.
  A generated trend without an intercept is unsupported. A supplied
  deterministic(trend) requires an explicit case; cases 4/5 require its
  fitted coefficient named trend, and the user must ensure it is a
  linear time trend. Restricted cases 2/4 have no implemented PSS t
  bounds. Users must justify the deterministic specification
  economically.

- signif_level:

  Numeric/character significance level: 0.10, 0.05, 0.025, 0.01, or
  `"auto"`. The latter reports the most stringent available rejection
  level (or the largest level if none rejects); it is not an estimated
  p-value. Prespecify a level for confirmatory work.

- critical_values:

  One of `"auto"`, `"pss"`, `"narayan"`. Automatic selection uses
  Narayan values only when effective
  [`nobs()`](https://rdrr.io/r/stats/nobs.html) is 30–80, case is 2–5, k
  is 0–7, and the requested level is not 0.025. Otherwise it uses PSS
  asymptotic values, recording why. For Narayan, non-tabulated n uses
  the preceding multiple of five, without interpolation or a guarantee
  of conservativeness. Requests outside the finite-sample n/k range fall
  back to PSS with a note. Explicit Narayan requests for case 1 or 0.025
  are rejected. PSS tables cover k = 0–10; k is not capped.

- ...:

  Additional arguments (currently unused).

## Value

A `kardl_test`/`htest` list with `statistic`, `case`, `hypotheses`,
effective `n`/`sample.size`, `k`, `sig`, `notes`, and the selected
`critical_values` source and `critical_sample_size` (NA for asymptotic
values). [`summary()`](https://rdrr.io/r/base/summary.html) adds
critical bounds and the conditional decision.

## Hypothesis testing

The null sets all included lagged-level coefficients to zero, together
with the restricted intercept (case 2) or trend (case 4). The
alternative is that at least one tested coefficient is nonzero, not an
unconditional assertion of cointegration. Above the F I(1) bound
rejects, below I(0) does not reject, and the intervening region
including equality at either bound is inconclusive. The auxiliary signed
t statistic and remaining assumptions/degenerate cases must be
considered before equilibrium inference. Non-rejection does not
establish the absence of cointegration. The bounds reference assumes the
relevant I(0)/I(1) setting and excludes I(2) variables.

## Degenerate level relationships

Write the conditional ECM level terms as \\\pi_y y\_{t-1} +
\boldsymbol{\pi}\_x' x\_{t-1}\\. The joint F null sets both \\\pi_y\\
and \\\boldsymbol{\pi}\_x\\ to zero, with any restricted deterministic
term. Rejection alone cannot determine which part drives the result.

If \\\pi_y=0\\, normalization to long-run slopes is undefined. A joint F
rejection accompanied by a non-rejecting/inconclusive dependent-level t
result does not establish an adjusting level relation. Finite-sample
non-rejection is not proof that a population coefficient is exactly
zero.

If \\\boldsymbol{\pi}\_x=0\\ but \\\pi_y\<0\\, the dependent variable
can be stationary by itself: joint F and dependent-level t tests may
both reject without a nontrivial cointegrating relation with the
regressors. The possibility of I(0) regressors does not remove the need
to assess the dependent variable and the contribution of regressor
levels. See McNown, Sam, and Goh (2018) for these distinct degeneracies
and an additional lagged-regressor-level test within a bootstrap ARDL
framework.

This package does not automatically diagnose degeneracy or implement
that additional calibrated level test. A partial F test of regressor
levels has a different null from `pssf()`; do not reuse the joint
PSS/Narayan critical values or ordinary OLS p-values as a validated
substitute. Assess integration/specification and use a justified testing
sequence before interpreting long-run ratios.
[`bootstrap`](https://karamelikli.github.io/kardl/reference/bootstrap.md)
supplies conditional multiplier-contrast intervals, not bootstrap
cointegration critical values or a remedy for an unidentified long-run
relation.

## Estimable fitted design

Bounds inference requires a full-rank fitted design without aliased
coefficients and positive residual degrees of freedom. All F/t entry
points, including long-run representations, reject unavailable designs
before computing statistics or reference decisions. Check sign-regime
variation and redundant controls and refit a substantively justified
specification; no columns are dropped or table k reduced automatically.
Passing this check does not establish adequate regime support, weak
identification, exogeneity, integration assumptions or test calibration.

## Partial-sum specifications

For asymmetric fits, notes report the table-index convention explicitly:
k counts included regressor-level columns, excluding the dependent level
and deterministic controls. A long-run positive/negative pair counts
twice; short-run-only asymmetry leaves a single regressor level. This is
a package lookup convention, not a specification-specific calibration
result. Partial sums have related increments and can have opposing
deterministic drifts, so table transcription agreement does not
establish nominal size for every NARDL specification. The joint level
restriction is not a separate cointegration test for each component. See
Shin, Yu, and Greenwood-Nimmo (2014),
[doi:10.1007/978-1-4899-8008-3_9](https://doi.org/10.1007/978-1-4899-8008-3_9)
, for the nonlinear framework; the package does not claim that this
expanded k rule is universally implied by that reference. Multiplier
bootstrap intervals do not calibrate bounds tests.

## Methodological basis

Pesaran, Shin, and Smith (2001), Tables CI(i)–CI(v), supply the
asymptotic F reference values for the five deterministic cases. Narayan
(2005), Appendix pp. 1987–1990, supplies the implemented finite-sample
case II–V values. These references support the specified bounds
framework, not an unconditional cointegration conclusion for every
fitted regression. The automatic lookup and rounding rules above are
implementation choices.

## References

Pesaran, M. H., Shin, Y., and Smith, R. J. (2001). Bounds testing
approaches to the analysis of level relationships. Journal of Applied
Econometrics, 16, 289–326.
[doi:10.1002/jae.616](https://doi.org/10.1002/jae.616) .

Narayan, P. K. (2005). The saving and investment nexus for China:
evidence from cointegration tests. Applied Economics, 37, 1979–1990.
[doi:10.1080/00036840500278103](https://doi.org/10.1080/00036840500278103)
.

McNown, R., Sam, C. Y., and Goh, S. K. (2018). Bootstrapping the
autoregressive distributed lag test for cointegration. Applied
Economics, 50(13), 1509–1521.
[doi:10.1080/00036846.2017.1366643](https://doi.org/10.1080/00036846.2017.1366643)
.

## See also

[`psst`](https://karamelikli.github.io/kardl/reference/psst.md),
[`narayan`](https://karamelikli.github.io/kardl/reference/narayan.md)

## Examples

``` r

# A counterexample: independent stationary y and a random-walk x.
# This is an illustration, not an implemented degeneracy test.
set.seed(20261021L)
degenerate_n <- 400L
degenerate_x <- cumsum(stats::rnorm(degenerate_n))
degenerate_y <- as.numeric(stats::arima.sim(list(ar = 0.4),
  n =
    degenerate_n
))
degenerate_data <- ts(cbind(y = degenerate_y, x = degenerate_x))
degenerate_fit <- kardl(y ~ x, degenerate_data, mode = c(1, 0))
degenerate_F <- pssf(degenerate_fit,
  case = 3, signif_level = .05,
  critical_values = "pss"
)
degenerate_t <- psst(degenerate_fit, case = 3, signif_level = .05)
c(F = unname(degenerate_F$statistic), t = unname(degenerate_t$statistic))
#>         F         t 
#> 47.102828 -9.698996 

# Both restrictions reject here, although y has no population x-level effect.
# Read the Degenerate level relationships section before interpreting them.


kardl_model <- kardl(
  DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
    deterministic(law) + trend,
  Seatbelts,
  mode = c(1, 2, 3, 0)
)
my_pssF <- pssf(kardl_model, case = "auto", signif_level = "auto")
# Getting the results of the test.
my_pssF
#> 
#>  Bounds F-statistic with PSS (2001) asymptotic critical values
#> 
#> data:  kardl_model
#> F = 39.508
#> alternative hypothesis: At least one coefficient in the joint level restriction is nonzero
#> 
# Getting details of the test.
my_summary <- summary(my_pssF)
my_summary
#> KARDL Bounds Test Summary
#> 
#> Bounds F-statistic with PSS (2001) asymptotic critical values
#> 
#> F statistic = 39.50806
#> 
#> Critical Values (I(0) & I(1) Bounds):
#>         L    U
#> 10%  3.47 4.45
#> 5%   4.01 5.07
#> 2.5% 4.52 5.62
#> 1%   5.17 6.36
#> 
#> Decision:
#>   Reject H0: the tested restriction is rejected; a cointegration conclusion requires the remaining testing sequence and assumptions. (1% level)
#> 
#> Comparison:
#>   Above the I(1) bound rejects the joint level restriction; below I(0) does not reject it. Bounds and boundary equality are inconclusive.
#> 
#> Hypotheses:
#>   H0: Coef(L1.DriversKilled) = Coef(L1.PetrolPrice_POS) = Coef(L1.PetrolPrice_NEG) = Coef(L1.drivers) = 0
#>   H1: Not all of Coef(L1.DriversKilled), Coef(L1.PetrolPrice_POS), Coef(L1.PetrolPrice_NEG), Coef(L1.drivers) are zero.
#> 
#> Model Details:
#>   Number of regressors (k): 3
#>   Case: V
#>   Effective observations: 187
#>   Critical-value source: pss
#> 
#> Notes:
#>   Automatic deterministic case 5 uses the fitted intercept/generated-trend convention; it does not select restricted deterministic hypotheses or verify their economic suitability.
#>   Partial-sum specification: table k = 3 counts included regressor-level columns (excluding y and deterministic controls); a long-run positive/negative pair counts twice, short-run-only asymmetry does not. This is the package's lookup convention, not specification-specific PSS/Narayan calibration. The joint level test does not test separate cointegrating relationships for the components.
#>   Automatic selection uses PSS asymptotic critical values because the fitted specification is outside the implemented Narayan table's coverage.

# Getting the critical values of the test.
kardl_extract(my_summary, what = "critical_values")
#>          L    U
#> 0.10  3.47 4.45
#> 0.05  4.01 5.07
#> 0.025 4.52 5.62
#> 0.01  5.17 6.36

# Using magrittr :

library(magrittr)
Seatbelts %>%
  kardl(
    DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
      deterministic(law) + trend,
    mode = c(1, 2, 3, 0), data = .
  ) %>%
  pssf()
#> 
#>  Bounds F-statistic with PSS (2001) asymptotic critical values
#> 
#> data:  .
#> F = 39.508
#> alternative hypothesis: At least one coefficient in the joint level restriction is nonzero
#> 

# Getting details of the test results using magrittr:
Seatbelts %>%
  kardl(
    DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
      deterministic(law) + trend,
    mode = c(1, 2, 3, 0), data = .
  ) %>%
  pssf() %>%
  summary()
#> KARDL Bounds Test Summary
#> 
#> Bounds F-statistic with PSS (2001) asymptotic critical values
#> 
#> F statistic = 39.50806
#> 
#> Critical Values (I(0) & I(1) Bounds):
#>         L    U
#> 10%  3.47 4.45
#> 5%   4.01 5.07
#> 2.5% 4.52 5.62
#> 1%   5.17 6.36
#> 
#> Decision:
#>   Reject H0: the tested restriction is rejected; a cointegration conclusion requires the remaining testing sequence and assumptions. (1% level)
#> 
#> Comparison:
#>   Above the I(1) bound rejects the joint level restriction; below I(0) does not reject it. Bounds and boundary equality are inconclusive.
#> 
#> Hypotheses:
#>   H0: Coef(L1.DriversKilled) = Coef(L1.PetrolPrice_POS) = Coef(L1.PetrolPrice_NEG) = Coef(L1.drivers) = 0
#>   H1: Not all of Coef(L1.DriversKilled), Coef(L1.PetrolPrice_POS), Coef(L1.PetrolPrice_NEG), Coef(L1.drivers) are zero.
#> 
#> Model Details:
#>   Number of regressors (k): 3
#>   Case: V
#>   Effective observations: 187
#>   Critical-value source: pss
#> 
#> Notes:
#>   Automatic deterministic case 5 uses the fitted intercept/generated-trend convention; it does not select restricted deterministic hypotheses or verify their economic suitability.
#>   Partial-sum specification: table k = 3 counts included regressor-level columns (excluding y and deterministic controls); a long-run positive/negative pair counts twice, short-run-only asymmetry does not. This is the package's lookup convention, not specification-specific PSS/Narayan calibration. The joint level test does not test separate cointegrating relationships for the components.
#>   Automatic selection uses PSS asymptotic critical values because the fitted specification is outside the implemented Narayan table's coverage.
```
