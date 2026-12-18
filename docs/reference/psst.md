# Auxiliary PSS t-Bounds Statistic

Compute the signed t-statistic on the lagged dependent level in the
unrestricted conditional ECM. This is an auxiliary part of the bounds
testing sequence, not an independent test establishing cointegration.
The null sets that coefficient to zero; the alternative is negative.
Compare t in its negative tail: below the I(1) value rejects, above the
I(0) value does not reject, and the interval including either bound is
inconclusive. No absolute-value comparison is used.

## Usage

``` r
psst(kardl_model, case = "auto", signif_level = "auto", vcov = NULL, ...)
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

- vcov:

  Optional coefficient covariance matrix. Conventional PSS reference
  values are not automatically calibrated for an alternative covariance
  estimator; supplying one does not establish robust inference.

- ...:

  Additional arguments (currently unused).

## Value

A `kardl_test`/`htest` object with the signed statistic, coefficient
hypotheses, case, regressor count, and effective sample size.

## Details

PSS t-reference tables are asymptotic. Only compatible cases 1, 3, and 5
are supported. Explicit cases 2/4 are rejected, not relabelled as 3/5.
Incompatible fitted intercept/trend choices also raise an error. Do not
silently pair a restricted-case F result with a different-case t result.
Two-stage
[`ecm()`](https://karamelikli.github.io/kardl/reference/ecm.md) residual
fits are rejected because the reference distribution used here is not
validated for that estimator.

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

Pesaran, Shin, and Smith (2001), Tables CII(i), CII(iii), and CII(v),
provide the asymptotic t reference values for cases I, III, and V. The
coefficient and negative-tail comparison above specify what is tested.
These tables are not Narayan finite-sample t values and are not a
calibration for arbitrary covariance estimators or generated ECM
residuals.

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
levels has a different null from
[`pssf()`](https://karamelikli.github.io/kardl/reference/pssf.md); do
not reuse the joint PSS/Narayan critical values or ordinary OLS p-values
as a validated substitute. Assess integration/specification and use a
justified testing sequence before interpreting long-run ratios.
[`bootstrap`](https://karamelikli.github.io/kardl/reference/bootstrap.md)
supplies conditional multiplier-contrast intervals, not bootstrap
cointegration critical values or a remedy for an unidentified long-run
relation.

## References

Pesaran, M. H., Shin, Y., and Smith, R. J. (2001). Bounds testing
approaches to the analysis of level relationships. Journal of Applied
Econometrics, 16, 289–326.
[doi:10.1002/jae.616](https://doi.org/10.1002/jae.616) .

McNown, R., Sam, C. Y., and Goh, S. K. (2018). Bootstrapping the
autoregressive distributed lag test for cointegration. Applied
Economics, 50(13), 1509–1521.
[doi:10.1080/00036846.2017.1366643](https://doi.org/10.1080/00036846.2017.1366643)
.

## See also

[`pssf`](https://karamelikli.github.io/kardl/reference/pssf.md),
[`narayan`](https://karamelikli.github.io/kardl/reference/narayan.md)

## Examples

``` r
kardl_model<-kardl(
                   DriversKilled~PetrolPrice+drivers+asym(PetrolPrice)+
                         deterministic(law)+trend,
                   Seatbelts,
                   mode=c(1,2,3,0))
my_test<-psst(kardl_model)
# Getting the results of the test.
my_test
#> 
#>  PSS auxiliary t-bounds statistic on the lagged dependent level
#> 
#> data:  kardl_model
#> t = -12.553
#> alternative hypothesis: The lagged-dependent-level coefficient is negative
#> 
# Getting details of the test.
my_summary<-summary(my_test)
my_summary
#> KARDL Bounds Test Summary
#> 
#> PSS auxiliary t-bounds statistic on the lagged dependent level
#> 
#> t statistic = -12.55307
#> 
#> Critical Values (I(0) & I(1) Bounds):
#>          L     U
#> 10%  -3.13 -3.84
#> 5%   -3.41 -4.16
#> 2.5% -3.65 -4.42
#> 1%   -3.96 -4.73
#> 
#> Decision:
#>   Reject H0: the tested restriction is rejected; a cointegration conclusion requires the remaining testing sequence and assumptions. (1% level)
#> 
#> Comparison:
#>   Compare the signed t statistic in the negative rejection tail; do not use its absolute value.
#> 
#> Hypotheses:
#>   H0: Coef(L1.DriversKilled) = 0
#>   H1: Coef(L1.DriversKilled) < 0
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

# Getting the critical values of the test.
kardl_extract(my_summary, what = "critical_values")
#>           L     U
#> 0.10  -3.13 -3.84
#> 0.05  -3.41 -4.16
#> 0.025 -3.65 -4.42
#> 0.01  -3.96 -4.73

# Using a robust variance-covariance matrix for the test:
if (requireNamespace("sandwich", quietly = TRUE)) {
    vcov_matrix <- sandwich::vcovHC(kardl_model)
    my_test_robust <- psst(kardl_model,
                           case = "auto",
                           signif_level =0.01,
                           vcov = vcov_matrix)
  my_test_robust
}
#> 
#>  PSS auxiliary t-bounds statistic on the lagged dependent level
#> 
#> data:  kardl_model
#> t = -12.442
#> alternative hypothesis: The lagged-dependent-level coefficient is negative
#> 


# Using magrittr :

library(magrittr)
Seatbelts %>%
  kardl(
    DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
      deterministic(law) + trend,
    mode = c(1, 2, 3, 0), data = .
  ) %>%
  psst()
#> 
#>  PSS auxiliary t-bounds statistic on the lagged dependent level
#> 
#> data:  .
#> t = -12.553
#> alternative hypothesis: The lagged-dependent-level coefficient is negative
#> 

# Getting details of the test results using magrittr:
Seatbelts %>%
  kardl(
    DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
      deterministic(law) + trend,
    mode = c(1, 2, 3, 0), data = .
  ) %>%
  psst() %>%
  summary()
#> KARDL Bounds Test Summary
#> 
#> PSS auxiliary t-bounds statistic on the lagged dependent level
#> 
#> t statistic = -12.55307
#> 
#> Critical Values (I(0) & I(1) Bounds):
#>          L     U
#> 10%  -3.13 -3.84
#> 5%   -3.41 -4.16
#> 2.5% -3.65 -4.42
#> 1%   -3.96 -4.73
#> 
#> Decision:
#>   Reject H0: the tested restriction is rejected; a cointegration conclusion requires the remaining testing sequence and assumptions. (1% level)
#> 
#> Comparison:
#>   Compare the signed t statistic in the negative rejection tail; do not use its absolute value.
#> 
#> Hypotheses:
#>   H0: Coef(L1.DriversKilled) = 0
#>   H1: Coef(L1.DriversKilled) < 0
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
```
