# Introduction to kardl

## Introduction

`kardl` implements established single-equation ARDL/NARDL methods in R,
combining formula-based mixed asymmetry, lag selection, and structured
post-estimation results. The workflow below starts with a linear model,
introduces asymmetry, checks diagnostics and bounds restrictions,
assesses symmetry, and then interprets long-run and dynamic responses.

The illustration uses the built-in `Seatbelts` data for Great Britain.
The casualty measures overlap, so this is a software example rather than
a causal policy analysis. The package does not supply structural shock
identification or heteroskedasticity-robust bootstrap cointegration
testing.

## Key functions and arguments

`kardl(formula = NULL, data = NULL, maxlag = NULL, mode = NULL, criterion = NULL, different_asym_lag = NULL, batch = NULL, ...)`
uses formula-first syntax. An omitted or explicitly NULL argument
inherits its current
[`kardl_set()`](https://karamelikli.github.io/kardl/reference/kardl_set.md)
value; an explicit non-NULL argument overrides it. Formula and data have
no factory values and must be supplied directly or stored first. Use
[`kardl_get()`](https://karamelikli.github.io/kardl/reference/kardl_get.md)
to inspect settings and
[`kardl_reset()`](https://karamelikli.github.io/kardl/reference/kardl_reset.md)
to restore factory values. The main examples supply their modeling
choices explicitly and retain the monthly `ts` time index.

| Argument | Factory setting | Role |
|----|----|----|
| `formula` | NULL | Response, dynamic regressors, asymmetry, and deterministic controls. |
| `data` | NULL | Time-ordered observations containing the formula variables. |
| `maxlag` | `4L` | Search bound; a supplied numeric lag mode determines its own lag sizes. |
| `mode` | `"quick"` | Quick search, exhaustive `"grid"` / `"grid_custom"` search, or a numeric lag vector. |
| `criterion` | `"AIC"` | Built-in AIC, BIC, AICc, HQ, AdjR2, or a function of the fitted model. |
| `different_asym_lag` | TRUE | Allow positive and negative components to receive separately selected lags. |
| `batch` | `"1/1"` | For grid_custom, select a search partition `"m/n"`; this does not launch workers or combine their results automatically. |
| `...` | — | Further arguments passed to the underlying estimation routine. |

Both grid modes require `maxlag >= 2`: the current search ranges are 1
through `maxlag - 1` for lagged dependent differences and 0 through
`maxlag - 1` for regressor differences. These are conditional-ECM
difference lags, not levels-ARDL orders. Use a numeric mode vector for
explicit lag choices. Function-valued criteria use `quick` or
`grid_custom`; the tabulated `grid` mode supports built-in criteria
only.

Formula roles are specified with `asymmetric(x)` (both runs),
`lasymmetric(x)` (long run only), `sasymmetric(x)` (short run only), and
`deterministic(control)`. A bare `trend` generates the observation
index; it errors on a conflicting data column. Use
`deterministic(trend)` alone for a supplied fixed control, or rename a
supplied variable for dynamic use or use alongside a generated trend.
Dot notation excludes the reserved name `trend`. A supplied fixed
control does not activate the generated-trend flag for automatic
bounds-case selection.

| Workflow | Functions and interpretation |
|----|----|
| Estimate | `kardl(formula, data, ...)` returns classes `kardl_lm` and `lm`; inspect resolved choices through [`kardl_extract()`](https://karamelikli.github.io/kardl/reference/kardl_extract.md). |
| Diagnose and assess levels | [`lmtest::bgtest()`](https://rdrr.io/pkg/lmtest/man/bgtest.html), [`pssf()`](https://karamelikli.github.io/kardl/reference/pssf.md), auxiliary [`psst()`](https://karamelikli.github.io/kardl/reference/psst.md), and the [`narayan()`](https://karamelikli.github.io/kardl/reference/narayan.md) F wrapper; restrictions and reference values depend on the specification. |
| Assess symmetry | [`symmetrytest()`](https://karamelikli.github.io/kardl/reference/symmetrytest.md) evaluates the documented short- and long-run restrictions. |
| Interpret | [`kardl_longrun()`](https://karamelikli.github.io/kardl/reference/kardl_longrun.md) and [`mplier()`](https://karamelikli.github.io/kardl/reference/mplier.md) describe long-run and dynamic responses, subject to the fitted model and stability. |
| Quantify dynamic asymmetry | [`kardl::bootstrap()`](https://karamelikli.github.io/kardl/reference/bootstrap.md) computes conditional pointwise percentile intervals for the signed multiplier contrast. |
| Separate estimator | `kardl::ecm(formula, data, ...)` fits a two-stage ECM; the implemented PSS reference values and bootstrap intervals do not apply to its generated residual. |

Outputs are structured objects with class-specific methods and
documented accessors, rather than the legacy flat component names. The
complete component reference is
[`help("kardl_extract", package = "kardl")`](https://karamelikli.github.io/kardl/reference/kardl_extract.md).

## Installation

`kardl` in R can easily be installed from its CRAN repository:

``` r

install.packages("kardl")
library(kardl)
```

Alternatively, you can use the `devtools` package to load directly from
GitHub:

``` r

# Install required packages
install.packages(c(
  "stats", "msm", "lmtest", "nlWaldTest", "car", "strucchange",
  "utils", "ggplot2"
))
# Install kardl from GitHub
install.packages("devtools")
devtools::install_github("karamelikli/kardl")
```

Load the package and reset inherited settings before this standalone
example:

``` r

library(kardl)
kardl_reset()
```

## Modeling features

Use mixed symmetric/asymmetric regressors, partial asymmetry, and
separately selected positive/negative lag orders where requested. The
shared F-bounds workflow offers PSS/Narayan critical-value selection
with reported coverage and fallback; other software, including
`dynamac`, also supplies finite-sample critical values.
Dynamic-asymmetry intervals are conditional and pointwise. These are
software features, without a claim to a new estimator or general
superiority over other implementations. Search partitioning requires
external orchestration to run concurrently.

## Worked example

### Step 1: Data and variable roles

`Seatbelts` contains monthly observations from January 1969 to December
1984. `DriversKilled` counts car drivers killed; `drivers` counts
drivers killed or seriously injured and overlaps with the response.
`PetrolPrice` is used in the dataset’s native units. `law` indicates the
seat-belt law period. The generated trend is a separate deterministic
term. We keep the original `ts` object; the example does not convert it
to a data frame.

``` r

data("Seatbelts", package = "datasets")
c(
  start_year = start(Seatbelts)[1], end_year = end(Seatbelts)[1],
  frequency = frequency(Seatbelts), observations = nrow(Seatbelts)
)
```

    ##   start_year     end_year    frequency observations 
    ##         1969         1984           12          192

### Step 2: Linear ARDL before asymmetry

First fit a linear specification with a supplied lag vector. The entries
refer to lagged differences under the package’s convention; the
conditional ECM retains the lagged levels. This introduces the basic
interface before decomposing regressors into positive and negative
components.

``` r

linear_formula <- DriversKilled ~ PetrolPrice + drivers +
  deterministic(law) + trend
linear_model <- kardl(linear_formula, Seatbelts,
  mode = c(1, 1, 1),
  criterion = "AIC", different_asym_lag = TRUE
)
kardl_extract(linear_model, "opt_lag")
```

    ## DriversKilled   PetrolPrice       drivers 
    ##             1             1             1

### Step 3: Specify and estimate the asymmetric model

`asymmetric(PetrolPrice + drivers)` requests both short- and long-run
asymmetry for these regressors. The law indicator and trend stay
deterministic. The main fitted model uses the paper’s formula, AIC, and
grid_custom search; subsequent diagnostics, restrictions, and
interpretations use this same fit. Alternative lag modes and symbolic
aliases appear after the main workflow.

``` r

my_formula <- DriversKilled ~ asymmetric(PetrolPrice + drivers) +
  deterministic(law) + trend
```

``` r

kardl_model <- kardl(my_formula, Seatbelts,
  maxlag = 4,
  mode = "grid_custom", criterion = "AIC", different_asym_lag = TRUE
)
kardl_model
```

    ## Optimal lags for each variable ( AIC ):
    ## 
    ## DriversKilled: 1, PetrolPrice_POS: 0, PetrolPrice_NEG: 0, drivers_POS: 2, drivers_NEG: 0 
    ## 
    ## 
    ## Call:
    ## kardl(formula = my_formula, data = Seatbelts, maxlag = 4, mode = "grid_custom", 
    ##     criterion = "AIC", different_asym_lag = TRUE)
    ## 
    ## Coefficients:
    ##          (Intercept)      L1.DriversKilled    L1.PetrolPrice_POS  
    ##            123.16543              -1.02076             -64.65463  
    ##   L1.PetrolPrice_NEG        L1.drivers_POS        L1.drivers_NEG  
    ##            -67.68843               0.07313               0.07991  
    ##   L1.d.DriversKilled  L0.d.PetrolPrice_POS  L0.d.PetrolPrice_NEG  
    ##              0.07062            -314.39843             805.57820  
    ##     L0.d.drivers_POS      L1.d.drivers_POS      L2.d.drivers_POS  
    ##              0.07503               0.01619              -0.01497  
    ##     L0.d.drivers_NEG                   law                 trend  
    ##              0.07760              -0.99053               0.63124

The summary gives coefficient estimates and their conventional
regression standard errors, while dedicated accessors expose the fitted
specification.

``` r

# Display model summary
summary(kardl_model)
```

    ## 
    ## Call:
    ## kardl(formula = my_formula, data = Seatbelts, maxlag = 4, mode = "grid_custom", 
    ##     criterion = "AIC", different_asym_lag = TRUE)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -26.659  -7.490  -1.079   8.330  33.695 
    ## 
    ## Coefficients:
    ##                        Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)           1.232e+02  1.330e+01   9.264  < 2e-16 ***
    ## L1.DriversKilled     -1.021e+00  9.746e-02 -10.474  < 2e-16 ***
    ## L1.PetrolPrice_POS   -6.465e+01  1.059e+02  -0.610    0.542    
    ## L1.PetrolPrice_NEG   -6.769e+01  1.632e+02  -0.415    0.679    
    ## L1.drivers_POS        7.313e-02  1.182e-02   6.186 4.33e-09 ***
    ## L1.drivers_NEG        7.991e-02  9.878e-03   8.090 1.01e-13 ***
    ## L1.d.DriversKilled    7.062e-02  5.662e-02   1.247    0.214    
    ## L0.d.PetrolPrice_POS -3.144e+02  3.325e+02  -0.946    0.346    
    ## L0.d.PetrolPrice_NEG  8.056e+02  9.111e+02   0.884    0.378    
    ## L0.d.drivers_POS      7.503e-02  8.591e-03   8.734 2.04e-15 ***
    ## L1.d.drivers_POS      1.619e-02  1.188e-02   1.363    0.175    
    ## L2.d.drivers_POS     -1.497e-02  9.356e-03  -1.600    0.112    
    ## L0.d.drivers_NEG      7.760e-02  7.517e-03  10.323  < 2e-16 ***
    ## law                  -9.905e-01  4.804e+00  -0.206    0.837    
    ## trend                 6.312e-01  5.519e-01   1.144    0.254    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 11.23 on 173 degrees of freedom
    ##   (4 observations deleted due to missingness)
    ## Multiple R-squared:  0.7593, Adjusted R-squared:  0.7398 
    ## F-statistic: 38.98 on 14 and 173 DF,  p-value: < 2.2e-16

### Step 4: Diagnostics and bounds assessment

The monthly diagnostic checks residual serial correlation through lag
12. A non-rejection is not proof that all assumptions hold. Bounds
rejection is conditional on deterministic-case, integration-order, and
conditioning assumptions; exclude I(2) variables and consider possible
degenerate cases. The generated trend leads the automatic selection to
case V. The current effective sample exceeds 80, so the Narayan entry
reports an asymptotic fallback; it is the same F-statistic rather than
independent evidence.

``` r

serial_diagnostic <- lmtest::bgtest(kardl_model, order = 12)
serial_diagnostic
```

    ## 
    ##  Breusch-Godfrey test for serial correlation of order up to 12
    ## 
    ## data:  kardl_model
    ## LM test = 15.983, df = 12, p-value = 0.192

Use the joint F-bounds statistic with
[`pssf()`](https://karamelikli.github.io/kardl/reference/pssf.md), then
the auxiliary signed t statistic with
[`psst()`](https://karamelikli.github.io/kardl/reference/psst.md) as
part of the testing sequence.
[`narayan()`](https://karamelikli.github.io/kardl/reference/narayan.md)
is a compatibility entry point for the same F-statistic with
finite-sample critical values when covered; it is not a third
independent test.

All bounds routes require a full-rank fitted design without aliased
coefficients and positive residual degrees of freedom. One-sided partial
sums or duplicate controls can prevent separate coefficient estimation;
refit a justified specification. The package does not drop columns or
lower `k` automatically. Sparse but full-rank designs still need
substantive support and calibration checks; passing this preflight does
not validate bounds inference.

#### PSS F Bound Test

The [`pssf()`](https://karamelikli.github.io/kardl/reference/pssf.md)
function computes the joint-level F-statistic. Set
`critical_values = "auto"` (default), `"pss"`, or `"narayan"`. Automatic
selection uses the fitted observation count and the implemented table
coverage; the result reports the chosen source. Rejection is not an
unconditional assertion of cointegration.

``` r

test_result <- kardl_model |> pssf(case = "auto", signif_level = "0.05")
test_result
```

    ## 
    ##  Bounds F-statistic with PSS (2001) asymptotic critical values
    ## 
    ## data:  kardl_model
    ## F = 22.682
    ## alternative hypothesis: At least one coefficient in the joint level restriction is nonzero

Summary of the PSS F Bound test provides detailed information about the
test statistic, critical values, hypotheses, and decision regarding
cointegration.

``` r

summary(test_result)
```

    ## KARDL Bounds Test Summary
    ## 
    ## Bounds F-statistic with PSS (2001) asymptotic critical values
    ## 
    ## F statistic = 22.68227
    ## 
    ## Critical Values (I(0) & I(1) Bounds):
    ##         L    U
    ## 10%  3.03 4.06
    ## 5%   3.47 4.57
    ## 2.5% 3.89 5.07
    ## 1%   4.40 5.72
    ## 
    ## Decision:
    ##   Reject H0: the tested restriction is rejected; a cointegration conclusion requires the remaining testing sequence and assumptions. (5% level)
    ## 
    ## Comparison:
    ##   Above the I(1) bound rejects the joint level restriction; below I(0) does not reject it. Bounds and boundary equality are inconclusive.
    ## 
    ## Hypotheses:
    ##   H0: Coef(L1.DriversKilled) = Coef(L1.PetrolPrice_POS) = Coef(L1.PetrolPrice_NEG) = Coef(L1.drivers_POS) = Coef(L1.drivers_NEG) = 0
    ##   H1: Not all of Coef(L1.DriversKilled), Coef(L1.PetrolPrice_POS), Coef(L1.PetrolPrice_NEG), Coef(L1.drivers_POS), Coef(L1.drivers_NEG) are zero.
    ## 
    ## Model Details:
    ##   Number of regressors (k): 4
    ##   Case: V
    ##   Effective observations: 188
    ##   Critical-value source: pss
    ## 
    ## Notes:
    ##   Automatic deterministic case 5 uses the fitted intercept/generated-trend convention; it does not select restricted deterministic hypotheses or verify their economic suitability.
    ##   Partial-sum specification: table k = 4 counts included regressor-level columns (excluding y and deterministic controls); a long-run positive/negative pair counts twice, short-run-only asymmetry does not. This is the package's lookup convention, not specification-specific PSS/Narayan calibration. The joint level test does not test separate cointegrating relationships for the components.
    ##   Automatic selection uses PSS asymptotic critical values because the fitted specification is outside the implemented Narayan table's coverage.

#### Deterministic cases and explicit choices

Choose the deterministic hypothesis before interpreting bounds evidence.
Compatible explicit choices are retained; an incompatible case raises an
error rather than changing the tested null.

| Case | Required fitted terms | Joint F null | PSS t bounds here |
|----|----|----|----|
| I | No intercept or generated trend | Lagged levels | Supported |
| II | Intercept, no generated trend | Lagged levels and intercept | Not implemented |
| III | Intercept, no generated trend | Lagged levels | Supported |
| IV | Intercept and linear trend | Lagged levels and trend | Not implemented |
| V | Intercept and linear trend | Lagged levels | Supported |

`case = "auto"` uses the conventional I/III/V mapping from fitted
intercept and generated-trend terms. It does not select restricted
hypotheses or establish their economic suitability. The paper’s model
includes both intercept and generated trend, so its automatic case
remains V.

A supplied `deterministic(trend)` requires an explicit case: the name
could refer to an arbitrary fixed control. To use case IV/V, its fitted
coefficient must be named `trend`, and you must ensure the column is a
linear time trend. A generated trend without an intercept is outside the
implemented PSS cases. Explicit t-case II/IV requests are rejected
rather than mapped to III/V; do not silently combine F and t results for
different cases.

#### PSS t Bound Test

The [`psst()`](https://karamelikli.github.io/kardl/reference/psst.md)
function reports the nonstandard signed t statistic on the lagged
dependent level; it is not an ordinary t significance test.

``` r

test_result <- kardl_model |> psst(case = "auto", signif_level = "0.05")
test_result
```

    ## 
    ##  PSS auxiliary t-bounds statistic on the lagged dependent level
    ## 
    ## data:  kardl_model
    ## t = -10.474
    ## alternative hypothesis: The lagged-dependent-level coefficient is negative

The t summary reports the signed negative-tail statistic and coefficient
restriction. It is auxiliary to the F-bounds sequence and cannot
independently establish cointegration.

``` r

summary(test_result)
```

    ## KARDL Bounds Test Summary
    ## 
    ## PSS auxiliary t-bounds statistic on the lagged dependent level
    ## 
    ## t statistic = -10.47404
    ## 
    ## Critical Values (I(0) & I(1) Bounds):
    ##          L     U
    ## 10%  -3.13 -4.04
    ## 5%   -3.41 -4.36
    ## 2.5% -3.65 -4.62
    ## 1%   -3.96 -4.96
    ## 
    ## Decision:
    ##   Reject H0: the tested restriction is rejected; a cointegration conclusion requires the remaining testing sequence and assumptions. (5% level)
    ## 
    ## Comparison:
    ##   Compare the signed t statistic in the negative rejection tail; do not use its absolute value.
    ## 
    ## Hypotheses:
    ##   H0: Coef(L1.DriversKilled) = 0
    ##   H1: Coef(L1.DriversKilled) < 0
    ## 
    ## Model Details:
    ##   Number of regressors (k): 4
    ##   Case: V
    ##   Effective observations: 188
    ##   Critical-value source: pss
    ## 
    ## Notes:
    ##   Automatic deterministic case 5 uses the fitted intercept/generated-trend convention; it does not select restricted deterministic hypotheses or verify their economic suitability.
    ##   Partial-sum specification: table k = 4 counts included regressor-level columns (excluding y and deterministic controls); a long-run positive/negative pair counts twice, short-run-only asymmetry does not. This is the package's lookup convention, not specification-specific PSS/Narayan calibration. The joint level test does not test separate cointegrating relationships for the components.

#### Narayan finite-sample critical values

The
[`narayan()`](https://karamelikli.github.io/kardl/reference/narayan.md)
function uses the same joint-level F-statistic as
[`pssf()`](https://karamelikli.github.io/kardl/reference/pssf.md). It
requests Narayan (2005) finite-sample critical values and reports a
fallback to PSS asymptotic values if the effective sample or regressor
count is outside the implemented table. This table lookup does not
guarantee exact finite-sample calibration for every fitted lag
specification.

For partial-sum fits, bounds output now states that table `k` counts
included regressor-level columns: a long-run positive/negative pair
contributes two; short-run-only asymmetry retains one level. This is a
package lookup convention, not a proof of nominal NARDL test size.
Related partial-sum increments and their opposing drifts make the
deterministic specification relevant. The joint test does not establish
separate componentwise cointegrating relationships, and multiplier
bootstrap intervals do not calibrate it. A limited null simulation in
the revision materials finds specification-dependent rejection rates; no
universally valid k adjustment or automatic recalibration is claimed.

``` r

test_result <- kardl_model |> narayan(case = "auto", signif_level = "0.05")
test_result
```

    ## 
    ##  Bounds F-statistic with PSS (2001) asymptotic critical values
    ## 
    ## data:  kardl_model
    ## F = 22.682
    ## alternative hypothesis: At least one coefficient in the joint level restriction is nonzero

The summary reports the effective sample, selected critical-value
source, tabulated sample size when applicable, tested coefficient
restrictions, and conditional decision.

``` r

summary(test_result)
```

    ## KARDL Bounds Test Summary
    ## 
    ## Bounds F-statistic with PSS (2001) asymptotic critical values
    ## 
    ## F statistic = 22.68227
    ## 
    ## Critical Values (I(0) & I(1) Bounds):
    ##         L    U
    ## 10%  3.03 4.06
    ## 5%   3.47 4.57
    ## 2.5% 3.89 5.07
    ## 1%   4.40 5.72
    ## 
    ## Decision:
    ##   Reject H0: the tested restriction is rejected; a cointegration conclusion requires the remaining testing sequence and assumptions. (5% level)
    ## 
    ## Comparison:
    ##   Above the I(1) bound rejects the joint level restriction; below I(0) does not reject it. Bounds and boundary equality are inconclusive.
    ## 
    ## Hypotheses:
    ##   H0: Coef(L1.DriversKilled) = Coef(L1.PetrolPrice_POS) = Coef(L1.PetrolPrice_NEG) = Coef(L1.drivers_POS) = Coef(L1.drivers_NEG) = 0
    ##   H1: Not all of Coef(L1.DriversKilled), Coef(L1.PetrolPrice_POS), Coef(L1.PetrolPrice_NEG), Coef(L1.drivers_POS), Coef(L1.drivers_NEG) are zero.
    ## 
    ## Model Details:
    ##   Number of regressors (k): 4
    ##   Case: V
    ##   Effective observations: 188
    ##   Critical-value source: pss
    ## 
    ## Notes:
    ##   Automatic deterministic case 5 uses the fitted intercept/generated-trend convention; it does not select restricted deterministic hypotheses or verify their economic suitability.
    ##   Partial-sum specification: table k = 4 counts included regressor-level columns (excluding y and deterministic controls); a long-run positive/negative pair counts twice, short-run-only asymmetry does not. This is the package's lookup convention, not specification-specific PSS/Narayan calibration. The joint level test does not test separate cointegrating relationships for the components.
    ##   Narayan critical values are unavailable for this fitted sample/regressor count; using PSS asymptotic critical values without truncating n or k.

#### Degenerate level relationships: interpret the sequence

In an ECM with level terms `pi_y * y[t-1] + pi_x' * x[t-1]`, the joint F
restriction sets both parts to zero (and includes any restricted
deterministic term). Rejecting it does not show which part accounts for
the rejection.

| Population configuration or observed warning pattern | Interpretation and next step |
|----|----|
| `pi_y = 0`; or joint F rejects while the dependent-level t result is non-rejecting/inconclusive | Long-run normalization is undefined at zero adjustment. Do not infer an adjusting equilibrium from the F result alone; sampling uncertainty prevents diagnosing an exact zero from non-rejection. |
| All `pi_x = 0` but `pi_y < 0` | A stationary dependent variable can drive both F and t rejections. This does not give a nontrivial regressor-level relation. Assess the dependent variable’s integration behavior and whether regressor levels contribute. |
| Both tests reject under supported cases | Continue checking assumptions and degeneracy; this pattern alone does not rule out the preceding configuration. |

[McNown, Sam, and Goh
(2018)](https://doi.org/10.1080/00036846.2017.1366643) discuss both
configurations and an extra regressor-level test in a bootstrap ARDL
framework. That additional statistic has its own null and calibration:
do not give it the joint PSS/Narayan critical values or treat ordinary
OLS partial-F p-values as a validated replacement. `kardl` does not
implement that calibrated test or classify degeneracy automatically. Its
[`bootstrap()`](https://karamelikli.github.io/kardl/reference/bootstrap.md)
intervals concern multiplier contrasts, not cointegration-test
statistics. The mixed-I(0)/I(1) regressor setting is not permission to
ignore the dependent variable’s integration behavior. See the advanced
counterexample below.

### Step 5: Assess symmetry before interpreting paths

The
[`symmetrytest()`](https://karamelikli.github.io/kardl/reference/symmetrytest.md)
function assesses short- and long-run symmetry restrictions on the
fitted asymmetric model. Failure to reject symmetry does not establish
equal responses or justify interpreting a visual difference as
significant.

The long-run symmetry test uses the difference between the normalized
positive and negative slopes. When the adjustment coefficient is
nonzero, its null is algebraically equivalent to equality of the
corresponding level coefficients, but the nonlinear Wald statistic can
differ in finite samples. A near-zero adjustment coefficient makes the
normalization unreliable. The short-run test compares cumulative
coefficients; the positive and negative branches may include different
lag orders when `different_asym_lag = TRUE`. It does not test equality
at every lag, and the reported reference probabilities do not account
for lag selection on the same sample. See
[`help("symmetrytest", package = "kardl")`](https://karamelikli.github.io/kardl/reference/symmetrytest.md)
for the restrictions.

``` r

ast <- symmetrytest(kardl_model)
ast
```

    ## kardl Symmetry Test 
    ## 
    ## Long-run:
    ##             Df Sum of Sq Mean Sq F value Pr(>F)
    ## PetrolPrice  1     0.048   0.048  0.0004 0.9845
    ## drivers      1   194.919 194.919  1.5459 0.2154
    ## 
    ## Short-run:
    ##             Df Sum of Sq Mean Sq F value Pr(>F)
    ## PetrolPrice  1   136.881 136.881  1.0856 0.2989
    ## drivers      1     0.482   0.482  0.0038 0.9508

Summary of the symmetry test provides detailed results for both long-run
and short-run asymmetry tests, including F-values, p-values, hypotheses,
and test decisions.

``` r

# Summary of symmetry test
summary(ast)
```

    ## Symmetry Test Summary
    ## 
    ## Long-run:
    ##             Df Sum of Sq Mean Sq F value Pr(>F)
    ## PetrolPrice  1     0.048   0.048  0.0004 0.9845
    ## drivers      1   194.919 194.919  1.5459 0.2154
    ## 
    ## Hypotheses:
    ## 
    ##   PetrolPrice
    ##    H0: - Coef(L1.PetrolPrice_POS)/Coef(L1.DriversKilled) = - Coef(L1.PetrolPrice_NEG)/Coef(L1.DriversKilled)
    ##    H1: The positive and negative long-run multipliers differ.
    ##    Decision: Fail to Reject H0 at 5% level. Indicating long-run symmetry for variable PetrolPrice.
    ## 
    ##   drivers
    ##    H0: - Coef(L1.drivers_POS)/Coef(L1.DriversKilled) = - Coef(L1.drivers_NEG)/Coef(L1.DriversKilled)
    ##    H1: The positive and negative long-run multipliers differ.
    ##    Decision: Fail to Reject H0 at 5% level. Indicating long-run symmetry for variable drivers.
    ## 
    ## 
    ## Short-run:
    ##             Df Sum of Sq Mean Sq F value Pr(>F)
    ## PetrolPrice  1   136.881 136.881  1.0856 0.2989
    ## drivers      1     0.482   0.482  0.0038 0.9508
    ## 
    ## Hypotheses:
    ## 
    ##   PetrolPrice
    ##    H0: Coef(L0.d.PetrolPrice_POS) = Coef(L0.d.PetrolPrice_NEG)
    ##    H1: Coef(L0.d.PetrolPrice_POS) ≠ Coef(L0.d.PetrolPrice_NEG)
    ##    Decision: Fail to Reject H0 at 5% level. Indicating short-run symmetry for variable PetrolPrice.
    ## 
    ##   drivers
    ##    H0: Coef(L0.d.drivers_POS) + Coef(L1.d.drivers_POS) + Coef(L2.d.drivers_POS) = Coef(L0.d.drivers_NEG)
    ##    H1: Coef(L0.d.drivers_POS) + Coef(L1.d.drivers_POS) + Coef(L2.d.drivers_POS) ≠ Coef(L0.d.drivers_NEG)
    ##    Decision: Fail to Reject H0 at 5% level. Indicating short-run symmetry for variable drivers.

### Step 6: Interpret long-run multipliers

For this unrestricted fit,
[`kardl_longrun()`](https://karamelikli.github.io/kardl/reference/kardl_longrun.md)
normalizes the regressor level coefficients by the negative
dependent-level coefficient. Interpret the ratios subject to the
bounds/diagnostic assessment and stability, not as structurally
identified effects. Variables remain in levels, so the estimates are
changes in counts per native regressor unit rather than elasticities.

[`kardl_longrun()`](https://karamelikli.github.io/kardl/reference/kardl_longrun.md)
warns that residuals of its constructed long-run representation are not
centered and are unsuitable for residual diagnostics. This warning is
shown below. Keep those diagnostics on the original `kardl_model`, as in
Step 4; the warning does not describe the original conditional ECM’s
regression residuals.

``` r

# Long-run coefficients
my_long <- kardl_longrun(kardl_model)
```

    ## Warning: Coefficients, standard errors, t-statistics and p-values are reliably estimated.
    ## Fitted values and residuals are NOT centered (E(u) ≠ 0 by design) → diagnostic plots and residual-based tests are invalid.

``` r

my_long
```

    ## 
    ## Call:
    ## kardl_longrun.kardl_lm(kardl_model = kardl_model)
    ## 
    ## Coefficients:
    ## L1.PetrolPrice_POS  L1.PetrolPrice_NEG      L1.drivers_POS      L1.drivers_NEG  
    ##          -63.33959           -66.31168             0.07164             0.07829

The [`summary()`](https://rdrr.io/r/base/summary.html) function provides
detailed information about the long-run coefficients, including standard
errors, t-values, and significance levels.

``` r

# Summary of long-run coefficients
summary(my_long)
```

    ## Call:
    ##  kardl_longrun.kardl_lm(kardl_model = kardl_model) 
    ## 
    ## 
    ## Estimation type:
    ## Long-run multipliers 
    ## 
    ## Coefficients:
    ##                       Estimate  Std. Error t value  Pr(>|t|)    
    ## L1.PetrolPrice_POS -63.3395889 104.0461986 -0.6088    0.5435    
    ## L1.PetrolPrice_NEG -66.3116819 159.6768623 -0.4153    0.6784    
    ## L1.drivers_POS       0.0716429   0.0084088  8.5200 7.567e-15 ***
    ## L1.drivers_NEG       0.0782888   0.0058072 13.4813 < 2.2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

### Step 7: Dynamic Multipliers

The
[`mplier()`](https://karamelikli.github.io/kardl/reference/mplier.md)
function calculates dynamic multipliers for the model, showing how
changes in independent variables affect the dependent variable over
time.

``` r

multipliers <- kardl_model |> mplier(horizon = 12)
# View multipliers of the model
head(kardl_extract(multipliers, "multipliers"))
```

    ##      h PetrolPrice_POS PetrolPrice_NEG PetrolPrice_dif drivers_POS drivers_NEG
    ## [1,] 0      -314.39843      -805.57820    -1119.976624  0.07503204 -0.07759971
    ## [2,] 1       -80.32972        27.52437      -52.805349  0.09306206 -0.08378314
    ## [3,] 2       -46.45711       125.94996       79.492845  0.05750561 -0.07861140
    ## [4,] 3       -61.29804        72.02422       10.726175  0.06942547 -0.07791688
    ## [5,] 4       -64.43003        62.38489       -2.045138  0.07253073 -0.07824748
    ## [6,] 5       -63.53813        65.71249        2.174360  0.07184378 -0.07831301
    ##       drivers_dif
    ## [1,] -0.002567668
    ## [2,]  0.009278924
    ## [3,] -0.021105788
    ## [4,] -0.008491411
    ## [5,] -0.005716748
    ## [6,] -0.006469227

``` r

# Inspect dependent persistence coefficients
kardl_extract(multipliers, "omega")
```

    ## [1]  0.04985742 -0.07061914

``` r

# Inspect distributed-lag polynomial coefficients
head(kardl_extract(multipliers, "lambda"))
```

    ##      PetrolPrice_POS PetrolPrice_NEG drivers_POS drivers_NEG
    ## [1,]       -314.3984        805.5782  0.07503204 0.077599708
    ## [2,]        249.7438       -873.2666  0.01428912 0.002314508
    ## [3,]          0.0000          0.0000 -0.03115668 0.000000000
    ## [4,]          0.0000          0.0000  0.01496588 0.000000000
    ## [5,]          0.0000          0.0000  0.00000000 0.000000000
    ## [6,]          0.0000          0.0000  0.00000000 0.000000000

The `horizon` is the last response period: `horizon = 12` returns
periods 0 through 12, a first-year window for these monthly data. The
default of 80 observation periods is retained for compatibility and does
not guarantee convergence. Persistent dynamics can require longer
windows even with a single autoregressive lag. Choose a horizon for the
frequency and question; when studying convergence, extend it and compare
paths with their long-run limits. A longer window does not make unstable
dynamics converge.

Use one variable per
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) call: the
method displays only the first selected variable. Separate calls below
show both regressors’ response paths.

``` r

plot(multipliers, variables = "PetrolPrice")
```

![](intro_files/figure-html/plot-multipliers-1.png)

``` r

plot(multipliers, variables = "drivers")
```

![](intro_files/figure-html/plot-multipliers-2.png)

For additional regressors, make a separate call for each desired
variable. Passing several names or `variables = "all"` does not display
all plots with the current method.

### Step 8: Pointwise uncertainty for dynamic asymmetry

Bootstrap confidence intervals for dynamic multipliers can be calculated
using
[`kardl::bootstrap()`](https://karamelikli.github.io/kardl/reference/bootstrap.md).
The namespace prefix selects this package’s implementation even when
another package exposes the same function name.

``` r

bootstrap_results <- kardl_model |>
  kardl::bootstrap(horizon = 12, replications = 1000L, seed = 123L)
# View bootstrap summary
summary(bootstrap_results)
```

    ## Summary of Dynamic Multipliers
    ## Horizon: 12 
    ## 
    ##        h      PetrolPrice_POS   PetrolPrice_NEG     PetrolPrice_dif    
    ##  Min.   : 0   Min.   :-314.40   Min.   :-805.5782   Min.   :-1119.977  
    ##  1st Qu.: 3   1st Qu.: -63.54   1st Qu.:  65.7125   1st Qu.:    2.174  
    ##  Median : 6   Median : -63.34   Median :  66.3116   Median :    2.972  
    ##  Mean   : 6   Mean   : -82.60   Mean   :   0.9603   Mean   :  -81.636  
    ##  3rd Qu.: 9   3rd Qu.: -63.32   3rd Qu.:  66.3663   3rd Qu.:    3.044  
    ##  Max.   :12   Max.   : -46.46   Max.   : 125.9500   Max.   :   79.493  
    ##   drivers_POS       drivers_NEG        drivers_dif        PetrolPrice_CI_upper
    ##  Min.   :0.05751   Min.   :-0.08378   Min.   :-0.021106   Min.   :285.7       
    ##  1st Qu.:0.07163   1st Qu.:-0.07829   1st Qu.:-0.006661   1st Qu.:290.4       
    ##  Median :0.07164   Median :-0.07829   Median :-0.006646   Median :290.5       
    ##  Mean   :0.07237   Mean   :-0.07865   Mean   :-0.006282   Mean   :356.3       
    ##  3rd Qu.:0.07184   3rd Qu.:-0.07829   3rd Qu.:-0.006469   3rd Qu.:293.3       
    ##  Max.   :0.09306   Max.   :-0.07760   Max.   : 0.009279   Max.   :889.1       
    ##  PetrolPrice_CI_lower drivers_CI_upper    drivers_CI_lower  
    ##  Min.   :-3090.2      Min.   :-0.002063   Min.   :-0.03879  
    ##  1st Qu.: -282.8      1st Qu.: 0.003805   1st Qu.:-0.01614  
    ##  Median : -282.4      Median : 0.003805   Median :-0.01608  
    ##  Mean   : -503.7      Mean   : 0.006888   Mean   :-0.01858  
    ##  3rd Qu.: -282.4      3rd Qu.: 0.003822   3rd Qu.:-0.01608  
    ##  Max.   : -223.6      Max.   : 0.030024   Max.   :-0.01329

The example uses 1,000 replications and seed 123. The interval target is
the signed contrast: the positive-unit response plus the signed
negative-unit response (`_dif`). Only this contrast receives an
interval. Centered residuals are sampled independently; dependent levels
and lags are generated recursively from the same initial observations,
and OLS refits the fixed selected equation. Observed regressors,
deterministic controls, and lag choices stay fixed. Percentile endpoints
use `quantile(type = 7)`. These pointwise intervals presume suitable
exogenous conditioning regressors and independent, homoskedastic
innovations. They do not supply simultaneous coverage, lag-selection
uncertainty, or robust bootstrap cointegration testing. See Davison and
Hinkley (1997), *Bootstrap Methods and their Application*,
[doi:10.1017/CBO9780511802843](https://doi.org/10.1017/CBO9780511802843),
for general bootstrap principles; this is not a proof of coverage for
every NARDL specification. Inspect
`kardl_extract(bootstrap_results, "bootstrap_info")` for the seed,
elapsed seconds, and successful/failed counts. Failed draws abort rather
than being dropped or retried.

The plot shows intervals for the signed asymmetry contrast alongside the
two response paths; it does not show separate confidence intervals for
those paths.

``` r

plot(bootstrap_results, variables = "drivers")
```

![](intro_files/figure-html/plot-bootstrap-multipliers-1.png)

## Advanced specification and configuration

### Using User-Defined Lags

Specify custom lags to bypass automatic lag selection:

``` r

kardl_model2 <- kardl(my_formula, Seatbelts,
  mode = c(2, 1, 1, 3, 0), criterion = "AIC", different_asym_lag = TRUE
)
kardl_extract(kardl_model2, "opt_lag")
```

    ##   DriversKilled PetrolPrice_POS PetrolPrice_NEG     drivers_POS     drivers_NEG 
    ##               2               1               1               3               0

``` r

# Display model summary
summary(kardl_model2)
```

    ## 
    ## Call:
    ## kardl(formula = my_formula, data = Seatbelts, mode = c(2, 1, 
    ##     1, 3, 0), criterion = "AIC", different_asym_lag = TRUE)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -26.5337  -7.5749  -0.5198   7.5158  31.0525 
    ## 
    ## Coefficients:
    ##                        Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)           1.297e+02  1.462e+01   8.873 1.03e-15 ***
    ## L1.DriversKilled     -1.077e+00  1.060e-01 -10.159  < 2e-16 ***
    ## L1.PetrolPrice_POS   -8.365e+01  1.167e+02  -0.717   0.4744    
    ## L1.PetrolPrice_NEG   -4.826e+01  1.801e+02  -0.268   0.7891    
    ## L1.drivers_POS        7.411e-02  1.255e-02   5.904 1.92e-08 ***
    ## L1.drivers_NEG        8.073e-02  1.019e-02   7.926 3.00e-13 ***
    ## L1.d.DriversKilled    1.281e-01  6.923e-02   1.851   0.0660 .  
    ## L2.d.DriversKilled    7.203e-02  5.195e-02   1.387   0.1674    
    ## L0.d.PetrolPrice_POS -3.189e+02  3.390e+02  -0.941   0.3482    
    ## L1.d.PetrolPrice_POS -5.298e+01  3.639e+02  -0.146   0.8844    
    ## L0.d.PetrolPrice_NEG  7.248e+02  9.573e+02   0.757   0.4500    
    ## L1.d.PetrolPrice_NEG  6.564e+01  8.720e+02   0.075   0.9401    
    ## L0.d.drivers_POS      7.499e-02  8.845e-03   8.478 1.12e-14 ***
    ## L1.d.drivers_POS      1.236e-02  1.272e-02   0.972   0.3327    
    ## L2.d.drivers_POS     -1.852e-02  1.111e-02  -1.668   0.0972 .  
    ## L3.d.drivers_POS      7.892e-03  9.504e-03   0.830   0.4075    
    ## L0.d.drivers_NEG      7.555e-02  7.797e-03   9.689  < 2e-16 ***
    ## law                  -1.353e+00  5.002e+00  -0.270   0.7871    
    ## trend                 6.507e-01  5.907e-01   1.101   0.2723    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 11.31 on 168 degrees of freedom
    ##   (5 observations deleted due to missingness)
    ## Multiple R-squared:  0.7601, Adjusted R-squared:  0.7344 
    ## F-statistic: 29.57 on 18 and 168 DF,  p-value: < 2.2e-16

### Using All Variables

Use `.` to include the remaining supplied columns, excluding the
dependent variable and explicitly deterministic controls. We first
select the intended columns; using every casualty measure would change
the empirical specification.

``` r

dot_data <- Seatbelts[, c("DriversKilled", "PetrolPrice", "drivers", "law")]
dot_model <- kardl(DriversKilled ~ . + deterministic(law), dot_data,
  maxlag = 2, mode = "quick", criterion = "AIC", different_asym_lag = TRUE
)
kardl_extract(dot_model, "independent_vars")
```

    ## [1] "PetrolPrice" "drivers"

### Visualizing Lag Criteria

For this optional plot, fit a separate `mode = "grid"` model: that mode
retains the complete `lag_criteria` table. The main `grid_custom` fit
stores its selected-criterion result under `all_cr_lags`, rather than
that full table, and remains the object used by the main analysis above.

The `lag_criteria` component contains lag combinations and their
criterion values. Each lag specification is a category, so we show
separate points without connecting lines. Panels separate AIC, BIC, and
HQ, with their own vertical scales; red stars mark the minimum within
each criterion, including ties. Horizontal position does not imply a
continuous ordering of lag specifications.

``` r

library(dplyr)
library(tidyr)
library(ggplot2)
# Convert lag_criteria to a data frame
criterion_model <- kardl(my_formula, Seatbelts,
  maxlag = 4,
  mode = "grid", criterion = "AIC", different_asym_lag = TRUE
)
```

``` r

lag_criteria <- as.data.frame(kardl_extract(criterion_model, "lag_criteria"))
lag_criteria <- lag_criteria |> mutate(across(c(AIC, BIC, HQ), as.numeric))

# Pivot to long format
lag_criteria_long <- lag_criteria |>
  select(-c(AICc, AdjR2)) |>
  pivot_longer(
    cols = c(AIC, BIC, HQ),
    names_to = "Criteria",
    values_to = "Value"
  )

# Find minimum values
min_values <- lag_criteria_long |>
  group_by(Criteria) |>
  slice_min(order_by = Value) |>
  ungroup()

# Plot unordered lag specifications without interpolating between categories.
lag_criteria_plot <- ggplot(
  lag_criteria_long,
  aes(x = lag, y = Value)
) +
  geom_point(size = 1.2, alpha = 0.55) +
  facet_wrap(~Criteria, scales = "free_y", ncol = 1) +
  geom_point(
    data = min_values, aes(x = lag, y = Value),
    color = "red", size = 3, shape = 8
  ) +
  geom_text(
    data = min_values, aes(x = lag, y = Value, label = lag),
    vjust = -0.7, hjust = 0, color = "black", size = 3.5
  ) +
  scale_x_discrete(
    breaks = lag_criteria$lag[seq(1, nrow(lag_criteria), by = 20)],
    expand = expansion(add = 12)
  ) +
  labs(
    title = "Lag Criteria Comparison",
    x = "Lag Configuration",
    y = "Criteria Value"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
lag_criteria_plot
```

![](intro_files/figure-html/lag-criteria-1.png)

### Error Correction Model (ECM) Estimation

The
[`kardl::ecm()`](https://karamelikli.github.io/kardl/reference/ecm.md)
function fits a separate two-stage ECM. Use an unrestricted
[`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md) fit
for the implemented PSS bounds sequence; the generated two-stage
residual is not validated for those reference values. This example
retains the formula and supplies its own lag vector; it is a separate
estimator, not a reparameterization of the main selected fit.

``` r

ecm_model <- kardl::ecm(my_formula, Seatbelts,
  mode = c(1, 1, 1, 1, 1),
  criterion = "AIC", different_asym_lag = TRUE
)
summary(ecm_model)
```

    ## 
    ## Call:
    ## kardl::ecm(formula = my_formula, data = Seatbelts, mode = c(1, 
    ##     1, 1, 1, 1), criterion = "AIC", different_asym_lag = TRUE)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -27.360  -7.815  -0.623   7.627  35.247 
    ## 
    ## Coefficients:
    ##                        Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)           9.039e-01  2.472e+00   0.366    0.715    
    ## EcmRes               -1.062e+00  1.068e-01  -9.944   <2e-16 ***
    ## L1.d.DriversKilled    6.896e-02  7.643e-02   0.902    0.368    
    ## L0.d.PetrolPrice_POS -1.491e+02  3.209e+02  -0.465    0.643    
    ## L1.d.PetrolPrice_POS  5.590e+01  3.212e+02   0.174    0.862    
    ## L0.d.PetrolPrice_NEG  7.925e+02  8.715e+02   0.909    0.364    
    ## L1.d.PetrolPrice_NEG -9.695e+01  8.600e+02  -0.113    0.910    
    ## L0.d.drivers_POS      7.803e-02  8.593e-03   9.080   <2e-16 ***
    ## L1.d.drivers_POS      1.191e-02  9.478e-03   1.257    0.211    
    ## L0.d.drivers_NEG      8.449e-02  6.500e-03  12.999   <2e-16 ***
    ## L1.d.drivers_NEG      3.095e-03  8.716e-03   0.355    0.723    
    ## law                   3.654e+00  3.297e+00   1.108    0.269    
    ## trend                -7.391e-03  1.930e-02  -0.383    0.702    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 11.39 on 176 degrees of freedom
    ## Multiple R-squared:  0.7485, Adjusted R-squared:  0.7314 
    ## F-statistic: 43.65 on 12 and 176 DF,  p-value: < 2.2e-16

### Inherited settings and reset

Stored formula/data and modeling choices can support repeated calls. An
explicit argument still overrides its setting. Reset afterwards so later
analyses do not inherit this example’s state.

``` r

kardl_set(
  formula = my_formula, data = Seatbelts, criterion = "BIC",
  mode = c(1, 1, 1, 1, 1)
)
stored_model <- kardl()
kardl_get("criterion", "mode")
```

    ## $criterion
    ## [1] "BIC"
    ## 
    ## $mode
    ## [1] 1 1 1 1 1

``` r

explicit_model <- kardl(criterion = "AIC")
kardl_reset()
```

### Naming and display settings

Additional settings are stored through
[`kardl_set()`](https://karamelikli.github.io/kardl/reference/kardl_set.md)
rather than ordinary
[`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md)
formals. Use them before fitting and reset after the example.

| Setting       | Factory value           |
|---------------|-------------------------|
| `asym_prefix` | Empty character vector  |
| `asym_suffix` | `c("_POS", "_NEG")`     |
| `long_coef`   | `"L{lag}.{var_name}"`   |
| `short_coef`  | `"L{lag}.d.{var_name}"` |
| `print_wrap`  | NULL                    |

### Customizing asymmetric variable names

We demonstrate how to customize prefixes and suffixes for asymmetric
variables using
[`kardl_set()`](https://karamelikli.github.io/kardl/reference/kardl_set.md).

``` r

kardl_reset()
kardl_set(asym_prefix = c("asyP_", "asyN_"), asym_suffix = c("_PP", "_NN"))
kardl_custom <- kardl(my_formula, Seatbelts,
  maxlag = 2,
  mode = "grid_custom", criterion = "AIC", different_asym_lag = TRUE
)
kardl_extract(kardl_custom, "opt_lag")
```

    ##       DriversKilled asyP_PetrolPrice_PP asyN_PetrolPrice_NN     asyP_drivers_PP 
    ##                   1                   0                   0                   1 
    ##     asyN_drivers_NN 
    ##                   0

``` r

kardl_reset()
```

### Symbolic formula aliases

These symbolic examples illustrate equivalent role specifications; the
placeholder variables are not part of Seatbelts. Prefer full names in
analysis scripts.

``` r

same_formula <- y ~ asymmetric(x1) + sasymmetric(x2 + x3) +
  lasymmetric(x4 + x5) + deterministic(dummy1) + trend
same_formula_abbrev <- y ~ asym(x1) + sasym(x2 + x3) +
  lasym(x4 + x5) + det(dummy1) + trend
```

### Counterexample: F and t rejection without an x-level relation

This constructed linear example has a stationary AR(1) response with
coefficient 0.4 and an independent random-walk regressor. Its population
regressor-level effect is zero by construction. We choose a fixed seed
and lag specification, rather than searching across seeds or
specifications. The example illustrates a possible failure of the
two-rejection shortcut; it is neither a simulation study of test size
nor a new degeneracy test.

``` r

set.seed(20261021L)
degenerate_n <- 400L
degenerate_x <- cumsum(stats::rnorm(degenerate_n))
degenerate_y <- as.numeric(stats::arima.sim(list(ar = 0.4), n = degenerate_n))
degenerate_data <- ts(cbind(y = degenerate_y, x = degenerate_x))
degenerate_fit <- kardl(y ~ x, degenerate_data, mode = c(1, 0))
degenerate_f <- pssf(degenerate_fit,
  case = 3, signif_level = .05,
  critical_values = "pss"
)
degenerate_t <- psst(degenerate_fit, case = 3, signif_level = .05)
c(F = unname(degenerate_f$statistic), t = unname(degenerate_t$statistic))
```

    ##         F         t 
    ## 47.102828 -9.698996

``` r

# Both restrictions reject here, although y has no population x-level effect.
# Read the Degenerate level relationships section before interpreting them.
```

Both statistics cross their respective 5% rejection bounds in this run.
That is consistent with the known stationary-response construction, not
evidence of an economic equilibrium with the independent regressor. A
small sample estimate of the x-level coefficient is not a calibrated
regressor-level test. The main Seatbelts model above remains unchanged.

### Selected-variable symmetry and utility functions

The paper reports the joint workflow without repeating a second symmetry
summary. To restrict the long-run test to petrol price and request a
chi-squared reference distribution:

``` r

symmetrytest(kardl_model,
  selected_vars = "PetrolPrice",
  component = "longrun", type = "Chisq"
)
```

    ## kardl Symmetry Test 
    ## 
    ## Long-run:
    ##             Df Chisq Pr(>Chisq)
    ## PetrolPrice  1 4e-04     0.9845

These lower-level utilities are documented separately from the main
estimation workflow. Use their help pages for their input structures and
examples; they are not additional estimation methods.

| Utility | Purpose and reference |
|----|----|
| [`model_criterion()`](https://karamelikli.github.io/kardl/reference/model_criterion.md) | Evaluate package scores or a custom function. Legacy AIC/BIC/HQ count regression coefficients and scale by sample size. Corrected Gaussian AICc counts fitted likelihood parameters including variance and divides the entire correction by [`nobs()`](https://rdrr.io/r/stats/nobs.html); unavailable corrections return `Inf`. See [`help("model_criterion", package = "kardl")`](https://karamelikli.github.io/kardl/reference/model_criterion.md). |
| [`lmerge()`](https://karamelikli.github.io/kardl/reference/lmerge.md) | Merge named lists with earlier arguments taking precedence on overlapping names; currently experimental. See [`help("lmerge", package = "kardl")`](https://karamelikli.github.io/kardl/reference/lmerge.md). |
| [`parse_formula_vars()`](https://karamelikli.github.io/kardl/reference/parse_formula_vars.md) | Identify the response, intercept/dot flags, ordinary variables, and variables inside named formula terms; currently experimental. See [`help("parse_formula_vars", package = "kardl")`](https://karamelikli.github.io/kardl/reference/parse_formula_vars.md). |

The default lag search retains candidate-specific response rows for
compatibility. For automatic unweighted OLS selection, explicitly use
`selection_sample = "common"`. This selects one complete response sample
from the maximum-lag union after constructing histories. The selected
model retains its original data history and records rows, times and the
lag ceiling in `est_info$selection_sample`. Quick uses maxlag; both
grids use maxlag-1. The same mask applies across grid batches. Common
mode does not accept fixed numeric lags or forwarded
weights/offset/subset/na.action. Missing rows remain gaps, and a shared
sample does not establish stable dynamics or robust inference.

## Empirical scope and limits

`kardl` fits one response conditional on multiple regressors. Its
dynamic paths describe specified regressor changes in that equation.
They do not provide structural shock identification. In a policy-rate
application, a rate increase/decrease or its partial sums are not
automatically exogenous monetary-policy shocks. A causal claim requires
a separate identification design; see [Nakamura and Steinsson
(2018)](https://doi.org/10.1257/jep.32.3.59). The package does not
supply instruments or a jointly identified structural system, and this
illustration does not evaluate forecast accuracy.

| Issue to assess | Implemented scope and practical consequence |
|----|----|
| Conditioning and feedback | The conditional framework needs appropriate long-run forcing restrictions for regressors. Adding lags does not verify them or estimate their joint feedback system. |
| Integration and deterministic terms | Relevant bounds inference excludes I(2) variables and requires a justified case. The package does not automatically establish integration orders or select the economically appropriate deterministic restrictions. |
| Lag dynamics and stability | Lag candidates may use different response rows; per-observation scaling does not make those likelihoods directly comparable. Use the explicit common policy for supported OLS searches; shared rows are necessary for conventional likelihood comparison. Residual dynamics and the full lag polynomial still need assessment. A negative adjustment coefficient alone does not prove stability. |
| Structural breaks | No automatic break detection or time-varying estimation is provided. A level-shift dummy does not automatically handle slope or variance breaks. |
| Heavy tails, outliers, and changing volatility | There is no dedicated heavy-tail-robust estimator or calibration. Finite-moment/distribution assumptions still apply; changing a covariance matrix does not automatically recalibrate bounds or bootstrap inference. |
| Multiplier intervals | Independent centered-residual resampling assumes homoskedastic innovations and conditions on observed regressors and selected lags. It omits lag-selection uncertainty and supplies pointwise intervals, not simultaneous bands or robust cointegration testing. |
| Many regressors or large lag searches | No high-dimensional regularization or distributed fitting is provided, and no large-data benchmark is claimed. `batch` partitions a grid search; it does not launch workers or combine partitions automatically. |

Use a suitably identified system or other independently justified design
when the question requires joint feedback or structural shocks. The
choice of another model class does not itself identify a causal effect.
Panel, quantile, Fourier, multiple-threshold, and wavelet extensions are
outside this package’s present scope. These limits concern the
implemented workflow, not a claim that all ARDL methods or all
heavy-tailed datasets are unusable.

## Complete reference and scope

Use
[`help("kardl", package = "kardl")`](https://karamelikli.github.io/kardl/reference/kardl.md)
for full argument semantics and
[`help("kardl_extract", package = "kardl")`](https://karamelikli.github.io/kardl/reference/kardl_extract.md)
for returned components. The reference also covers `kardl_set`,
`kardl_get`, `kardl_reset`, `kardl_longrun`, `symmetrytest`, `pssf`,
`psst`, `narayan`, `mplier`, `bootstrap`, and `ecm`. The two potentially
ambiguous function names are qualified in executable examples.

This illustration demonstrates a conditional single-equation workflow.
Choosing lags or adding asymmetry does not establish cointegration,
structural identification, or a causal policy effect. Bounds reference
coverage, deterministic choices, integration orders, and residual
behavior remain modeling decisions. See the package’s
[website](https://karamelikli.github.io/kardl/) and [source
repository](https://github.com/karamelikli/kardl) for documentation and
issue reporting.
