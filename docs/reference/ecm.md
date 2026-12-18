# Estimate a Restricted ECM Model

**\[experimental\]**

Fit a two-stage error-correction model: first regress lagged dependent
levels on the long-run regressor levels, then include the resulting
residual as `EcmRes` in the short-run difference regression. This
estimator is distinct from the unrestricted conditional ECM fitted by
[`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md). PSS
bounds critical values are not validated here for its generated
error-correction residual; use
[`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md) for
the implemented F/t bounds sequence. The adjustment coefficient by
itself does not establish cointegration or dynamic stability.

## Usage

``` r
ecm(
  formula = NULL,
  data = NULL,
  maxlag = NULL,
  mode = NULL,
  criterion = NULL,
  different_asym_lag = NULL,
  batch = NULL,
  ...,
  selection_sample = "candidate"
)
```

## Arguments

- formula:

  A formula specifying the long-run model equation. This formula defines
  the relationships between the dependent variable and explanatory
  variables, including options for deterministic terms, asymmetric
  variables, and a trend component. Example formula:
  `y ~ x + z + Asymmetric(z) + Lasymmetric(x2 + x3) + Sasymmetric(x3 + x4) + deterministic(dummy1 + dummy2) + trend`

  ***Details***

  The formula allows flexible specification of variables and their
  roles:

  - **Deterministic variables:** Deterministic regressors (e.g., dummy
    variables) can be included using `deterministic()`. Multiple
    deterministic variables may be supplied using `+`, for example
    `deterministic(dummy1 + dummy2)`. These variables are treated as
    fixed components and are not associated with short-run or long-run
    dynamics.

  - **Asymmetric variables:** Asymmetric decompositions can be specified
    for short-run and/or long-run dynamics:

    - **Sasymmetric**: Specifies short-run asymmetric variables. For
      example, `Sasymmetric(x1 + x2)` applies short-run asymmetric
      decomposition to `x1` and `x2`.

    - **Lasymmetric**: Specifies long-run asymmetric variables. For
      example, `Lasymmetric(x1 + x3)` applies long-run asymmetric
      decomposition to `x1` and `x3`.

    - **Asymmetric**: Specifies variables that enter both short-run and
      long-run asymmetric decompositions. For example,
      `Asymmetric(x1 + x3)` applies asymmetric decomposition in both
      dynamics.

  A bare `trend` term generates the observation index `1, ..., n` as a
  deterministic linear time trend. If the data already contain a column
  named `trend`, this syntax raises an error rather than silently using
  that column. Use `deterministic(trend)` without a bare `trend` to
  include the supplied column as a fixed control; this does not activate
  the generated-trend flag used for automatic bounds-case selection.
  Rename the column to use it as a response or dynamic regressor, or to
  include it alongside a generated trend. Dot notation excludes the
  reserved name `trend`; include it explicitly via
  `deterministic(trend)` if needed.

  The formula also supports the use of `.` to represent all available
  regressors in the supplied data (excluding the dependent variable),
  following standard R formula conventions.

  All of the operators `Deterministic()`, `Sasymmetric()`,
  `Lasymmetric()`, and `Asymmetric()` follow the same usage rules:

  - They can be freely combined within a single formula, for example:

          y ~ . +
            Asymmetric(z) +
            Lasymmetric(x2 + x3) +
            Sasymmetric(x3 + x4) +
            deterministic(dummy1 + dummy2) +
            trend
          

  - They must not be nested within one another. Valid usage:
    `y ~ x + deterministic(dummy) + Asymmetric(z)`. Invalid usage (to be
    avoided): `y ~ x + deterministic(Asymmetric(z))` or
    `y ~ x + Asymmetric(deterministic(dummy))`.

  - Where applicable, arguments are validated internally using
    [`match.arg()`](https://rdrr.io/r/base/match.arg.html).
    Consequently, abbreviated inputs are accepted provided they uniquely
    identify a valid option. For example, if `"asymmetric"` is an
    admissible value, specifying `"a"` is sufficient. For clarity and
    reproducibility, however, full argument names are recommended.

  These components may therefore be combined flexibly to construct a
  specification tailored to the empirical analysis.

- data:

  The data of analysis, which should be a data frame containing the
  variables referenced in the `formula`. The function will check that
  all variables specified in the formula are present in the data before
  proceeding with estimation. The data should be time-ordered, and the
  function will internally handle the construction of lagged and
  differenced variables as needed for ARDL and NARDL estimation.

- maxlag:

  An integer specifying the maximum number of lags to be considered for
  the model. The factory setting is `4L`; `NULL` inherits the current
  setting. This parameter sets an upper limit on the lag length during
  the model estimation process.

  ***details***

  The `maxlag` parameter is crucial for defining the maximum lag length
  that the model will evaluate when selecting the optimal lag structure
  based on the specified `criterion`. It controls the computational
  effort and helps prevent overfitting by restricting the search space
  for lag selection.

  - If the data has a short time horizon or is prone to overfitting,
    consider reducing `maxlag`.

  - If the data is expected to have long-term dependencies, increasing
    `maxlag` may be necessary to capture the relevant dynamics.

  Setting an appropriate value for `maxlag` depends on the nature of
  your dataset and the context of the analysis:

  - For small datasets or quick tests, use smaller values (e.g.,
    `maxlag = 2`).

  - For datasets with more observations or longer-term patterns, larger
    values (e.g., `maxlag = 8`) may be appropriate, though this
    increases computational time.

  Grid search modes `"grid"` and `"grid_custom"` require `maxlag >= 2`.
  They enumerate lagged dependent differences from 1 to `maxlag - 1`,
  and regressor differences from 0 to `maxlag - 1`. A value of 1 gives
  an empty grid and is rejected explicitly. Use a numeric `mode` vector
  to specify the desired lags directly. These lag counts refer to
  differences in the conditional ECM, not the levels-ARDL orders.
  Function-valued criteria use `"quick"` or `"grid_custom"`; the
  tabulated `"grid"` mode supports built-in criteria only.

- mode:

  Specifies the mode of estimation and output control. This parameter
  determines how the function handles lag estimation and what kind of
  feedback or control is provided during the process. The available
  options are: Automatic modes require one non-missing character value
  without dimensions: `"quick"`, `"grid"` or `"grid_custom"`. Multiple
  names, unknown names, and character matrices/arrays are rejected
  before lag selection. Numeric fixed-lag orders are described below.

  - **"quick"** (default): Displays progress and messages in the console
    while the function estimates the optimal lag values. This mode is
    suitable for interactive use or for users who want to monitor the
    estimation process in real-time. It provides detailed feedback for
    debugging or observation but may use additional resources due to
    verbose output.

  - **"grid"** : Displays progress and messages in the console while the
    function estimates the optimal lag values. This mode is suitable for
    interactive use or for users who want to monitor the estimation
    process in real-time. It provides detailed feedback for debugging or
    observation but may use additional resources due to verbose output.

  - **"grid_custom"**: Suppresses most or all console output,
    prioritizing faster execution and reduced resource usage on PCs or
    servers. This mode is recommended for high-performance scenarios,
    batch processing, or when the estimation process does not require
    user monitoring. Suitable for large-scale or repeated runs where
    output is unnecessary.

  - **User-defined vector**: A numeric vector of lag values specified by
    the user, allowing full customization of the lag structure used in
    model estimation. When a user-defined vector is provided (e.g.,
    `c(1, 2, 4, 5)`), the function skips the lag optimization process
    and directly uses the specified lags.

    Users can define lag values directly as a numeric vector. For
    example: `mode = c(1, 2, 4, 5)` assigns lags of 1, 2, 4, and 5 to
    variables in the specified order. Alternatively, lag values can be
    assigned to variables by name for clarity and control. For example:
    If the long-run model defined as
    `DriversKilled~Asy(PetrolPrice)+ drivers`, then
    `mode = c(DriversKilled = 2, PetrolPrice_POS = 3, PetrolPrice_NEG = 1, drivers = 3)`
    assigns lags to variables explicitly. Ensure that the lags are
    correctly designated by verifying the result using
    `kardl_model$proper_lag` after estimation.

    ***Attention!*** A function-based criterion or user-defined function
    can be specified for model selection, but this is only supported for
    `mode = "grid_custom"` and `mode = "quick"`. The `mode = "grid"`
    option is restricted to predefined criteria (e.g., AIC or BIC). For
    more information on available criteria, see the
    [`model_criterion`](https://karamelikli.github.io/kardl/reference/model_criterion.md)
    function documentation.

    - When using a numeric vector, ensure the order of lag values
      matches the variables in your formula.

    - Fixed lag orders must be a nonempty, finite plain numeric vector
      with integer or double storage, no class and no matrix/array
      dimensions. Factors, dates, date-times, durations and `AsIs`
      objects are refused before arithmetic; class or unit information
      is not silently stripped. Supply ordinary numeric lag counts after
      checking their meaning. Existing whole-number and nonnegative
      requirements still apply.

    - Named vectors must give each expected model component exactly
      once, with no missing, empty, duplicate or unknown names.
      Reordered valid names are supported. The error lists expected
      names, including the dependent variable and separate
      positive/negative short-run components. Fixed deterministic
      controls do not consume lag-vector entries.

    - This mode bypasses the automatic lag optimization and assumes the
      user-defined lags are correct.

- criterion:

  A string specifying the information criterion to be used for selecting
  the optimal lag structure. The available options are:

  - **"AIC"**: Akaike Information Criterion (default). This criterion
    balances model fit and complexity, favoring models that explain the
    data well with fewer parameters.

  - **"BIC"**: Bayesian Information Criterion. This criterion imposes a
    stronger penalty for model complexity than AIC, making it more
    conservative in selecting models with fewer parameters.

  - **"AICc"**: Corrected Akaike Information Criterion. This is an
    adjusted version of AIC that accounts for small sample sizes, making
    it more suitable when the number of observations is limited relative
    to the number of parameters.

  - **"HQ"**: Hannan-Quinn Information Criterion. This criterion
    provides a compromise between AIC and BIC, favoring models that
    balance fit and complexity without being overly conservative.

  - **AdjR2**: Adjusted R-squared. This criterion adjusts the R-squared
    value for the number of predictors in the model, favoring models
    that explain more variance with fewer predictors.

  The criterion can be specified as a string (e.g., `"AIC"`) or as a
  user-defined function that takes a fitted model object. Please visit
  the
  [`model_criterion`](https://karamelikli.github.io/kardl/reference/model_criterion.md)
  function documentation for more details on using custom criteria.

- different_asym_lag:

  A logical value indicating whether to allow different lag lengths for
  the positive and negative partial-sum decompositions of asymmetric
  regressors.

  - `TRUE` (default): positive and negative branches may receive
    different lag orders within the chosen search.

  - `FALSE`: the same lag order is imposed on both branches.

  When `different_asym_lag = TRUE` the short-run symmetry test (see
  [`symmetrytest`](https://karamelikli.github.io/kardl/reference/symmetrytest.md))
  compares the cumulative sums of the two branches, which may contain
  unequal numbers of coefficients. Lag selection is performed on the
  same data that is subsequently used for the symmetry test; the
  reported test statistic does not account for this selection.

- batch:

  A string specifying the batch processing configuration in the format
  "current_batch/total_batches". If a user utilize grid or grid_custom
  mode and want to split the lag search into multiple batches, this
  parameter can be used to define the current batch and the total number
  of batches. For example, "2/5" indicates that the current batch is the
  second out of a total of five batches. The default value is "1/1",
  meaning that the entire lag search is performed in a single batch.

- ...:

  Additional arguments that can be passed to the function. These
  arguments can be used to specify other settings or parameters that are
  not explicitly defined in the main arguments.

- selection_sample:

  A fully named, per-call policy: `"candidate"` retains existing
  candidate-specific rows (default); `"common"` uses complete cases of
  the maximum-lag union of the automatic search. It is not a
  [`kardl_set()`](https://karamelikli.github.io/kardl/reference/kardl_set.md)
  option. Common mode requires unweighted OLS without forwarded weights,
  offset, subset or na.action; numeric fixed-lag mode is not supported
  with this policy.

## Value

A list containing the results of the restricted ECM test, including:

- `ecm`: The estimated ECM model objects including:

  - `longrun_eq`: The estimated long-run model equation object.

  - `shortrun_eq`: The estimated short-run model equation.

  - `ecm_l`: The estimated long-run model object.

- **args_info**: A list of input arguments used for the estimation. It
  includes the data, formula, maxlag, mode, criterion,
  different_asym_lag, and batch settings.

- **extracted_info**: A list containing extracted information from the
  input data and formula, such as variable names, deterministic terms,
  asymmetric variables, and the prepared dataset for estimation.

- **time_info**: A list containing timing information for the estimation
  process, including start time, end time, and total duration.

- **lag_info**: A list containing lag selection information, including
  the optimal lag configuration and criteria values for different lag
  combinations.

- **est_info**: A list containing estimation details, such as the type
  of model, estimation method, model formula, number of parameters (k),
  number of observations (n), start and end points of the fitted values,
  and total time span.

- **model**: The fitted linear model object of class `lm` representing
  the estimated ARDL or NARDL model.

## Details

The optional `selection_sample` policy applies to the initial
[`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md)
search only. It does not validate the separate two-stage
error-correction estimator's bounds reference or provide structural
inference.

## Methodological basis

Engle and Granger (1987) provide the cointegration/error-correction
representation and two-step estimation background. Here the
implementation first estimates the lagged-level regression and then uses
its generated residual in a selected short-run equation, as described
above. This reference does not supply PSS critical values for that
generated residual or justify its ordinary regression t statistic as a
cointegration test. The first-stage normalization differs from the
unrestricted conditional ECM route documented in
[`kardl`](https://karamelikli.github.io/kardl/reference/kardl.md).

## Scope and assumptions

The package fits one response conditional on multiple regressors through
[`stats::lm()`](https://rdrr.io/r/stats/lm.html). It does not estimate a
joint multivariate feedback system or impose instruments, exclusion/sign
restrictions, or another structural shock identification design. Dynamic
multipliers describe specified regressor changes conditional on that
fitted equation. A policy rate change or positive/negative partial sum
is not automatically an exogenous policy shock; see Nakamura and
Steinsson (2018) for identification in macroeconomics.

The conditional ARDL/bounds framework requires suitable long-run forcing
restrictions for the conditioning regressors, a justified deterministic
case, relevant I(0)/I(1) orders excluding I(2), and adequate disturbance
dynamics. Feedback/endogeneity can undermine the maintained conditional
interpretation; adding lags does not itself verify those restrictions.
Full lag dynamics determine stability. Information-criterion selection,
non-rejection of a diagnostic, or a negative adjustment coefficient
alone does not establish these conditions.

There is no automatic structural-break detection or time-varying
coefficient estimation. A supplied level-shift dummy does not
automatically account for slope or variance breaks. No high-dimensional
regularization, distributed fitting, or heavy-tail-robust
estimator/calibration is provided. Large lag searches can become costly
as regressor counts and lag bounds grow; `batch` partitions a grid
search without launching workers or combining partitions automatically.
No large-data benchmark is claimed.

Finite-moment and distribution assumptions for the chosen inference
still matter with outliers or heavy tails. Arbitrary covariance
substitutions do not automatically recalibrate PSS/Narayan bounds or
multiplier intervals. The implemented
[`bootstrap`](https://karamelikli.github.io/kardl/reference/bootstrap.md)
uses independent centered residuals conditional on regressor paths and
selected lags, assumes homoskedastic innovations, and does not account
for lag selection or provide simultaneous bands, robust cointegration
testing, or structural identification.

## Notation of reported coefficients

In the reported coefficients, the prefix `L` denotes lagged variables,
where the accompanying number indicates the lag order, and `.d.` denotes
first differences. Accordingly, `L1.drivers` represents the first lag of
the level of `drivers` (long-run component), while `L3.d.drivers`
denotes the third lag of the first-differenced `drivers` (short-run
component).

In addition, the suffixes `_POS` and `_NEG` indicate the positive and
negative partial sum components of a variable, respectively. This
notation is used by default and remains valid unless modified through
the
[`kardl_set()`](https://karamelikli.github.io/kardl/reference/kardl_set.md)
function.

## References

Engle, R. F. and Granger, C. W. J. (1987). Co-integration and error
correction: representation, estimation, and testing. Econometrica,
55(2), 251–276. [doi:10.2307/1913236](https://doi.org/10.2307/1913236) .

Nakamura, E. and Steinsson, J. (2018). Identification in macroeconomics.
Journal of Economic Perspectives, 32(3), 59–86.
[doi:10.1257/jep.32.3.59](https://doi.org/10.1257/jep.32.3.59) .

## See also

[`kardl`](https://karamelikli.github.io/kardl/reference/kardl.md)
[`pssf`](https://karamelikli.github.io/kardl/reference/pssf.md)
[`psst`](https://karamelikli.github.io/kardl/reference/psst.md) `ecm`
[`narayan`](https://karamelikli.github.io/kardl/reference/narayan.md)

## Examples

``` r

# Example: Road safety analysis using UK Seatbelts data
# Analyzing the effect of seatbelt law on driver deaths
kardl_set(
  formula = DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
    deterministic(law) + trend,
  data = Seatbelts,
  maxlag = 3
)

# Using the grid mode with batch processing to decrease execution time
ecm_model_grid <- ecm(mode = "grid")
#> 
ecm_model_grid
#> Optimal lags for each variable ( AIC ):
#> 
#> DriversKilled: 1, PetrolPrice_POS: 0, PetrolPrice_NEG: 0, drivers: 1 
#> 
#> 
#> Call:
#> ecm(mode = "grid")
#> 
#> Coefficients:
#>          (Intercept)                EcmRes    L1.d.DriversKilled  
#>            1.688e+00            -1.053e+00             5.880e-02  
#> L0.d.PetrolPrice_POS  L0.d.PetrolPrice_NEG          L0.d.drivers  
#>           -2.285e+02             9.629e+02             8.138e-02  
#>         L1.d.drivers                   law                 trend  
#>            7.649e-03             3.816e+00            -9.604e-03  
#> 
#> 
#> Notes:
#>    • The error-correction coefficient (EcmRes) is -1.053; it is negative and its magnitude exceeds 1. This indicates overshooting in the error-correction component. Assess dynamic stability using the full lag structure. 
#> 
#> 

# Inspect the estimated two-stage adjustment coefficient
coef(ecm_model_grid)["EcmRes"]
#>    EcmRes 
#> -1.053332 

# For bounds inference, fit an unrestricted conditional ECM
bounds_model <- kardl(mode = "grid_custom")
summary(psst(bounds_model))
#> KARDL Bounds Test Summary
#> 
#> PSS auxiliary t-bounds statistic on the lagged dependent level
#> 
#> t statistic = -9.522953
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
#>   Effective observations: 190
#>   Critical-value source: pss
#> 
#> Notes:
#>   Automatic deterministic case 5 uses the fitted intercept/generated-trend convention; it does not select restricted deterministic hypotheses or verify their economic suitability.
#>   Partial-sum specification: table k = 3 counts included regressor-level columns (excluding y and deterministic controls); a long-run positive/negative pair counts twice, short-run-only asymmetry does not. This is the package's lookup convention, not specification-specific PSS/Narayan calibration. The joint level test does not test separate cointegrating relationships for the components.

# Using the grid_custom mode for faster execution without console output
ecm_model <- ecm(
  mode = "grid_custom",
  criterion = "HQ", batch = "2/3"
)
ecm_model
#> Optimal lags for each variable ( HQ ):
#> 
#> DriversKilled: 2, PetrolPrice_POS: 0, PetrolPrice_NEG: 0, drivers: 0 
#> 
#> 
#> Call:
#> ecm(mode = "grid_custom", criterion = "HQ", batch = "2/3")
#> 
#> Coefficients:
#>          (Intercept)                EcmRes    L1.d.DriversKilled  
#>            1.690e+00            -1.137e+00             1.376e-01  
#>   L2.d.DriversKilled  L0.d.PetrolPrice_POS  L0.d.PetrolPrice_NEG  
#>            1.610e-02            -2.480e+02             1.045e+03  
#>         L0.d.drivers                   law                 trend  
#>            8.094e-02             3.983e+00            -9.322e-03  
#> 
#> 
#> Notes:
#>    • The error-correction coefficient (EcmRes) is -1.137; it is negative and its magnitude exceeds 1. This indicates overshooting in the error-correction component. Assess dynamic stability using the full lag structure. 
#> 
#> 

# Estimating the model with user-defined lag values
ecm_model2 <- ecm(mode = c(2, 1, 1, 3))

# Getting the results
ecm_model2
#> Optimal lags for each variable ( AIC ):
#> 
#> DriversKilled: 2, PetrolPrice_POS: 1, PetrolPrice_NEG: 1, drivers: 3 
#> 
#> 
#> Call:
#> ecm(mode = c(2, 1, 1, 3))
#> 
#> Coefficients:
#>          (Intercept)                EcmRes    L1.d.DriversKilled  
#>            1.836e+00            -1.151e+00             1.796e-01  
#>   L2.d.DriversKilled  L0.d.PetrolPrice_POS  L1.d.PetrolPrice_POS  
#>            1.239e-01            -3.127e+02            -1.161e+02  
#> L0.d.PetrolPrice_NEG  L1.d.PetrolPrice_NEG          L0.d.drivers  
#>            8.225e+02             8.272e+01             7.906e-02  
#>         L1.d.drivers          L2.d.drivers          L3.d.drivers  
#>           -3.097e-03            -1.436e-02            -8.408e-04  
#>                  law                 trend  
#>            3.852e+00            -9.890e-03  
#> 
#> 
#> Notes:
#>    • The error-correction coefficient (EcmRes) is -1.151; it is negative and its magnitude exceeds 1. This indicates overshooting in the error-correction component. Assess dynamic stability using the full lag structure. 
#> 
#> 

# Getting the summary of the results
summary(ecm_model2)
#> 
#> Call:
#> ecm(mode = c(2, 1, 1, 3))
#> 
#> Residuals:
#>     Min      1Q  Median      3Q     Max 
#> -26.596  -6.808  -0.674   7.842  34.317 
#> 
#> Coefficients:
#>                        Estimate Std. Error t value Pr(>|t|)    
#> (Intercept)           1.836e+00  1.950e+00   0.941   0.3478    
#> EcmRes               -1.151e+00  1.326e-01  -8.684  2.7e-15 ***
#> L1.d.DriversKilled    1.796e-01  1.076e-01   1.668   0.0970 .  
#> L2.d.DriversKilled    1.239e-01  7.579e-02   1.635   0.1038    
#> L0.d.PetrolPrice_POS -3.127e+02  3.193e+02  -0.979   0.3288    
#> L1.d.PetrolPrice_POS -1.161e+02  3.227e+02  -0.360   0.7194    
#> L0.d.PetrolPrice_NEG  8.225e+02  8.621e+02   0.954   0.3414    
#> L1.d.PetrolPrice_NEG  8.272e+01  8.521e+02   0.097   0.9228    
#> L0.d.drivers          7.906e-02  4.022e-03  19.656  < 2e-16 ***
#> L1.d.drivers         -3.097e-03  8.929e-03  -0.347   0.7291    
#> L2.d.drivers         -1.436e-02  6.567e-03  -2.187   0.0301 *  
#> L3.d.drivers         -8.408e-04  3.978e-03  -0.211   0.8329    
#> law                   3.852e+00  3.280e+00   1.174   0.2418    
#> trend                -9.890e-03  1.932e-02  -0.512   0.6094    
#> ---
#> Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
#> 
#> Residual standard error: 11.28 on 174 degrees of freedom
#> Multiple R-squared:  0.7558, Adjusted R-squared:  0.7376 
#> F-statistic: 41.43 on 13 and 174 DF,  p-value: < 2.2e-16
#> 

# Alternative specification
summary(ecm(DriversKilled ~ drivers + asym(PetrolPrice) + trend, Seatbelts))
#> 
#> Call:
#> ecm(formula = DriversKilled ~ drivers + asym(PetrolPrice) + trend, 
#>     data = Seatbelts)
#> 
#> Residuals:
#>     Min      1Q  Median      3Q     Max 
#> -25.229  -7.337  -0.904   6.959  36.079 
#> 
#> Coefficients:
#>                        Estimate Std. Error t value Pr(>|t|)    
#> (Intercept)           1.139e+00  1.798e+00   0.634    0.527    
#> EcmRes               -1.039e+00  1.034e-01 -10.050   <2e-16 ***
#> L1.d.DriversKilled    5.270e-02  7.429e-02   0.709    0.479    
#> L0.d.drivers          8.118e-02  3.877e-03  20.941   <2e-16 ***
#> L1.d.drivers          7.803e-03  6.292e-03   1.240    0.217    
#> L0.d.PetrolPrice_POS -2.959e+02  3.099e+02  -0.955    0.341    
#> L0.d.PetrolPrice_NEG  1.225e+03  7.909e+02   1.549    0.123    
#> trend                 3.711e-03  1.498e-02   0.248    0.805    
#> ---
#> Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
#> 
#> Residual standard error: 11.27 on 182 degrees of freedom
#> Multiple R-squared:  0.7456, Adjusted R-squared:  0.7358 
#> F-statistic:  76.2 on 7 and 182 DF,  p-value: < 2.2e-16
#> 

# For increasing the performance of finding the most fitted lag vector
ecm(mode = "grid_custom")
#> Optimal lags for each variable ( AIC ):
#> 
#> DriversKilled: 1, PetrolPrice_POS: 0, PetrolPrice_NEG: 0, drivers: 1 
#> 
#> 
#> Call:
#> ecm(mode = "grid_custom")
#> 
#> Coefficients:
#>          (Intercept)                EcmRes    L1.d.DriversKilled  
#>            1.688e+00            -1.053e+00             5.880e-02  
#> L0.d.PetrolPrice_POS  L0.d.PetrolPrice_NEG          L0.d.drivers  
#>           -2.285e+02             9.629e+02             8.138e-02  
#>         L1.d.drivers                   law                 trend  
#>            7.649e-03             3.816e+00            -9.604e-03  
#> 
#> 
#> Notes:
#>    • The error-correction coefficient (EcmRes) is -1.053; it is negative and its magnitude exceeds 1. This indicates overshooting in the error-correction component. Assess dynamic stability using the full lag structure. 
#> 
#> 

# Setting max lag instead of default value [4]
ecm(maxlag = 2, mode = "grid_custom")
#> Optimal lags for each variable ( AIC ):
#> 
#> DriversKilled: 1, PetrolPrice_POS: 0, PetrolPrice_NEG: 0, drivers: 1 
#> 
#> 
#> Call:
#> ecm(maxlag = 2, mode = "grid_custom")
#> 
#> Coefficients:
#>          (Intercept)                EcmRes    L1.d.DriversKilled  
#>            1.688e+00            -1.053e+00             5.880e-02  
#> L0.d.PetrolPrice_POS  L0.d.PetrolPrice_NEG          L0.d.drivers  
#>           -2.285e+02             9.629e+02             8.138e-02  
#>         L1.d.drivers                   law                 trend  
#>            7.649e-03             3.816e+00            -9.604e-03  
#> 
#> 
#> Notes:
#>    • The error-correction coefficient (EcmRes) is -1.053; it is negative and its magnitude exceeds 1. This indicates overshooting in the error-correction component. Assess dynamic stability using the full lag structure. 
#> 
#> 

# Using another criterion for finding the best lag
ecm(criterion = "HQ", mode = "grid_custom")
#> Optimal lags for each variable ( HQ ):
#> 
#> DriversKilled: 1, PetrolPrice_POS: 0, PetrolPrice_NEG: 0, drivers: 0 
#> 
#> 
#> Call:
#> ecm(mode = "grid_custom", criterion = "HQ")
#> 
#> Coefficients:
#>          (Intercept)                EcmRes    L1.d.DriversKilled  
#>            1.760e+00            -1.122e+00             1.317e-01  
#> L0.d.PetrolPrice_POS  L0.d.PetrolPrice_NEG          L0.d.drivers  
#>           -2.577e+02             1.038e+03             8.092e-02  
#>                  law                 trend  
#>            3.896e+00            -9.601e-03  
#> 
#> 
#> Notes:
#>    • The error-correction coefficient (EcmRes) is -1.122; it is negative and its magnitude exceeds 1. This indicates overshooting in the error-correction component. Assess dynamic stability using the full lag structure. 
#> 
#> 

# For using different lag values for positive and negative decompositions
# Setting the same lags for positive and negative decompositions
kardl_set(different_asym_lag = FALSE)

diffAsymLags <- ecm(mode = "grid_custom")
kardl_extract(diffAsymLags, "opt_lag")
#>   DriversKilled PetrolPrice_POS PetrolPrice_NEG         drivers 
#>               1               0               0               1 

# Setting different lags for positive and negative decompositions
sameAsymLags <- ecm(different_asym_lag = TRUE, mode = "grid_custom")
kardl_extract(sameAsymLags, "opt_lag")
#>   DriversKilled PetrolPrice_POS PetrolPrice_NEG         drivers 
#>               1               0               0               1 

# Setting the prefixes and suffixes for nonlinear variables
kardl_reset()
kardl_set(
  asym_prefix = c("asyP_", "asyN_"),
  asym_suffix = c("_PP", "_NN")
)
customizedNames <- ecm(DriversKilled ~ PetrolPrice + drivers +
  asym(PetrolPrice), Seatbelts)
customizedNames
#> Optimal lags for each variable ( AIC ):
#> 
#> DriversKilled: 1, asyP_PetrolPrice_PP: 0, asyN_PetrolPrice_NN: 0, drivers: 1 
#> 
#> 
#> Call:
#> ecm(formula = DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice), 
#>     data = Seatbelts)
#> 
#> Coefficients:
#>              (Intercept)                    EcmRes        L1.d.DriversKilled  
#>                1.483e+00                -1.039e+00                 5.249e-02  
#> L0.d.asyP_PetrolPrice_PP  L0.d.asyN_PetrolPrice_NN              L0.d.drivers  
#>               -2.899e+02                 1.210e+03                 8.119e-02  
#>             L1.d.drivers  
#>                7.827e-03  
#> 
#> 
#> Notes:
#>    • The error-correction coefficient (EcmRes) is -1.039; it is negative and its magnitude exceeds 1. This indicates overshooting in the error-correction component. Assess dynamic stability using the full lag structure. 
#> 
#> 
```
