# Bootstrap Confidence Intervals for Dynamic Multipliers

**\[experimental\]**

This function computes bootstrap confidence intervals (CI) for dynamic
multipliers of a specified variable in a model estimated using the
`kardl` package. The bootstrap method generates resampled datasets to
estimate the variability of the dynamic multipliers, providing upper and
lower bounds for the confidence interval.

## Usage

``` r
bootstrap(
  kardl_model,
  horizon = 80,
  replications = 100,
  level = 95,
  min_prob = 0,
  seed = NULL,
  ...
)
```

## Arguments

- kardl_model:

  An object of class `kardl_lm` or `kardl_longrun` produced by the
  [`kardl`](https://karamelikli.github.io/kardl/reference/kardl.md) or
  [`kardl_longrun`](https://karamelikli.github.io/kardl/reference/kardl_longrun.md)
  functions. This object provides the model information used to compute
  the dynamic multipliers.

- horizon:

  Non-negative integer. Last response period to compute; includes
  periods `0:horizon`. Default is `80` observation periods, matching
  [`mplier`](https://karamelikli.github.io/kardl/reference/mplier.md).
  This fixed window does not guarantee convergence; choose it for the
  data frequency and question, and extend it when assessing persistent
  dynamics.

- replications:

  An integer indicating the number of bootstrap replications to perform.
  Higher values reduce resampling Monte Carlo error and increase
  computational time; nominal coverage is not guaranteed. Must be at
  least 2. Default is `100`, retained for compatibility; use at least
  1,000 for reported interval inference.

- level:

  A numeric value specifying the nominal confidence level for the
  intervals, in percent (95 means 95 percent, not 0.95). Must be
  strictly between 0 and 100. Default is `95`.

- min_prob:

  Must be `0`. Coefficient filtering is unsupported for bootstrap
  inference; use the unfiltered fitted specification.

- seed:

  An optional integer to set the random seed for reproducibility of the
  bootstrap results. If not provided, the bootstrap will use the current
  random state.

- ...:

  Additional arguments (currently not used).

## Value

A list containing the following elements:

- **mpsi**: A data frame containing the dynamic multiplier estimates
  along with their upper and lower confidence intervals for each
  variable and time horizon.

- **level**: The confidence level used for the intervals (e.g 95).

- **horizon**: The horizon over which the multipliers were computed
  (e.g., 40).

- **vars**: A list of variable information extracted from the model,
  including dependent variable, independent variables, asymmetric
  variables, and deterministic terms.

- **replications**: Requested replication count; see `bootstrap_info`
  for the number actually performed.

- **type**: A character string indicating the type of analysis, in this
  case "bootstrap".

- **draws**: Array (period, asymmetric variable, replication) containing
  the resampled signed multiplier differences.

- **bootstrap_info**: Resampling/interval method, targets, seed, elapsed
  seconds, sample rows, and successful/failed replication counts.

## Details

Bootstrap intervals currently require an unrestricted model fitted with
[`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md);
two-stage
[`ecm()`](https://karamelikli.github.io/kardl/reference/ecm.md) fits are
not supported. Point multipliers for two-stage ECMs remain available
through
[`mplier()`](https://karamelikli.github.io/kardl/reference/mplier.md).

The target for each regressor asymmetric in either run is its `_dif`
path: positive-unit response plus signed negative-unit response.
Equivalently, this is the positive multiplier derivative minus the
negative-component derivative. Intervals are for this signed difference,
not for each path, an absolute difference, a long-run ratio, or a
cointegration statistic.

The recursive residual bootstrap centers the fitted OLS residuals and
samples them independently with replacement. Each simulation starts from
the observed pre-sample dependent levels and propagates the fitted
difference equation. Regressor/partial-sum paths, intercept (if
present), trend, deterministic controls, estimation sample, and selected
lag structure are held fixed. Dependent levels and lagged differences
are rebuilt recursively; OLS then refits the same design specification,
without repeating lag selection. Pointwise percentile limits use
`stats::quantile(type = 7)` at the two tail probabilities implied by
`level`.

A bounds rejection does not rule out degenerate level relationships; see
the corresponding section of
[`pssf`](https://karamelikli.github.io/kardl/reference/pssf.md). These
multiplier intervals do not supply the extra regressor-level test or
bootstrap critical values for cointegration, and cannot identify a
missing long-run relation.

This conditional model-based procedure presumes suitable exogenous
conditioning regressors and independently distributed, homoskedastic
innovations. It does not supply a simultaneous band, account for
lag-selection uncertainty, or provide heteroskedasticity-robust
bootstrap cointegration testing. General residual/percentile bootstrap
principles are described by Davison and Hinkley (1997); that reference
is not a proof of coverage for every NARDL or near-unit-root
specification.

Only finite, full-rank, unweighted OLS fits without offsets and with a
contiguous estimation sample and complete initial dependent observations
are supported. A failed/non-finite replication aborts with its index;
failed draws are not discarded or retried. Purely symmetric models
return point paths without resampling/intervals (successful count zero).

## Recorded coverage limitation

A two-seed experiment uses 250 outer samples per seed/sample-size/truth
group, effective n = 80/200 and symmetric/asymmetric truths fitted with
full asymmetry, an intercept and fixed difference lags (1,0,0). For each
fit, 500 draws construct nominal 95 percent pointwise intervals at
horizons 0:24. At horizon 24, coverage ranges across seeds and truths
from 80.0 to 85.2 percent at n = 80 and 86.8 to 88.8 percent at n = 200.
For example, 80.0 percent has an unadjusted 95 percent Wilson Monte
Carlo interval of 74.6 to 84.5 percent. The all-25 intersection is 58.0
to 80.0 percent, a descriptive frequency rather than a simultaneous
confidence level. Paired stresses retain the original shocks, fixed lags
and bootstrap settings. A midpoint doubling of response-innovation
standard deviation gives horizon-24 coverage of 78.4 to 85.2 percent at
n = 80 and 86.8 to 88.0 at n = 200. With constant variance and slower
adjustment (-0.05 instead of -0.2), coverage is 62.4 to 68.0 percent and
61.2 to 80.8 percent, respectively. Long-run and impact slopes stay
fixed; the transient target is recomputed using (1 + adjustment)^h.
Every earlier baseline record reproduces exactly. The slower-adjustment
comparison retains all 641 unstable bootstrap refits among two million
refits; no unstable draw is discarded or retried. Sixteen selected
installed full-array comparisons and complete independent summary checks
support each paired study, not a second complete refit replay. These are
bounded stress results, not a general persistence/variance effect,
nominal-coverage guarantee, simultaneous band or robust correction.

More replications reduce resampling Monte Carlo error; they do not
establish nominal coverage. This records undercoverage in the recorded
Gaussian families, not a universal failure rate, calibrated correction
or empirical coverage. Worked examples retain 1,000 draws. The installed
validation note describes the design and evidence limits; locate it with
`system.file("VALIDATION.md", package = "kardl")`.

## Methodological basis

Shin, Yu, and Greenwood-Nimmo (2014) define the underlying asymmetric
multiplier quantities. Davison and Hinkley (1997) supply general
model-based residual resampling and percentile-interval principles. The
algorithm and scope above describe this package's specific
implementation; neither citation is a claim of validated coverage for
every specification.

## References

Shin, Y., Yu, B., and Greenwood-Nimmo, M. (2014). Modelling asymmetric
cointegration and dynamic multipliers in a nonlinear ARDL framework. In
R. C. Sickles and W. C. Horrace (eds.), *Festschrift in Honor of Peter
Schmidt: Econometric Methods and Applications*, pp. 281–314. Springer.
[doi:10.1007/978-1-4899-8008-3_9](https://doi.org/10.1007/978-1-4899-8008-3_9)
.

Davison, A. C. and Hinkley, D. V. (1997). *Bootstrap Methods and their
Application*. Cambridge University Press.
[doi:10.1017/CBO9780511802843](https://doi.org/10.1017/CBO9780511802843)
.

## See also

[`mplier`](https://karamelikli.github.io/kardl/reference/mplier.md) for
calculating dynamic multipliers

## Examples

``` r

# Example usage of the bootstrap function

# Fit a model using kardl
kardl_model <- kardl(
  DriversKilled ~ PetrolPrice + drivers + asy(PetrolPrice) +
    det(law) + trend,
  Seatbelts,
  mode = c(1, 2, 3, 0)
)

# API smoke example only: five draws are not enough for interval inference.
# Use at least 1,000 replications for reported results.
boot <- bootstrap(kardl_model,
  horizon = 40, level = 95, min_prob = 0,
  replications = 5, seed = 123L
)
# The boot object will include all plots for the specified variables
# Displaying the boot object provides an overview of its components.
names(boot)
#> [1] "mpsi"           "level"          "horizon"        "vars"          
#> [5] "replications"   "type"           "draws"          "bootstrap_info"

# Inspect the first few rows of the dynamic multiplier estimates.
head(kardl_extract(boot, "multipliers"))
#>   h PetrolPrice_POS PetrolPrice_NEG PetrolPrice_dif drivers_POS drivers_NEG
#> 1 0     -304.280928     -1061.52868     -1365.80961  0.07966293 -0.07966293
#> 2 1      -61.814753      -212.37870      -274.19345  0.08968203 -0.08968203
#> 3 2      201.223815       867.50746      1068.73128  0.07849161 -0.07849161
#> 4 3       -7.492109       898.32737       890.83526  0.07703254 -0.07703254
#> 5 4      -45.445132       -42.43396       -87.87909  0.07860427 -0.07860427
#> 6 5      -16.174940       -50.68350       -66.85844  0.07881651 -0.07881651
#>   drivers_dif PetrolPrice_CI_upper PetrolPrice_CI_lower
#> 1           0           -947.62411          -3663.67117
#> 2           0            770.62960          -1153.59567
#> 3           0           1925.83140          -1006.10813
#> 4           0           2893.22530             58.83221
#> 5           0             19.62062           -492.52658
#> 6           0             15.67611           -444.85803

summary(boot)
#> Summary of Dynamic Multipliers
#> Horizon: 40 
#> 
#>        h      PetrolPrice_POS   PetrolPrice_NEG    PetrolPrice_dif   
#>  Min.   : 0   Min.   :-304.28   Min.   :-1061.53   Min.   :-1365.81  
#>  1st Qu.:10   1st Qu.: -14.99   1st Qu.:   66.98   1st Qu.:   51.99  
#>  Median :20   Median : -14.99   Median :   66.98   Median :   51.99  
#>  Mean   :20   Mean   : -18.41   Mean   :   67.59   Mean   :   49.18  
#>  3rd Qu.:30   3rd Qu.: -14.99   3rd Qu.:   66.98   3rd Qu.:   51.99  
#>  Max.   :40   Max.   : 201.22   Max.   :  898.33   Max.   : 1068.73  
#>   drivers_POS       drivers_NEG        drivers_dif PetrolPrice_CI_upper
#>  Min.   :0.07703   Min.   :-0.08968   Min.   :0    Min.   :-947.6      
#>  1st Qu.:0.07860   1st Qu.:-0.07860   1st Qu.:0    1st Qu.: 134.0      
#>  Median :0.07860   Median :-0.07860   Median :0    Median : 134.0      
#>  Mean   :0.07886   Mean   :-0.07886   Mean   :0    Mean   : 230.1      
#>  3rd Qu.:0.07860   3rd Qu.:-0.07860   3rd Qu.:0    3rd Qu.: 134.0      
#>  Max.   :0.08968   Max.   :-0.07703   Max.   :0    Max.   :2893.2      
#>  PetrolPrice_CI_lower
#>  Min.   :-3663.67    
#>  1st Qu.:  -98.47    
#>  Median :  -98.47    
#>  Mean   : -247.84    
#>  3rd Qu.:  -98.47    
#>  Max.   :   58.83    

# Retrieve plots generated during the bootstrap process.
# Accessing all plots
plot(boot)
#> Warning: Multiple variables selected. Only the first one will be plotted.


# Accessing the plot for a specific variable by its name.
plot(boot, variable = "drivers")

plot(boot, variable = "PetrolPrice")


# You can also specify a title for the plot.
plot(boot,
  variable = "PetrolPrice",
  title = "Dynamic Multipliers for PetrolPrice"
)


# To remove the title from the plot, you can set the title argument
# to an empty string.
plot(boot, variable = "drivers", title = "")


library(magrittr)

# API smoke example only; increase replications for interval inference.
Seatbelts %>%
  kardl(DriversKilled ~ drivers + asym(PetrolPrice) + trend,
    maxlag = 2,
    data = .
  ) %>%
  bootstrap(replications = 5) %>%
  plot(variable = "PetrolPrice")
```
