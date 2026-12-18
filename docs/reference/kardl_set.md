# Set kardl Package Options

**\[experimental\]**

This function allows users to set options for the kardl package. Users
can specify named arguments to set options or call the function without
arguments to retrieve all current settings.

## Usage

``` r
kardl_set(...)
```

## Arguments

- ...:

  Named arguments corresponding to the options to be set. Valid option
  names include those defined in the kardl package settings.

## Value

If no arguments are provided, returns all options as a list. If named
arguments are provided, sets those options and returns the updated list.

## Lag and difference notation

Set `lag_notation` to one of the following case-sensitive values. The
setting is read when a fitted model or summary is printed, so it applies
to summaries made before the setting changed. It also applies to printed
long-run coefficients and bounds and symmetry hypotheses.

\| Setting \| First lag \| First difference \| Difference at t-1 \|
Difference at t-2 \| \| — \| — \| — \| — \| — \| \| `"kardl"` (default)
\| `L1.x` \| `L0.d.x` \| `L1.d.x` \| `L2.d.x` \| \| `"dynlm"` \|
`L(x, 1)` \| `d(x)` \| `L(d(x), 1)` \| `L(d(x), 2)` \| \| `"eviews"` \|
`x(-1)` \| `D(x)` \| `D(x(-1))` \| `D(x(-2))` \| \| `"stata"` \| `L.x`
\| `D.x` \| `LD.x` \| `L2D.x` \| \| `"math"` \| `x[t-1]` \|
\\\Delta\mathrm{x\[t\]}\\ \| \\\Delta\mathrm{x\[t-1\]}\\ \|
\\\Delta\mathrm{x\[t-2\]}\\ \|

The styles follow [dynlm formula and coefficient
notation](https://cran.r-project.org/package=dynlm), [EViews expression
notation](https://www.eviews.com/help/helpintro.html) with uppercase
`D`, and [Stata time-series operator
syntax](https://www.stata.com/manuals/u.pdf) in its uppercase canonical
form. The mathematical style uses UTF-8 Greek capital delta (U+0394). In
non-UTF-8 locales it uses ASCII `D `, as in `D x[t-1]`. A lagged
difference is a first difference evaluated at an earlier time.

Printed coefficient labels retain asymmetric component names such as
`x_POS` and `x_NEG`. A supplied or ambiguous name keeps its original
label. The fitted formula, call, model matrix, and names returned by
[`coef()`](https://rdrr.io/r/stats/coef.html),
[`vcov()`](https://rdrr.io/r/stats/vcov.html), and
[`kardl_extract()`](https://karamelikli.github.io/kardl/reference/kardl_extract.md)
keep their fit-time form. With alternate styles, coefficient tables can
exceed `print_wrap` to keep each row aligned.

## See also

[`kardl_get`](https://karamelikli.github.io/kardl/reference/kardl_get.md),
[`kardl_reset`](https://karamelikli.github.io/kardl/reference/kardl_reset.md)

## Examples

``` r
# Get default options
kardl_get("maxlag", "mode")
#> $maxlag
#> [1] 4
#> 
#> $mode
#> [1] "quick"
#> 
# Set options
kardl_set(maxlag = 5, mode = "grid")
# Get specific options
kardl_get("maxlag", "mode")
#> $maxlag
#> [1] 5
#> 
#> $mode
#> [1] "grid"
#> 

# To have the updated settings available in the global environment, assign
# the output to a variable:
my_settings <- kardl_set(
  long_coef = "LongRun_{var_name}",
  short_coef = "ShortRun_{var_name}"
)
# Now my_settings contains the updated settings, and the kardl package
# will use these settings for subsequent operations.
my_settings$long_coef
#> [1] "LongRun_{var_name}"
my_settings$maxlag
#> [1] 5

# Demonstrate setting print_wrap option
kardl_set(print_wrap = 80L)

# Reset to defaults after demonstrating custom settings
kardl_reset()

# Change notation after fitting and summarizing
fit <- kardl(DriversKilled ~ PetrolPrice, Seatbelts, mode = c(1, 2))
fit_summary <- summary(fit)
kardl_set(lag_notation = "dynlm")
print(fit)
#> Optimal lags for each variable ( AIC ):
#> 
#> DriversKilled: 1, PetrolPrice: 2 
#> 
#> 
#> Call:
#> kardl(formula = DriversKilled ~ PetrolPrice, data = Seatbelts, 
#>     mode = c(1, 2))
#> 
#> Coefficients:
#>            (Intercept)     L(DriversKilled, 1)       L(PetrolPrice, 1)  
#>               103.6207                 -0.5048               -398.8766  
#> L(d(DriversKilled), 1)          d(PetrolPrice)    L(d(PetrolPrice), 1)  
#>                 0.1540               -541.8266               -337.9085  
#>   L(d(PetrolPrice), 2)  
#>               206.3770  
#> 
kardl_set(lag_notation = "math")
print(fit_summary)
#> 
#> Call:
#> kardl(formula = DriversKilled ~ PetrolPrice, data = Seatbelts, 
#>     mode = c(1, 2))
#> 
#> Residuals:
#>     Min      1Q  Median      3Q     Max 
#> -48.645 -13.758  -2.359  13.550  58.315 
#> 
#> Coefficients:
#>                       Estimate Std. Error t value Pr(>|t|)    
#> (Intercept)          103.62065   19.27704   5.375 2.32e-07 ***
#> DriversKilled[t-1]    -0.50479    0.06923  -7.291 9.09e-12 ***
#> PetrolPrice[t-1]    -398.87661  134.28184  -2.970  0.00337 ** 
#> ΔDriversKilled[t-1]    0.15403    0.07365   2.091  0.03789 *  
#> ΔPetrolPrice[t]     -541.82661  464.91667  -1.165  0.24537    
#> ΔPetrolPrice[t-1]   -337.90853  443.44094  -0.762  0.44704    
#> ΔPetrolPrice[t-2]    206.37701  466.94409   0.442  0.65903    
#> ---
#> Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
#> 
#> Residual standard error: 19.47 on 182 degrees of freedom
#>   (3 observations deleted due to missingness)
#> Multiple R-squared:  0.2406, Adjusted R-squared:  0.2156 
#> F-statistic: 9.611 on 6 and 182 DF,  p-value: 3.516e-09
#> 
kardl_reset()
```
