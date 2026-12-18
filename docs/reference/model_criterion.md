# Model Selection Criteria

**\[superseded\]**

Computes a model selection criterion (AIC, BIC, AICc, HQ, or AdjR2) or
applies a user-defined function to evaluate a statistical model.

## Usage

``` r
model_criterion(lm_model, cr, ...)
```

## Arguments

- lm_model:

  A fitted single-response linear model of class `lm` or an inheriting
  class such as `kardl_lm`.

- cr:

  A character string specifying the criterion to compute. Options are
  `"AIC"`, `"BIC"`, `"AICc"`,`"HQ"` and `"AdjR2"`. Alternatively, a
  user-defined function can be provided. See details below for more
  information on using custom criteria.

- ...:

  Additional arguments passed to the user-defined criterion function if
  `cr` is a function.

## Value

The selected score. AIC/BIC/HQ and AICc use the documented
per-observation scaling; AdjR2 is negative adjusted R-squared. AICc
returns `Inf` when \\n \leq K+1\\.

## Details

This function returns model selection criteria used to compare the
quality of different models. All criteria are defined such that **lower
values indicate better models** (i.e., the goal is minimization).

If you wish to compare models using a maximization approach (e.g.,
log-likelihood), you can multiply the result by `-1`.

Note: The predefined string options (e.g., `"AIC"`) are **not** the same
as the built-in R functions [`AIC()`](https://rdrr.io/r/stats/AIC.html)
or [`BIC()`](https://rdrr.io/r/stats/AIC.html). AIC/BIC/HQ retain the
package's legacy regression-coefficient count (excluding residual
variance); they are not
[`stats::AIC()`](https://rdrr.io/r/stats/AIC.html)/n or
[`stats::BIC()`](https://rdrr.io/r/stats/AIC.html)/n. AICc instead uses
the Gaussian likelihood parameter count \\K\\, including residual
variance, and divides the complete corrected criterion by
`stats::nobs(lm_model)`. Dividing by sample size does not justify
comparing different response observations. Lag candidates can lose
different initial rows. For a conventional likelihood comparison,
explicitly construct candidates on the same response rows.
`kardl(selection_sample = "common")` can construct a shared response
sample for its supported automatic OLS searches; this standalone scoring
function does not align supplied models. AICc is a Gaussian linear-model
score, not a guarantee of finite-sample validity for selected dynamic or
heteroskedastic models.

The function returns:

- **"AIC"**: \\ \frac{2k - 2\ell}{n} \\ Akaike Information Criterion
  divided by `n`.

- **"BIC"**: \\ \frac{\log(n) \cdot k - 2\ell}{n} \\ Bayesian
  Information Criterion divided by `n`.

- **"AICc"**: \\(-2\ell+2K+2K(K+1)/(n-K-1))/n\\. The entire correction
  is divided by \\n\\; \\K\\ is the `df` attribute of
  `logLik(lm_model)`. Undefined corrections with \\n \leq K+1\\ have
  score `Inf`.

- **"HQ"**: \\ \frac{2 \log(\log(n)) \cdot k - 2\ell}{n} \\ Hannan-Quinn
  Criterion divided by `n`.

- **"AdjR2"**: Adjusted R-squared, computed as
  `summary(lm_model)$adj.r.squared`. In this case, higher values
  indicate better models, but the function still returns the negative of
  the adjusted R-squared for consistency with the minimization approach
  of the other criteria.

where:

- \\k\\ is the number of parameters,

- \\n\\ is the sample size,

- \\\ell\\ is the log-likelihood of the model.

If `cr` is a function, it is called with the fitted model and any
additional arguments passed through `...`.

## References

Hurvich CM, Tsai CL (1989). Regression and time series model selection
in small samples. Biometrika, 76(2), 297–307.
[doi:10.1093/biomet/76.2.297](https://doi.org/10.1093/biomet/76.2.297) .
See also [`stats::AIC`](https://rdrr.io/r/stats/AIC.html) for the
same-data comparison requirement.

## See also

[`kardl`](https://karamelikli.github.io/kardl/reference/kardl.md)

## Examples

``` r

# Example usage of model_criterion function with a simple linear model
mylm <- lm(mpg ~ wt + hp, data = mtcars)
model_criterion(mylm, AIC)
#> [1] 156.6523
model_criterion(mylm, "AIC")
#> 'log Lik.' 4.832886 (df=4)

# Example usage of model_criterion function with a kardl model
kardl_model <- kardl(
  DriversKilled ~ PetrolPrice + drivers + asym(PetrolPrice) +
    deterministic(law) + trend,
  Seatbelts,
  mode = c(1, 2, 3, 0)
)

# Using AIC as the kardl package's built-in criterion function which is
# different from the base R AIC function.
model_criterion(kardl_model, "AIC")
#> 'log Lik.' 7.802762 (df=17)

# Using the base R AIC function directly on the fitted model object
model_criterion(kardl_model, AIC)
#> [1] 1461.117
# Using the base R AIC function outside of model_criterion to compute AIC for
#  the fitted model
AIC(kardl_model)
#> [1] 1461.117

# Using BIC as the criterion for the kardl model which is different from the
# base R BIC function.
model_criterion(kardl_model, "BIC")
#> 'log Lik.' 8.079221 (df=17)

# Using a custom criterion function that divides AIC by the sample size
my_cr_fun <- function(mod, ...) {
  AIC(mod) / length(mod$model[[1]])
}
model_criterion(kardl_model, my_cr_fun)
#> [1] 7.813457
```
