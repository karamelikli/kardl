# Compute Dynamic Multipliers for KARDL Models

**\[superseded\]**

Computes cumulative dynamic multipliers from fitted KARDL models. The
method supports linear, asymmetric, and mixed asymmetric specifications
estimated using the
[`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md)
framework. Dynamic multipliers can be computed from objects of class
`kardl_lm` as well as from long-run representations obtained via
[`kardl_longrun()`](https://karamelikli.github.io/kardl/reference/kardl_longrun.md),
using the corresponding S3 methods.

## Usage

``` r
mplier(kardl_model, horizon = 80, min_prob = 0, ...)
```

## Arguments

- kardl_model:

  An object of class `kardl_lm` or `kardl_longrun`, representing a
  fitted KARDL model or its long-run representation.

- horizon:

  Non-negative integer. Last response period to compute; output includes
  periods `0:horizon` (`horizon + 1` rows). The default is `80`
  observation periods, retained for compatibility. It is a fixed
  computational window, not a convergence criterion. Choose an explicit
  horizon for the data frequency and question, and extend it to assess
  convergence for persistent fitted dynamics.

- min_prob:

  Numeric. Minimum p-value threshold for including coefficients in the
  calculation. Coefficients with p-values above this threshold will be
  set to zero. Default is `0` (no threshold). This parameter allows
  users to control the inclusion of coefficients in the calculation
  based on their statistical significance. Setting a threshold can help
  focus the analysis on more relevant variables, but it may also exclude
  potentially important effects if set too stringently.

- ...:

  Additional arguments (currently not used).

## Value

A list of class `kardl_mplier` containing:

- **mpsi**: Matrix of cumulative dynamic multipliers.

- **omega**: Vector of omega coefficients (persistence structure).

- **lambda**: Matrix of short-run dynamic coefficients.

- **horizon**: Last response period computed.

- **vars**: Extracted model variable structure.

## Details

For a two-stage
[`ecm()`](https://karamelikli.github.io/kardl/reference/ecm.md) fit, the
error-correction residual is expanded using the stored first-stage
regression and the fitted adjustment coefficient. The resulting paths
describe that fitted two-stage ECM; `min_prob` must be zero for these
objects. The negative-component path reports the response to a unit
decrease; `_dif` is the positive path plus this signed negative path. No
interval inference is performed by `mplier()`.

Horizon length depends on persistence as well as lag order. For the
stable model \\y_t = \phi y\_{t-1} + (1-\phi)x_t + u_t\\, a permanent
unit increase in \\x\\ from period zero has response \\m_h =
1-\phi^{h+1}\\ and long-run limit one. At \\\phi=0.99\\, about 44.3
percent of the adjustment remains at period 80; at \\\phi=0.5\\ the
remaining gap is negligible. Thus even a first-order model can require a
long horizon. A longer horizon cannot make unstable dynamics converge.
Periods follow the observation frequency: 12 periods are one year for
monthly observations and three years for quarterly data.

The asymmetry structure is determined internally:

- Variables in `extracted_info$asym_short_vars` are treated as
  asymmetric in the short run.

- Variables in `extracted_info$asym_long_vars` are treated as asymmetric
  in the long run.

This allows four possible configurations:

- **LL**: Linear in both short-run and long-run

- **NN**: Asymmetric in both short-run and long-run

- **SA**: Short-run linear, long-run asymmetric

- **AS**: Short-run asymmetric, long-run linear

When a component is linear, the same coefficient path is used for both
positive and negative changes. When asymmetric, separate positive and
negative effects are computed.

The `mplier` function computes dynamic multipliers based on the
coefficients and lag structure of a model estimated using the `kardl`
package. The function extracts necessary information from the model,
such as coefficients, lag structure, and variable names, to compute the
dynamic multipliers. It calculates the short-run coefficients, Lambda
values, and omega values based on the model's parameters and lag
structure. The output includes a matrix of dynamic multipliers (mpsi),
which can be used for further analysis or visualization. The dynamic
multipliers provide insight into how changes in the independent
variables affect the dependent variable over time, allowing for a deeper
understanding of the relationships captured by the model. The function
also allows users to set a minimum p-value threshold for including
coefficients in the calculation, providing flexibility in focusing on
statistically significant effects.

For each component, let \\g_h\\ be the level response to a one-period
unit change in that component, holding the conditioning paths fixed. The
level-form distributed-lag coefficients \\\lambda_h\\ and autoregressive
coefficients \\\omega_j\\ give \$\$g_h = \lambda_h +
\sum\_{j=1}^{\min(h,p_y)} \omega_j g\_{h-j}, \qquad M_h =
\sum\_{s=0}^{h} g_s.\$\$ Here \\p_y\\ is the number of level-form
dependent lags, \\\lambda_h=0\\ beyond the distributed-lag order, and
the autoregressive sum is empty at \\h=0\\. The implementation first
computes \\g_h\\, then cumulatively sums it to obtain the
permanent-unit-change response \\M_h\\. This distinguishes the impulse
recursion from the cumulative path returned to users.

For asymmetric regressors, the positive path is \\M_h^+\\; the displayed
negative path is \\-M_h^-\\, the response to a unit decrease. The `_dif`
path equals \\M_h^+-M_h^-\\. Stable unfiltered dynamics and a
well-defined normalization are needed for the derivative paths to
converge to their corresponding long-run slopes. Coefficient filtering
through `min_prob` changes the fitted polynomial and is not justified by
the cited theory as a general inference procedure.

## Conditional paths and identification

These paths propagate a specified regressor change through the fitted
equation, holding the other conditioning paths fixed. They are not
identified structural shock responses by default. A policy-rate
regressor or its signed partial sums do not supply an exogenous
monetary-policy shock. A causal interpretation requires a separate
defended identification design; the package does not provide an
instrumental-variable or jointly identified structural system. See the
scope section of
[`kardl`](https://karamelikli.github.io/kardl/reference/kardl.md).

## Methodological basis

Shin, Yu, and Greenwood-Nimmo (2014) develop asymmetric dynamic
multipliers and their long-run limits in the NARDL framework. The
recursion and sign convention above explain how this function represents
those quantities. The two-stage
[`ecm()`](https://karamelikli.github.io/kardl/reference/ecm.md)
extension expands its stored generated residual; it returns paths for
that fitted equation and does not transfer unrestricted bounds
distributions or bootstrap coverage to it.

## References

Shin, Y., Yu, B., and Greenwood-Nimmo, M. (2014). Modelling asymmetric
cointegration and dynamic multipliers in a nonlinear ARDL framework. In
R. C. Sickles and W. C. Horrace (eds.), *Festschrift in Honor of Peter
Schmidt: Econometric Methods and Applications*, pp. 281–314. Springer.
[doi:10.1007/978-1-4899-8008-3_9](https://doi.org/10.1007/978-1-4899-8008-3_9)
.

## See also

[`bootstrap`](https://karamelikli.github.io/kardl/reference/bootstrap.md)

## Examples

``` r

# This example demonstrates how to use the mplier function to calculate
# dynamic multipliers from a model estimated using the kardl package.
# The example includes fitting a model with the kardl function,
# calculating the multipliers, and visualizing the results using both
# base R plotting and ggplot2.

# Calculating dynamic multipliers for a linear model in short and long run
# (NN)

kardl_model <- kardl(DriversKilled ~ PetrolPrice, Seatbelts)
m <- mplier(kardl_model, 40)
head(m$mpsi)
#>      h PetrolPrice_POS PetrolPrice_NEG PetrolPrice_dif
#> [1,] 0       -490.8080        490.8080               0
#> [2,] 1       -721.1955        721.1955               0
#> [3,] 2       -794.5612        794.5612               0
#> [4,] 3       -806.3901        806.3901               0
#> [5,] 4       -802.6589        802.6589               0
#> [6,] 5       -798.3919        798.3919               0
plot(m)


# Calculating dynamic multipliers for a model with
# Short-run linear, long-run asymmetric (SA)
kardl_model <- kardl(DriversKilled ~ lasym(PetrolPrice), Seatbelts)
m <- mplier(kardl_model, horizon = 40, min_prob = 0)
head(kardl_extract(m, "multipliers"))
#>      h PetrolPrice_POS PetrolPrice_NEG PetrolPrice_dif
#> [1,] 0       -395.0500        395.0500         0.00000
#> [2,] 1       -593.0817        506.8817       -86.20002
#> [3,] 2       -668.0545        531.3470      -136.70750
#> [4,] 3       -659.7015        502.3594      -157.34210
#> [5,] 4       -593.6678        436.4016      -157.26621
#> [6,] 5       -531.0524        388.2011      -142.85122
plot(m)


# Calculating dynamic multipliers for a model with
# Short-run asymmetric, long-run linear (AS)
kardl_model <- kardl(DriversKilled ~ sasym(PetrolPrice), Seatbelts)
m <- mplier(kardl_model, 40)
plot(m)


# Calculating dynamic multipliers for a model with
# asymmetric effects in both short and long run (NN)
kardl_model <- kardl(DriversKilled ~ asym(PetrolPrice) + drivers, Seatbelts)
m <- mplier(kardl_model, 40)
plot(m)
#> Warning: Multiple variables selected. Only the first one will be plotted.


# The multipliers matrix contains the cumulative dynamic multipliers for each
# variable and time horizon. The omega vector contains the persistence
# structure of the model, while the lambda matrix contains the short-run
# dynamic coefficients. You can inspect these components to understand the
# dynamics captured by the model.

head(kardl_extract(m, "multipliers"))
#>      h drivers_POS drivers_NEG drivers_dif PetrolPrice_POS PetrolPrice_NEG
#> [1,] 0  0.07814436 -0.07814436           0     -283.148538    -1172.694364
#> [2,] 1  0.08894958 -0.08894958           0      -24.694623        8.116859
#> [3,] 2  0.07452635 -0.07452635           0       -6.876406       84.849854
#> [4,] 3  0.07372508 -0.07372508           0      -16.390854       41.256389
#> [5,] 4  0.07426117 -0.07426117           0      -17.332576       37.131221
#> [6,] 5  0.07430640 -0.07430640           0      -16.989924       38.706236
#>      PetrolPrice_dif
#> [1,]     -1455.84290
#> [2,]       -16.57776
#> [3,]        77.97345
#> [4,]        24.86554
#> [5,]        19.79864
#> [6,]        21.71631
head(kardl_extract(m, "omega"))
#> [1]  0.02660202 -0.03864692
head(kardl_extract(m, "lambda"))
#>       drivers_POS  drivers_NEG PetrolPrice_POS PetrolPrice_NEG
#> [1,]  0.078144356  0.078144356       -283.1485        1172.694
#> [2,]  0.008726426  0.008726426        265.9862       -1212.007
#> [3,] -0.011690630 -0.011690630          0.0000           0.000
#> [4,]  0.000000000  0.000000000          0.0000           0.000
#> [5,]  0.000000000  0.000000000          0.0000           0.000
#> [6,]  0.000000000  0.000000000          0.0000           0.000

# For plotting specific variables, you can specify them in the plot
# function. For example, to plot the multipliers for the variable "drivers":

plot(m, variable = "drivers", title = "Dynamic Multipliers for drivers")


# To plot the multipliers for the variable "PetrolPrice" without a title,
# you can use:
plot(m, variable = "PetrolPrice", title = "")

```
