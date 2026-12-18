# kardl: Make Symmetric and Asymmetric ARDL Estimations

Implements estimation procedures for Autoregressive Distributed Lag
(ARDL) and Nonlinear ARDL (NARDL) models, which allow researchers to
investigate both short- and long-run relationships in time series data
under mixed orders of integration. The package supports simultaneous
modeling of symmetric and asymmetric regressors, flexible treatment of
short-run and long-run asymmetries, and automated equation handling. It
includes several cointegration testing approaches such as the
Pesaran-Shin-Smith F and auxiliary t bounds statistics, with Narayan
finite-sample F critical values. Methodological foundations are provided
in Pesaran, Shin, and Smith (2001)
[doi:10.1002/jae.616](https://doi.org/10.1002/jae.616) and Shin, Yu, and
Greenwood-Nimmo (2014)
[doi:10.1007/978-1-4899-8008-3_9](https://doi.org/10.1007/978-1-4899-8008-3_9)
.

## Methods and references

- Estimation:

  [`kardl`](https://karamelikli.github.io/kardl/reference/kardl.md)
  connects linear ARDL, unrestricted conditional ECM, and partial-sum
  NARDL specifications to their sources.

- Two-stage ECM:

  [`ecm`](https://karamelikli.github.io/kardl/reference/ecm.md) gives
  the separate residual-based estimation background and its inference
  limits.

- Bounds evidence:

  [`pssf`](https://karamelikli.github.io/kardl/reference/pssf.md),
  [`psst`](https://karamelikli.github.io/kardl/reference/psst.md), and
  [`narayan`](https://karamelikli.github.io/kardl/reference/narayan.md)
  identify statistics and asymptotic/finite-sample tables.

- Long-run and dynamic effects:

  [`kardl_longrun`](https://karamelikli.github.io/kardl/reference/kardl_longrun.md)
  documents normalization and the delta method;
  [`mplier`](https://karamelikli.github.io/kardl/reference/mplier.md)
  documents response recursion and the signed negative path.

- Symmetry and uncertainty:

  [`symmetrytest`](https://karamelikli.github.io/kardl/reference/symmetrytest.md)
  documents coefficient restrictions;
  [`bootstrap`](https://karamelikli.github.io/kardl/reference/bootstrap.md)
  documents conditional residual resampling and pointwise percentile
  intervals.

The references are linked to the procedures they describe. They do not
validate every package option or replace specification checks.

## Scope and empirical limits

[`kardl`](https://karamelikli.github.io/kardl/reference/kardl.md)
documents the conditional single-equation assumptions,
integration/deterministic choices, stability, breaks, high-dimensional
search limits, and absence of structural shock identification or
heavy-tail robust estimation.
[`mplier`](https://karamelikli.github.io/kardl/reference/mplier.md)
returns conditional regressor-change paths;
[`bootstrap`](https://karamelikli.github.io/kardl/reference/bootstrap.md)
describes its independent homoskedastic residual-resampling assumptions.
These facilities do not validate a causal design, arbitrary covariance
changes, or a forecasting exercise.

## See also

Useful links:

- <https://karamelikli.github.io/kardl/>

- <https://github.com/karamelikli/kardl>

- Report bugs at <https://github.com/karamelikli/kardl/issues>

## Author

**Maintainer**: Huseyin karamelikli <hakperest@gmail.com>
([ORCID](https://orcid.org/0000-0001-7622-0972))

Authors:

- Huseyin karamelikli <hakperest@gmail.com>
  ([ORCID](https://orcid.org/0000-0001-7622-0972))

- Huseyin Utku Demir ([ORCID](https://orcid.org/0000-0002-9140-0362))
