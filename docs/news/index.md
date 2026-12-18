# Changelog

## kardl 2.1.0

### Tied asymmetric lags in quick search

- Fix `mode = "quick"` ignoring `different_asym_lag = FALSE`: positive
  and negative short-run branches now move together in every evaluated
  candidate, rather than potentially selecting unequal orders despite
  the requested tie.
- The default `different_asym_lag = TRUE` keeps its existing search and
  results. Grid searches, fixed-order estimation and symmetry-statistic
  formulas are unchanged. Tying branch orders still does not adjust
  inference for selection.

### Naming and display settings

- [`kardl_set()`](https://karamelikli.github.io/kardl/reference/kardl_set.md)
  supports custom naming templates for asymmetric terms and long- and
  short-run coefficients before fitting. Use `lag_notation` at any time
  to display fitted models and existing summaries in `"kardl"`
  (default), `"dynlm"`, `"eviews"`, `"stata"`, or `"math"` notation.
  [`coef()`](https://rdrr.io/r/stats/coef.html) retains the names
  assigned at fit time.

### Recorded variance and persistence limits for bootstrap intervals

- Bootstrap help, README, vignette and the installed validation note now
  report the paired variance and slower-adjustment coverage stresses.
  With adjustment -0.05, nominal 95% horizon-24 coverage is 62.4–68.0%
  at n=80 and 61.2–80.8% at n=200 in the recorded Gaussian family.
- Document the process-specific target, exact baseline reproduction,
  retained unstable refits and verification limits. More draws do not
  establish coverage; these results add no robust correction,
  simultaneous band or US validity.
- Documentation only: algorithm, defaults, returned values,
  dependencies, maintained tests and statistical-standard status
  classifications are unchanged.

### Bounded cross-implementation validation evidence

- The installed validation note and statistical-standard inventory now
  describe the fixed-version nardl comparison: four native
  fixed-mode/post-estimation matches plus four external constrained
  prepared-column refits.
- Zero component level-lag orders require explicit equality
  restrictions; external refits do not add native restriction or
  post-estimation support.
- G5.4b remains unfinished. The 123 annotation statuses are unchanged,
  and the extended revision-project evidence is not bundled as a
  maintained package test suite. Automatic searches, inference
  references, bootstrap uncertainty and native EViews are outside this
  comparison.
- This updates documentation only; no executable algorithm, default,
  dependency or maintained test changes.

### Explicit class boundary for fixed lag orders

- Fixed `mode` requires plain integer/double vectors with optional valid
  names. Factors, dates, date-times, durations and other classed objects
  now receive an explicit error before finite/whole-number arithmetic.
- Classed numeric vectors are consistently refused. In particular, named
  `AsIs` vectors could previously work while unnamed ones failed later;
  supply ordinary numeric lag counts after checking their meaning. No
  class or unit information is silently discarded.
- Valid plain named/unnamed integer/double fits and automatic modes
  retain their behavior. No lag-selection or estimation algorithm
  changes.

### Deliberate automatic-mode input validation

- Automatic `mode` requires one non-missing character name without
  dimensions: `"quick"`, `"grid"` or `"grid_custom"`. Multiple names,
  unknown names, and character matrices/arrays now receive specific
  guidance before lag selection.
- One-element matrices/arrays could previously be accepted accidentally;
  they are now explicitly refused. Numeric fixed-lag orders retain their
  rules.
- Valid scalar names, named scalar modes and NULL settings inheritance
  retain the same fits. This change does not modify any lag-selection
  algorithm.

### Deliberate fixed-lag input validation

- Named fixed lag vectors must specify each expected component exactly
  once. Missing, empty, duplicate and unknown names now give an
  informative error listing the expected names instead of a low-level
  missing-value failure.
- Empty, missing/nonfinite and matrix/array fixed orders are explicitly
  refused before fitting. Matrices could previously be accepted
  accidentally.
- Valid integer/double vectors, reordered names and existing
  value/length rules retain their behavior. Deterministic controls need
  no lag entry.

### Integer storage for fixed lag vectors

- Fixed `mode` vectors now accept R integer storage, including vectors
  returned by [`as.integer()`](https://rdrr.io/r/base/integer.html) or
  `:`. Valid integer orders were previously rejected solely because
  their storage type was not double.
- Existing length, whole-number, nonnegative and positive dependent-lag
  requirements remain in place. Whole-number double inputs keep their
  existing behavior; deterministic controls do not consume lag-vector
  slots.

### Bootstrap coverage evidence in user documentation

- Bootstrap help, README, vignette and the installed `VALIDATION.md` now
  report undercoverage in a two-seed fixed-lag Gaussian experiment. At
  horizon 24, nominal 95% pointwise coverage is 80.0–85.2% at n=80 and
  86.8–88.8% at n=200, across symmetric/asymmetric truths and seeds.
- The note distinguishes 500 draws in this bounded study from 1,000-draw
  worked examples. More draws reduce resampling Monte Carlo error; they
  do not establish nominal coverage or simultaneous confidence bands.
- This is a documentation update. No estimator, resampling algorithm,
  default, returned result or existing test is changed. Broader and
  empirical coverage remain unestablished.

### Bounds inference on unavailable fitted designs

- All F/t bounds routes now explicitly require a full-rank fitted design
  without aliased coefficients and positive residual degrees of freedom,
  including long-run representations. Previously psst could return a
  finite statistic from an aliased one-sided asymmetric fit, or NaN from
  a saturated fit, while F routes failed downstream.
- Errors give refitting guidance. No columns, sign thresholds or table k
  are changed automatically. Valid full-rank statistics and reference
  values are unchanged; passing the check does not validate calibration
  or weak support.

### Explicit common response samples for lag selection

- Added the fully named per-call `selection_sample = "common"` policy
  for quick, grid and custom-grid OLS searches. It uses complete cases
  of the maximum-lag union for every candidate and final refit,
  independently of batching. Existing `"candidate"` behavior remains the
  default.
- Lags, partial sums and trends are constructed before selecting
  response rows. Full histories and original row numbers remain
  available; sample rows, times, n and the lag ceiling are recorded in
  `est_info$selection_sample`. Missing rows remain temporal gaps.
- Common mode rejects fixed numeric lags and forwarded weights, offset,
  subset or na.action rather than silently misaligning them. In
  [`ecm()`](https://karamelikli.github.io/kardl/reference/ecm.md) the
  policy concerns its initial ARDL selection only. A common sample does
  not establish valid dynamics, robust inference or calibration.

### AICc correction and lag-selection scope

- Corrected AICc to divide the complete finite-sample correction by the
  observation count and include residual variance in the fitted
  likelihood parameter count. Undefined corrections (`n <= K + 1`)
  receive `Inf`; automatic searches report when no evaluated AICc
  candidate is eligible.
- The grid score table now shares the AICc calculation with the public
  criterion function. AICc values and selected lags can change. Existing
  AIC/BIC/HQ/adjusted-R2/custom score conventions are retained.
- Removed the claim that sample-size normalization validates comparisons
  across different response samples; conventional likelihood comparisons
  require the same response observations.

### Custom-criterion selection and regression contracts

- Fixed `grid_custom` selection for valid finite criterion scores above
  1,000,000. The initial best score is now infinite, so a change of
  score scale or offset does not prevent selecting a model.
- Added independent QR/analytic-gradient symmetry checks for full,
  partial, mixed and multiple asymmetric regressors, plus exact selected
  role/time accessors and custom-criterion selection checks.
- Replaced a smoke assertion that swallowed the unsupported Narayan
  case-I error with explicit numeric/character-case rejection checks.
  These targeted contracts do not establish exhaustive validation or
  statistical calibration.

### Symmetry documentation and generated help

- Clarified separate positive/negative lag choices, cumulative short-run
  symmetry restrictions and the omission of lag-selection uncertainty.
- Documented the implemented ratio-form long-run Wald restriction: its
  null is algebraically equivalent to the level-coefficient null when
  adjustment is nonzero, but nonlinear Wald statistics can differ in
  finite samples. No superiority in size/power is claimed; near-zero
  normalization is cautioned.
- Synchronized source help, README, vignette and website; removed
  unsupported comparative wording and blanket
  reliability/parallel-processing claims. Estimation, test statistics
  and executable examples are unchanged.

### Partial-sum bounds interpretation

- F/t bounds results now explain how partial-sum specifications
  determine table k and distinguish this lookup convention from NARDL
  calibration. Long-run component pairs count twice; short-run-only
  decomposition does not increase the level count. Statistics, tables
  and decisions are unchanged.
- Added independent restricted-regression checks for linear, full,
  long-run, short-run and mixed specifications. A limited null
  simulation in the revision materials demonstrates
  specification-dependent rejection rates; no universal calibration or
  automatic correction is claimed.

### Narayan table verification

- Checked all 2,112 finite-sample critical-value entries against the
  published Narayan appendix text; all agree, with no numerical changes.
  Added an independently extracted fixture and exhaustive case/k/n
  regression checks. Printed irregularities are preserved; this verifies
  transcription, not specification-specific calibration.

### PSS table verification

- Checked all 704 PSS asymptotic F/t critical-value entries against the
  published tables; all agree, with no numerical changes. Added an
  independently sourced fixture and exhaustive case/k lookup regression
  checks. The subsequent Narayan audit is recorded above.

### Statistical-validation annotations

- Audited the general/time-series srr annotations against their actual
  requirements and repository evidence. Unsupported claims now use TODO
  tags, including cross-implementation comparison, parameter recovery,
  broad input validation and chronological/missing-data checks.
- Added an installed audit inventory and validation scope note.
  Checklist completion is not certification or evidence of universal
  calibration; selected numerical checks and outstanding validation are
  distinguished.

### Deterministic cases in bounds tests

- Preserve compatible explicit PSS cases and reject incompatible fitted
  intercept/trend specifications, replacing silent case substitutions.
- PSS t bounds now reject restricted cases II/IV instead of relabelling
  them III/V. Automatic selection uses only the conventional I/III/V
  mapping; it does not select restricted hypotheses. Supplied
  `deterministic(trend)` controls require an explicit case; generated
  trends without intercepts are outside the implemented cases.

### Internal critical-value data

- Moved PSS F/t and Narayan F critical values into private
  `R/sysdata.rda` data. Added an auditable CSV and reproducible
  generation script under `data-raw/`, excluded from package builds.
  Supported lookup values and existing case aliases are preserved; no
  new statistical calibration is claimed.

### Grid search correctness

- `grid` now refits and returns the selected candidate. Previously its
  reported lag vector could describe a different model from its returned
  coefficients, residuals, formula, and observation/parameter counts.
- Tabulated `grid` mode now rejects function-valued criteria explicitly
  and directs users to `quick` or `grid_custom`.
- Both grid modes explicitly require `maxlag >= 2`, preserving their
  existing lag ranges. `maxlag = 1` now gives a useful error before an
  empty grid is constructed. Numeric lag vectors and quick mode keep
  their existing scope.

### Bootstrap inference

- Rebuilt residual resampling from the fitted unrestricted difference
  equation. Each draw starts from the same observed history, centers
  residuals, keeps regressors and selected lags fixed, and refits OLS
  with generated dependent lags. No-intercept models and deterministic
  controls use the fitted design.
- Pointwise type-7 percentile intervals now cover signed asymmetry
  contrasts for short-run-only, long-run-only, full, and mixed
  asymmetry, including multiple regressors and short horizons. Failed
  draws abort without retries.
- Added input/model checks, replication accounting, runtime/seed
  metadata, retained draws, and documented accessors. Two-stage ECMs,
  weighted/offset fits, noncontiguous samples, and coefficient filtering
  are unsupported.
- Clarified that these are conditional multiplier intervals, not
  simultaneous bands or heteroskedasticity-robust bootstrap
  cointegration tests. Paper and vignette examples now use 1,000
  replications with a recorded seed.

### Documentation

- Documented the conditional single-equation scope and lack of
  structural shock identification, together with integration, stability,
  break, heavy-tail, covariance, lag-selection, and high-dimensional
  search limitations. Multiplier paths are conditional regressor
  changes, not identified policy shocks by default. No new estimator or
  forecasting validation is claimed.

- Expanded degenerate-level-relationship guidance in bounds and
  bootstrap help, with a reproducible stationary-response
  counterexample. Joint F and dependent-level t rejections do not by
  themselves exclude degeneracy; multiplier intervals are not bootstrap
  cointegration tests.

- Added procedure-specific methodological references and
  source-to-method explanations throughout estimation, two-stage ECM,
  long-run/dynamic multipliers, symmetry, bounds, and bootstrap help.
  Clarified impulse versus cumulative recursion and retained inference
  limitations.

- Added advanced-vignette pointers for utility functions and a
  selected-variable symmetry example, keeping these details outside the
  paper’s main workflow.

- Reorganized the introduction vignette: argument overview first, then
  linear and asymmetric models, diagnostics/bounds, symmetry, and
  interpretation. Main results now use the paper’s fitted specification;
  alternative examples are grouped afterwards and use formula-first
  calls.

- Synchronized the README, corrected factory defaults/return-value
  references, retained the Seatbelts time index, and clarified search
  partitioning and one-variable plot calls. The documented long-run
  residual warning is visible.

- Replaced connecting lines between unordered lag specifications in the
  vignette with criterion-specific point panels and highlighted minima.

- Clarified that the retained multiplier/bootstrap horizon of 80 is a
  fixed window in observation periods, with output from 0 through the
  horizon. Added analytic fast/persistent adjustment examples and
  guidance for choosing an explicit horizon. Corrected bootstrap
  confidence-level help to 95.

- Qualified
  [`kardl::ecm()`](https://karamelikli.github.io/kardl/reference/ecm.md)
  and
  [`kardl::bootstrap()`](https://karamelikli.github.io/kardl/reference/bootstrap.md)
  in the paper and vignette to avoid ambiguity with functions from other
  packages. Exported names and S3 dispatch remain compatible.

### Formula syntax and settings

- Documented NULL inheritance, factory defaults, and explicit-argument
  precedence over
  [`kardl_set()`](https://karamelikli.github.io/kardl/reference/kardl_set.md)
  values.
- A bare `trend` now errors on a conflicting data column instead of
  silently discarding or reusing it. Use `deterministic(trend)` for a
  supplied fixed control; rename the column for dynamic use or alongside
  a generated trend.

### Bounds inference and documentation

- [`pssf()`](https://karamelikli.github.io/kardl/reference/pssf.md) and
  [`narayan()`](https://karamelikli.github.io/kardl/reference/narayan.md)
  now share the same F-statistic computation.
  `pssf(critical_values = "auto")` selects finite-sample or asymptotic
  critical values using [`nobs()`](https://rdrr.io/r/stats/nobs.html)
  and implemented table coverage. Explicit source selection is
  available; results report source and table sample size. Unsupported
  sample sizes/regressor counts are no longer silently capped.
- Bounds summaries distinguish rejection, non-rejection, and
  inconclusive regions, including boundary equality. Signed t
  comparisons use the negative rejection tail. Rejection is no longer
  described as automatically proving cointegration, and non-rejection
  does not assert its absence.
- [`psst()`](https://karamelikli.github.io/kardl/reference/psst.md) now
  rejects two-stage
  [`ecm()`](https://karamelikli.github.io/kardl/reference/ecm.md) fits,
  whose generated residual has not been validated for the PSS reference
  distribution used here. Use an unrestricted
  [`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md)
  fit for the implemented bounds sequence.
- Corrected Narayan terminology, removed unsupported uniqueness claims,
  and clarified the long-run symmetry alternative. Updated
  methodological DOI references and the two-stage ECM help/examples.

### Bug fixes

- Fixed dynamic multipliers for two-stage
  [`ecm()`](https://karamelikli.github.io/kardl/reference/ecm.md) fits
  by expanding the stored error-correction residual using the
  first-stage level regression.
  [`kardl_longrun()`](https://karamelikli.github.io/kardl/reference/kardl_longrun.md)
  now returns that regression’s long-run slopes and conventional
  covariance-based summaries for these fits.

- Multiplier recursion now handles zero lagged differences and horizons
  shorter than the fitted lag structure, preserves lag positions, and
  validates `horizon` and `min_prob`. Two-stage ECM multipliers require
  `min_prob = 0`. Bootstrap intervals for two-stage ECM fits now fail
  with explicit guidance to fit an unrestricted model with
  [`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md).

- Clarified the ECM adjustment note: a negative coefficient with
  magnitude above one indicates overshooting in that component;
  stability must be assessed using the full lag structure.

- Fitted
  [`kardl()`](https://karamelikli.github.io/kardl/reference/kardl.md)
  and [`ecm()`](https://karamelikli.github.io/kardl/reference/ecm.md)
  models now preserve the original estimation call in
  `est_info$original_call`. Printing a model or its summary displays
  that call instead of internal
  [`lm()`](https://rdrr.io/r/stats/lm.html) variable names. The internal
  `call` is retained for compatibility with model operations; resolved
  settings remain available in `args_info`.

## kardl 2.0.4

CRAN release: 2026-07-17

### Improvements

- Expanded S3 method support throughout the package. Functions including
  [`bootstrap()`](https://karamelikli.github.io/kardl/reference/bootstrap.md),
  [`kardl_longrun()`](https://karamelikli.github.io/kardl/reference/kardl_longrun.md),
  [`mplier()`](https://karamelikli.github.io/kardl/reference/mplier.md),
  [`narayan()`](https://karamelikli.github.io/kardl/reference/narayan.md),
  [`pssf()`](https://karamelikli.github.io/kardl/reference/pssf.md),
  [`psst()`](https://karamelikli.github.io/kardl/reference/psst.md), and
  [`symmetrytest()`](https://karamelikli.github.io/kardl/reference/symmetrytest.md)
  are now implemented as S3 methods for `kardl_lm` objects, with
  extended support for `kardl_longrun` objects where appropriate.
- The data for examples in the package has been updated to include a new
  dataset, `kardl_data`, which is now used in all examples and
  vignettes. This dataset provides a consistent basis for demonstrating
  the package’s functionality and ensures that users can easily
  replicate the examples.

## kardl 2.0.1

### New Features

- Added S3 methods for major `kardl` classes, improving integration with
  standard R workflows.

- Added [`summary()`](https://rdrr.io/r/base/summary.html) methods for:

  - `kardl_test`
  - `kardl_symmetric`

- Added dedicated print methods for:

  - `kardl_decision`
  - `kardl_mplier`

- Introduced the new generic accessor function
  [`kardl_extract()`](https://karamelikli.github.io/kardl/reference/kardl_extract.md)
  to retrieve documented components from `kardl` objects without relying
  on internal object structures.

- Added extraction methods for:

  - `kardl_mplier`
  - `kardl_symmetric`
  - `kardl_test_summary`

  allowing users to access multipliers, hypotheses, Wald test results,
  critical values, decisions, and other model components through a
  unified interface.

### Improvements

- Standardized object output across `kardl` classes using S3 methods.

- Improved consistency of hypothesis reporting and decision summaries
  for cointegration and symmetry tests.

- Enhanced printing of critical values, test statistics, and multiplier
  objects to better respect console width and improve readability.

``` r

  kardl(formula, data)
```

## kardl 1.3.2

### Changes in this version

- Renamed `combineVarTypes()` to
  [`parse_model_specs()`](https://karamelikli.github.io/kardl/reference/parse_model_specs.md).
  - **Lifecycle Update**: While previously internal,
    [`parse_model_specs()`](https://karamelikli.github.io/kardl/reference/parse_model_specs.md)
    is now exported to support developers using `kardl` as a dependency
    for their own packages.
- Refactored
  [`parse_model_specs()`](https://karamelikli.github.io/kardl/reference/parse_model_specs.md)
  (formerly `combineVarTypes`):
  - Several input validation and initial check procedures have been
    moved to the internal utility function `CheckInputs()`.
  - `CheckInputs()` remains an internal function and is not exported.

## kardl 1.3.1

CRAN release: 2026-04-30

### Changes in this version

- **autotest compliance:** Fixed errors and warnings in `autotest`
  example parsing (e.g., `subscript out of bounds`,
  `recursive indexing failed`). Updated example structures to be atomic
  and assignment-based, improving automated test generation and
  reproducibility.
- **seed argument added to bootstrap:** The
  [`bootstrap()`](https://karamelikli.github.io/kardl/reference/bootstrap.md)
  function now includes an optional `seed` argument, allowing users to
  set a random seed for reproducibility of bootstrap results.
- **kardl_reset updated:** The
  [`kardl_reset()`](https://karamelikli.github.io/kardl/reference/kardl_reset.md)
  function has been updated. Exclude argument is now optional and
  defaults to `NULL`, allowing users to reset all settings except those
  explicitly specified.
- **Print method improvements:** Standard output handling in print
  methods has been revised. Functions now rely on standard R messaging
  mechanisms instead of direct console output calls, improving
  compatibility with CRAN checks and allowing users to control output
  behavior more effectively.
- **Documentation fixes:** Corrected Rd syntax issues such as mismatched
  braces, non-ASCII characters, and inconsistent list environments
  (`\itemize{}` vs `\describe{}`). Improved clarity and consistency
  across help pages.
- **Examples refactored:** Rewrote examples to avoid fragile constructs
  such as chained pipelines (`%>%`) without proper imports, standalone
  expressions, and state-dependent workflows. Examples now follow a
  minimal and deterministic structure.
- **Function interface refinement:** Updated function signatures (e.g.,
  removal of nonstandard argument names such as `.`) to improve
  compatibility with automated tools and standard R practices.
- **Dependency handling:** Improved handling of suggested packages in
  examples using `@examplesIf`, ensuring optional dependencies (e.g.,
  `magrittr`, `dplyr`) do not break checks.
- **Minor fixes and cleanup:** General code cleanup, improved
  formatting, and consistency updates across the package.

## kardl 1.3.0

CRAN release: 2026-04-18

### Changes in this version

- **symmetry test:** The symmetry test has been updated to include a new
  method for calculating the test statistic, Chi-squared, in addition to
  the existing t-test method.
- **output update:** Colors in summary output have been removed to
  improve readability and ensure that the output is clear and accessible
  to all users, regardless of their display settings or preferences.
- **lower and upper limits of confidence intervals:** The lower and
  upper limits of confidence intervals in the summary output have been
  updated to be more accurate and reflective of the underlying data,
  providing users with more reliable information for inference.
- **settings update:** The settings for the model were added to kardl
  objects, allowing users to easily access and review the configuration
  of their models.

## kardl 1.2.1

### Changes in this version

- **Documentation update:** The documentation for psst, pssf, narayana,
  and ECM methods has been updated to include the delta method for
  long-term multipliers. This addition provides users with a more
  comprehensive understanding of the estimation process and the
  interpretation of long-term effects.
- **Rename variables names in mpliers:** The variable names in the
  multipliers function have been renamed to be more descriptive and
  consistent with the rest of the package. This change enhances
  readability and helps users better understand the output of the
  function.
- **Updating readme:** The README file has been updated to reflect the
  changes in the documentation and variable names, ensuring that users
  have access to the most current information about the package’s
  features and usage.

## kardl 1.2.0

### Changes in this version

- **t Upper value fixed:** The upper value of the bound for the t
  statistic in the [`summary()`](https://rdrr.io/r/base/summary.html)
  output has been corrected.
- **no intercept in ECM:** The error correction model (ECM) method has
  been updated to exclude the intercept term, improving the accuracy of
  the estimation.
- **ECM method updated:** The ECM method has been further refined to
  enhance estimation accuracy and better integrate with the new class
  structure.
- **Long-term multipliers:** Delta method for long-term multipliers has
  been added in the function’s documentation. The summary output now
  includes the long-term multipliers along with their standard errors
  and confidence intervals, providing users with more comprehensive
  information about the estimated effects.
- **Dynamic multipliers:** The dynamic multipliers are now available in
  all symmetric, asymmetric and, mixed models. All LL, NN, AS and SA
  models’ mplier are now available.

## kardl 1.1.0

CRAN release: 2026-03-09

### Changes in this version

- **Standard classes:** All tests and estimation routines have been
  rewritten to use standard R classes such as `htest`, `anova`, and
  `lm`. This improves compatibility with generic methods and downstream
  analyses.

- **Multipliers & bootstrap:** Added functionality to compute dynamic
  multipliers along with a bootstrap-based inference method, allowing
  more robust uncertainty quantification.

- **ECM method updated:** The error correction model (ECM) method has
  been modified to enhance estimation accuracy and better integrate with
  the new class structure.

- **Internal improvements:** Minor internal code improvements and
  documentation updates to support new features and maintain CRAN
  compliance.

- **Windows compatibility:** Fixed an issue where the
  [`summary()`](https://rdrr.io/r/base/summary.html) output was not
  fully compatible with Windows in earlier versions.

- **Documentation:** Updated documentation to reflect changes in
  function names and new features, ensuring clarity for users.

- **Examples:** Updated examples in the documentation to demonstrate the
  new features and changes in function usage.

- **Testing:** Added new unit tests to cover the new features and ensure
  the robustness of the package.

- **Performance:** Improved performance of the estimation routines,
  particularly for larger datasets, through optimized code and better
  use of R’s vectorized operations.

- **Error handling:** Enhanced error handling to provide more
  informative messages when users encounter issues with input data or
  function usage.

- **Vignettes:** Updated vignettes to include examples of the new
  features and to provide a comprehensive overview of the package’s
  capabilities.
