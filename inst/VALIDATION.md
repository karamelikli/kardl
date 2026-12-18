# Validation evidence and open requirements

Annotation inventory audited 23 October 2026 (Correction 26). `srr-audit.csv` records all 123 general/time-series
requirements in the consulted official rOpenSci checklists: 16 supported,
36 not applicable to the implemented scope, and 71 unfinished. These are
author assessments of repository evidence, not independent certification
or a claim that the package meets submission thresholds. Regression-category
standards and a complete external review are outside this annotation audit.

Sources: https://stats-devguide.ropensci.org/standards.html and the linked
rOpenSci statistical-software-review-book general/time-series checklists.
The official source snapshots, UTC download records and hashes are in the
revision project's `revision-evidence/srr-audit-sources/` directory. srr
1.0.0 is used to check the annotation syntax. Documentation and source
comparisons are distinguished from numerical cross-software comparisons.

Benchmark descriptions were synchronized on 24 October 2026 (Correction 65).
The historical status counts are unchanged; selected fitted-equation agreement
does not promote an unfinished standard or provide statistical certification.

## What the numerical checks establish

The source package's `tests/testthat/` includes:

- `test-bounds-deterministic-cases.R`: selected F restrictions independently
  compared with restricted OLS, explicit deterministic-case contracts and
  supported t cases.
- `test-partial-sum-bounds.R`: explicit level restrictions, k counts,
  independently calculated F/t statistics and visible calibration caveats
  for linear, full, long-run-only, short-run-only and mixed specifications.
- `test-grid-selection.R`: explicit fixed-lag enumeration checks for selected
  criteria/specifications, including returned-model consistency.
- `test-bootstrap-inference.R`: known-equation recursive simulations, refit
  checks, interpolation/percentile construction and selected input limits.
- `test-ecm-postestimation.R`: two-stage normalization/covariance and path
  comparisons for selected configurations.
- `test-multipliers.R`: same-seed reproduction, different-seed draws with
  unchanged point paths, and one machine-epsilon perturbation example.
- `test-critical-value-data.R`: internal-data migration/reconstruction and
  lookup checks. These confirm preservation of legacy entries. The separate
  `test-pss-published-tables.R` now checks all 704 PSS asymptotic entries
  against an independently sourced published reference.
- `test-narayan-published-tables.R`: all 2,112 finite-sample entries agree
  with the published appendix text, covering all 352 case/k/n matrices.
  Printed irregularities are retained. Cached PDF text was used; a visual
  reread and specification-specific calibration remain separate matters.

The revision project's `partial-sum-calibration/` experiment uses 2,000
paired Gaussian random-walk null samples per design, n=80/200, cases III/V,
fixed difference lag one, and linear/full/short-run-only specifications.
Independent QR statistics are checked against package fits for 36 samples.
At n=200, case III, full asymmetry, the PSS 5% upper-bound F rejection rate
is 7.25% (95% Wilson Monte Carlo interval 6.19%–8.47%), compared with 5.10%
for the linear design. Trend-case results differ. This is a single-seed,
restricted null experiment, not a calibration theorem, coverage/power study
or validation of every supported NARDL specification. Full results and
Monte Carlo intervals are retained; lookup values are not changed to fit them.

The maintained regression checks above support the named computations; they
are distinct from the extended studies and bounded cross-implementation
comparison below. A comprehensive cross-implementation benchmark, proof that
published critical values are free of errors or applicable to every
specification, exhaustive validation of every input/diagnostic, and an
accuracy/scaling guarantee for all specifications remain outside this evidence.
Different-seed small-replication intervals are not assumed identical or
calibrated.

## Bounded fixed-version cross-implementation comparison (Corrections 63–64)

This separate revision-project comparison uses installed nardl 0.1.6 and the
checked kardl 2.1.0 implementation. It is not a maintained cross-implementation
regression suite bundled with the package, and it adds no restriction feature.
Eight prespecified native nardl calls use two fixed seeds, raw sample sizes
240/480, independent Gaussian increments/innovations, a stable asymmetric
conditional equation and cases III/V. All eight selected equations and
outcomes are retained, without replacing data or forcing lag selection.

Four selected equations map directly to kardl fixed difference orders and
identical default response rows. Coefficients/full covariance, fitted values,
residuals/RSS, normalized long-run slopes and signed-contrast paths 0:24 agree
after explicit levels-to-UECM and trend-origin transformations. These are the
four native fixed-mode and public post-estimation comparisons.

The other four select zero component level-lag orders. A term b0*x[t] becomes
b0*x[t-1]+b0*dx[t], requiring equality of the UECM lagged-level and current-
increment coefficients. Explicit constrained refits of kardl-prepared columns,
using ordinary regression outside the API, reproduce these four equations.
They are not native fixed-mode/post-estimation matches or a package restriction
interface. Unrestricted covering fits are retained separately and have different
RSS; no significance or inference conclusion follows from that nesting.
Restricted long-run slopes/paths are calculated externally; no model object
is altered to bypass unsupported post-estimation.

Independent raw design and numerical basis transformations, KKT constrained
coefficients/covariance and alternative response recursions check the mappings.
Observed primary and independent absolute differences are below 1e-10 for
these equations. Native na.exclude fitted/residual accessors have leading
NA padding; the benchmark compares actual fitted rows and retains its initial
alignment failure. Version/source records, all outcomes, plans, generated data,
matrices and scripts remain in the surrounding revision project's
`revision-evidence/nardl-matched-benchmark/` and
`revision-evidence/nardl-constrained-mapping/`, not in the standalone package.
The installed note describes the evidence without requiring those files at
runtime. The current CSV points to those external project paths explicitly.

This does not compare automatic-search grids, bounds/symmetry reference
probabilities, bootstrap uncertainty or native EViews. It establishes neither
software superiority nor universal accuracy, statistical calibration or US
application adequacy. G5.4b remains unfinished: these selected extended
comparisons are not a bundled maintained cross-implementation suite, and
broader specification coverage remains open. All 123 annotation statuses
retain their historical classifications.

## Known-path bootstrap coverage experiment (Correction 47)

This extended revision-project experiment is separate from maintained
package regression tests. It uses DGP seeds 47261023/47261024 and 250 outer
samples per seed/sample-size/truth group, effective n=80/200 and independent
standard Gaussian regressor increments and dependent innovations. Both
truths have adjustment -0.2; long-run slopes are (0.6,0.6) or (0.6,0.9), and
impact slopes are (0.25,0.25) or (0.25,0.1). The dependent and regressor
levels initially equal zero. All models estimate an intercept and full
asymmetry with fixed difference lags (1,0,0), using original rows 3 through
n+2. The true extra lagged-difference coefficient is zero. The initial
(0,0,0) proposal failed an API-feasibility pilot; the plan was amended to
(1,0,0) before computing coverage. There is no lag or significance search.

Each outer fit uses 500 recursive centered-residual bootstrap draws, type-7
percentile endpoints and all horizons 0:24. All 2,000 outer models, one
million refits, 50,000 intervals, 200 horizon summaries, eight all-grid
summaries and 72 parameter-recovery summaries are retained in the revision
project. Bootstrap seeds are 47000000 + 100000*seed_index + 10000*n_index +
1000*truth_index + replication, with indices starting at one and truth order
symmetric/asymmetric. DGP RNG state is restored around bootstrap work.
The signed contrast truth is delta_beta + (delta_pi-delta_beta)*0.8^h.

| Effective n | Horizon 0 coverage | Horizon 12 coverage | Horizon 24 coverage |
| --- | --- | --- | --- |
| 80 | 90.8–91.6% | 81.2–86.0% | 80.0–85.2% |
| 200 | 93.2–94.0% | 85.2–90.0% | 86.8–88.8% |

These are ranges across seeds and truths for nominal 95% pointwise intervals.
All unadjusted 95% Wilson Monte Carlo intervals, widths, bias/RMSE and
zero-exclusion frequencies are retained. For example, 80.0% at horizon 24
has Monte Carlo interval 74.6–84.5%. The all-25 intersection is 58.0–80.0%,
a descriptive frequency rather than a simultaneous confidence level.
Adjustment bias is negative in all eight groups (magnitude 0.075–0.103 at
n=80 and 0.027–0.044 at n=200); this does not isolate a cause of undercoverage.
All original fits are stable; two unstable bootstrap refits are retained.
No rank/nonfinite failures or absolute-adjustment-below-1e-4 events occur.

Independent raw-series QR fitting/recursion supplies the experiment. Eight
clean-installed full-array comparisons match coefficients, residuals, rows,
200 point estimates, 100,000 draw entries and 400 endpoints. Independent
Python arithmetic verifies every interval decision and summary, using summed
impulse responses for the fitted paths and transition eigenvalues for fitted
stability. Full replication evidence is in the surrounding revision project,
`revision-evidence/bootstrap-coverage/`; it is not bundled with the standalone
package. This installed note is self-contained and runtime functions do not
require that directory.

More draws reduce resampling Monte Carlo error but do not establish nominal
coverage. These results document undercoverage in one stable Gaussian family,
not a universal failure rate or a calibrated correction. Selected-lag,
other-persistence, changing-variance/feedback, weak-identification,
long-run-ratio, simultaneous-band and empirical US coverage remain
unestablished. The worked examples retain 1,000 draws. The earlier annotation
inventory's status counts are historical assessments, not a new audit or
certification based on this bounded experiment.

## Paired bootstrap coverage stresses added in the revision

The original rho=-0.2 study above is retained without alteration. Subsequent
paired studies reuse its independent Gaussian shocks, seeds 47261023/47261024,
250 outer samples per seed/n, n=80/200, symmetric/asymmetric truths, full-asymmetric
intercept/fixed (1,0,0) fits, original rows 3:n+2, 500 centered-residual bootstrap
draws and 95% type-7 pointwise intervals at every h=0:24. The same bootstrap
seed formula and residual index draws are paired; fitted residual values change.
No retries, unstable-draw filtering, studentization or variance rescaling is added.

The variance stress doubles response-innovation standard deviation in the
second half of estimation rows (original t>=3+n/2), leaving initial history
and regressor innovations unchanged. Adjustment remains -0.2. The persistence
stress instead retains constant unit innovation variance and changes adjustment
to -0.05, holding long-run/impact slopes fixed. Level slopes change as
theta=-rho*beta. Its own signed target is
delta_beta+(delta_pi-delta_beta)*(1+rho)^h, so the transient response changes
with persistence. This is not coverage of one unchanged finite-horizon target.

| Process | Horizon-24 coverage, n=80 | Horizon-24 coverage, n=200 |
| --- | --- | --- |
| Original constant variance, rho=-0.2 | 80.0–85.2% | 86.8–88.8% |
| Midpoint innovation SD doubled, rho=-0.2 | 78.4–85.2% | 86.8–88.0% |
| Constant variance, rho=-0.05 | 62.4–68.0% | 61.2–80.8% |

Ranges span both seeds and truths; all horizons, Wilson Monte Carlo intervals,
widths, recovery, zero exclusion and paired discordances remain in the evidence.
Horizon-24 slow-minus-baseline coverage differences range from -27.6 to -6.0
percentage points (paired Monte Carlo SE 2.199–3.508 points). This does not
establish a universal direction or isolate a single bias cause. Each paired
study retains 4,000 outer fits, two million refits, 100,000 intervals, 400 horizon
summaries, 200 paired contrasts, 16 descriptive all-grid intersections and
144 recovery summaries. All 50,000 original baseline intervals/2,000 equations
and terminal DGP states reproduce exactly. Baselines overlap, so counts must
not be summed as independent samples. The combined companion prints 400 earlier
variance-study rows plus only 200 new slow rows, without a duplicate baseline.

All outer fits in both paired studies are stable. The variance comparison
retains five unstable bootstrap refits; the persistence comparison retains
641 and five replicate adjustments with absolute value below 1e-4. These
are distinct studies with overlapping baseline draws, not pooled totals.
Finite-horizon targets remain defined for unstable bootstrap draws; no draw
is discarded. Sixteen selected clean-installed comparisons per paired study
verify every one of 200,000 draw entries, 400 points, 800 endpoints, coefficients,
residuals, original rows and 500/0 success/failure counts. A separate array/
quantile verifier and independent Python arithmetic check all targets, decisions,
coverage/recovery/stability and paired summaries. This is not a second complete
two-million-refit replay or a general coverage theorem.

The self-contained findings above do not require revision-project files at
runtime. Full evidence is retained in the surrounding revision project's
`revision-evidence/bootstrap-variance-coverage/` and
`revision-evidence/bootstrap-persistence-coverage/`, not bundled as a maintained
package test suite. More draws do not establish nominal coverage. These studies
add neither a calibrated correction nor robust/simultaneous/selected-lag/US
coverage. Broader persistence, variance, feedback and other-process inference
remain open; no annotation status or certification is promoted.

## Important scope limits in the annotations

Generic tabular inputs are deliberately accepted and converted to a unit-
frequency ts with a warning. Callers must supply sorted, regularly spaced
data; conversion does not validate arbitrary calendar gaps or preserve all
index/physical-unit classes. Omitting missing rows can change temporal
spacing, so forwarding an `na.action` to lm does not prove appropriate
end-to-end handling of all time-series missingness. Imputation is not
implemented. Complete missing/undefined-value and input-class contracts
remain open.

A supplied covariance matrix in `summary.kardl_longrun()` affects the
specified delta-method calculation; it does not automatically recalibrate
PSS/Narayan reference tables, symmetry tests or residual-bootstrap intervals.
The package does not automatically check all mean/variance stationarity,
break, stability or identification assumptions. Plot methods for selected
classes do not establish complete plot-method coverage, physical-unit labels
or missing-line policy options.

Conditional multipliers and their signed-contrast intervals are not a
probabilistic time-series forecasting API. Forecast-specific standards are
classified separately as not applicable to the supplied workflow, rather
than claimed fulfilled by a multiplier graph. Inherited lm facilities are
not a dedicated forecasting distribution or validated forecasting workflow.

Evidence paths in the CSV are relative to the package source root. Entries
beginning `../` identify the surrounding revision project, not assets in a
standalone installed package. The CSV and this note are installed for
inspection with `system.file("srr-audit.csv", package="kardl")` and
`system.file("VALIDATION.md", package="kardl")`; source-test files are available
in the source distribution/repository. TODO marks missing evidence or an
unfulfilled recommendation; it is not a promise to add every capability.
