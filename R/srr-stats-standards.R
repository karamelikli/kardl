#' Statistical standards audit
#'
#' Audited 23 October 2026 against the official general/time-series
#' checklists. TODO records incomplete compliance, not an implementation
#' promise. A syntactically complete checklist is not certification.
#' Traceability: inst/srr-audit.csv is current; revision-evidence/srr-audit.csv
#' in the revision project preserves the historical audit. Benchmark wording
#' was synchronized on 24 October 2026 without changing status assessments.
#' @srrstatsVerbose TRUE
#'
#' @srrstats {G1.0} Primary method references are in estimation, bounds,
#'   symmetry, long-run and bootstrap help; no new estimator is claimed.
#' Evidence: R/kardl.R; R/tests.R; R/longrun.R; R/multipliers.R.
#'
#' @srrstats {G1.1} The package implements established single-equation methods
#'   with an R formula workflow. Prior software overlap is acknowledged; no
#'   unique component-lag capability or performance superiority is claimed.
#' Evidence: README.md; vignettes/intro.Rmd; ../manuscript/article.Rnw.
#'
#' @srrstats {G1.2} Statistical Software should include a Life Cycle Statement
#'   describing current and anticipated future states of development.
#' Evidence: README.md; NEWS.md.
#'
#' @srrstats {G1.3} All statistical terminology should be clarified and
#'   unambiguously defined.
#' Evidence: R/; man/; vignettes/intro.Rmd.
#'
#' @srrstats {G1.4} Software should use roxygen2 to document all functions.
#' Evidence: R/; man/; vignettes/intro.Rmd.
#'
#' @srrstats {G1.4a} All internal (non-exported) functions should also be
#'   documented in standard roxygen2 format, along with a final noRd tag to
#'   suppress automatic generation of .Rd files or keywords internal if
#'   documentation is still desired.
#' Evidence: R/; man/; vignettes/intro.Rmd.
#'
#' @srrstats {G1.5} Software should include all code necessary to reproduce
#'   results which form the basis of performance claims made in associated
#'   publications.
#' Evidence: vignettes/intro.Rmd; ../revision-evidence/run-bootstrap-paper.R;
#'   ../revision-evidence/us-rates/.
#'
#' @srrstats {G2.0} Implement assertions on lengths of inputs, particularly
#'   through asserting that inputs expected to be single- or multi-valued are
#'   indeed so.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#'
#' @srrstats {G2.0a} Provide explicit secondary documentation of any
#'   expectations on lengths of inputs.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#'
#' @srrstats {G2.1} Implement assertions on types of inputs.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#'
#' @srrstats {G2.1a} Provide explicit secondary documentation of expectations on
#'   data types of all vector inputs.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#'
#' @srrstats {G2.2} Appropriately prohibit or restrict submission of
#'   multivariate input to parameters expected to be univariate.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#'
#' @srrstats {G2.3} For univariate character input, restrict values to expected
#'   options and handle or document case sensitivity.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#'
#' @srrstats {G2.3a} Use match.arg() or equivalent where applicable to only
#'   permit expected values.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#'
#' @srrstats {G2.3b} Either use tolower() or equivalent to ensure input of
#'   character parameters is not case dependent, or explicitly document that
#'   parameters are strictly case-sensitive.
#' Evidence: R/zzz.R; R/prepare.R; tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-review-settings-trend.R.
#'
#' @srrstats {G2.4} Provide appropriate mechanisms to convert between different
#'   data types.
#' Evidence: R/prepare.R; R/miscellaneous.R.
#'
#' @srrstats {G2.4a} Provide explicit conversion to integer via as.integer().
#' Evidence: R/prepare.R; R/miscellaneous.R.
#'
#' @srrstats {G2.4b} Provide explicit conversion to continuous via as.numeric().
#' Evidence: R/prepare.R; R/miscellaneous.R.
#'
#' @srrstats {G2.4c} Provide explicit conversion to character via as.character()
#'   (and not paste or paste0).
#' Evidence: R/prepare.R; R/miscellaneous.R.
#'
#' @srrstats {G2.6} Software which accepts one-dimensional input should ensure
#'   values are appropriately pre-processed regardless of class structures.
#' Evidence: R/prepare.R; R/miscellaneous.R.
#'
#' @srrstats {G2.7} Software should accept as input as many of the standard
#'   tabular forms as possible, including extension to domain-specific forms.
#' Evidence: R/prepare.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {G2.8} Software should provide appropriate conversion or dispatch
#'   routines as part of initial pre-processing to ensure that all other
#'   sub-functions of a package receive inputs of a single defined class or
#'   type.
#' Evidence: R/prepare.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {G2.9} Software should issue diagnostic messages for type
#'   conversion in which information is lost or added.
#' Evidence: R/prepare.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {G2.10} Software should ensure that extraction or filtering of
#'   single columns from tabular inputs should not presume any particular
#'   default behaviour, and should ensure all column-extraction operations
#'   behave consistently regardless of the class of tabular data used as input.
#' Evidence: R/prepare.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {G2.11} Software should ensure that data.frame-like tabular objects
#'   which have columns which do not themselves have standard class attributes
#'   (typically, vector) are appropriately processed, and do not error without
#'   reason.
#' Evidence: R/prepare.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {G2.12} Software should ensure that data.frame-like tabular objects
#'   which have list columns ensure that those columns are appropriately
#'   pre-processed either through being removed, converted to equivalent vector
#'   columns where appropriate, or some other appropriate treatment such as an
#'   informative error.
#' Evidence: R/prepare.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {G2.13} Statistical Software should implement appropriate checks
#'   for missing data as part of initial pre-processing prior to passing data to
#'   analytic algorithms.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G2.14} Where possible, all functions should provide options for
#'   users to specify how to handle missing (NA) data.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G2.14a} Provide an option to error on missing data.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G2.14b} Provide an option to ignore missing data with default
#'   warnings or messages issued.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G2.14c} Provide an option to replace missing data with
#'   appropriately imputed values.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G2.15} Functions should never assume non-missingness, and should
#'   never pass data with potential missing values to any base routines with
#'   default na.rm = FALSE-type parameters.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G2.16} All functions should also provide options to handle
#'   undefined values (e.g., NaN, Inf and -Inf), including potentially ignoring
#'   or removing such values.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G3.0} Statistical software should never compare floating point
#'   numbers for equality. All numeric equality comparisons should either ensure
#'   that they are made between integers, or use appropriate tolerances for
#'   approximate equality.
#' Evidence: R/; tests/testthat/.
#'
#' @srrstats {G3.1} Statistical software which relies on covariance calculations
#'   should enable users to choose between different algorithms for calculating
#'   covariances, and should not rely solely on covariances from the stats::cov
#'   function.
#' Evidence: R/longrun.R; R/tests.R; R/multipliers.R.
#'
#' @srrstats {G3.1a} The ability to use arbitrarily specified covariance methods
#'   should be documented (typically in examples or vignettes).
#' Evidence: R/longrun.R; R/tests.R; R/multipliers.R.
#'
#' @srrstats {G5.0} Included Seatbelts/IMF examples and inline fixed-seed data
#'   generators are available with the package/test sources. Known numerical
#'   properties are checked only in the named tests.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-bootstrap-inference.R; data/imf_example_data.rda.
#'
#' @srrstats {G5.1} Included Seatbelts/IMF examples and inline fixed-seed data
#'   generators are available with the package/test sources. Known numerical
#'   properties are checked only in the named tests.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-bootstrap-inference.R; data/imf_example_data.rda.
#'
#' @srrstats {G5.2} Appropriate error and warning behaviour of all functions
#'   should be explicitly demonstrated through tests.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#'
#' @srrstats {G5.2a} Every message produced within R code by stop(), warning(),
#'   message(), or equivalent should be unique.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#'
#' @srrstats {G5.2b} Explicit tests should demonstrate conditions which trigger
#'   every one of those messages, and should compare the result with expected
#'   values.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-bounds-deterministic-cases.R.
#'
#' @srrstats {G5.3} For functions which are expected to return objects
#'   containing no missing (NA) or undefined (NaN, Inf) values, the absence of
#'   any such values in return objects should be explicitly tested.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-extract.R.
#'
#' @srrstats {G5.4} Independent restricted-OLS, explicit-grid and
#'   known-equation/recursion checks cover selected maintained tests. These
#'   checks are distinct from the revision project's published-table,
#'   recovery/coverage and bounded cross-implementation studies described in
#'   inst/VALIDATION.md; no all-specification correctness or calibration
#'   guarantee follows.
#' Evidence: tests/testthat/test-bounds-deterministic-cases.R;
#'   tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R; inst/VALIDATION.md.
#'
#' @srrstats {G5.4b} For new implementations of existing methods, correctness
#'   tests should include tests against previous implementations, either
#'   explicitly calling them or using stored outputs.
#' Evidence: inst/VALIDATION.md;
#'   ../revision-evidence/nardl-matched-benchmark/benchmark.md;
#'   ../revision-evidence/nardl-constrained-mapping/benchmark.md.
#'
#' @srrstats {G5.4c} Where applicable, stored values may be drawn from published
#'   paper outputs when code from original implementations is not available.
#' Evidence: data-raw/README.md; tests/testthat/test-pss-published-tables.R;
#'   tests/testthat/test-narayan-published-tables.R.
#'
#' @srrstats {G5.5} Correctness tests should be run with a fixed random seed.
#' Evidence: tests/testthat/test-multipliers.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G5.6} Parameter recovery tests should test that the implementation
#'   produces expected results given data with known properties.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
#'
#' @srrstats {G5.6a} Parameter recovery tests should generally be expected to
#'   succeed within a defined tolerance rather than recovering exact values.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
#'
#' @srrstats {G5.6b} Parameter recovery tests should be run with multiple random
#'   seeds when either data simulation or the algorithm contains a random
#'   component.
#' Evidence: tests/testthat/test-bootstrap-inference.R;
#'   tests/testthat/test-ecm-postestimation.R.
#'
#' @srrstats {G5.7} Algorithm performance tests should test that the
#'   implementation performs as expected as properties of data change.
#' Evidence: tests/testthat/test-grid-selection.R;
#'   tests/testthat/test-multiplier-horizon.R.
#'
#' @srrstats {G5.8} Edge condition tests should test that extreme data
#'   properties produce expected behaviour such as clear warnings or errors.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G5.8a} Edge condition tests should cover zero-length data.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G5.8b} Edge condition tests should cover data of unsupported types
#'   (e.g., character or complex numbers in functions designed only for numeric
#'   data).
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G5.8c} Edge condition tests should cover data with all-NA fields
#'   or columns or all identical fields or columns.
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G5.8d} Edge condition tests should cover data outside the scope of
#'   the algorithm (for example, data with more columns than observations).
#' Evidence: tests/testthat/test-error-conditions.R;
#'   tests/testthat/test-bootstrap-inference.R.
#'
#' @srrstats {G5.9} A machine-epsilon relative perturbation check compares one
#'   fixed Seatbelts specification and its bootstrap output. No global
#'   robustness guarantee is inferred.
#' Evidence: tests/testthat/test-multipliers.R.
#'
#' @srrstats {G5.9a} A machine-epsilon relative perturbation check compares one
#'   fixed Seatbelts specification and its bootstrap output. No global
#'   robustness guarantee is inferred.
#' Evidence: tests/testthat/test-multipliers.R.
#'
#' @srrstats {G5.9b} Running under different random seeds or initial conditions
#'   does not meaningfully change results.
#' Evidence: tests/testthat/test-multipliers.R.
#'
#' @srrstats {TS1.0} Time Series Software should use and rely on explicit class
#'   systems developed for representing time series data, and should not permit
#'   generic, non-time-series input.
#' Evidence: R/prepare.R.
#'
#' @srrstats {TS1.1} Documented ts and tabular inputs pass through prepare(),
#'   which normalizes the internal series representation. This does not
#'   establish calendar-gap or arbitrary input-class support.
#' Evidence: R/prepare.R; R/kardl.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {TS1.2} Time Series Software should implement validation routines
#'   to confirm that inputs are of acceptable classes (or represented in
#'   otherwise appropriate ways for software which does not use class systems).
#' Evidence: R/prepare.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {TS1.3} Documented ts and tabular inputs pass through prepare(),
#'   which normalizes the internal series representation. This does not
#'   establish calendar-gap or arbitrary input-class support.
#' Evidence: R/prepare.R; R/kardl.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {TS1.4} The pre-processing function should maintain all time- or
#'   date-based components or attributes of input data.
#' Evidence: R/prepare.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {TS1.5} The software should ensure strict ordering of the time,
#'   frequency, or equivalent ordering index variable.
#' Evidence: R/prepare.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {TS1.6} Any violations of ordering should be caught in the
#'   pre-processing stages of all functions.
#' Evidence: R/prepare.R; tests/testthat/test-parse-model-specs.R.
#'
#' @srrstats {TS1.7} Accept inputs defined via the units package for attributing
#'   SI units to R vectors.
#' Evidence: R/prepare.R.
#'
#' @srrstats {TS1.8} Lag/horizon units are observation periods; chronology and
#'   data frequency are caller responsibilities. Calendar arithmetic and
#'   irregular-calendar inference are not supplied.
#' Evidence: R/kardl.R; R/multipliers.R; vignettes/intro.Rmd.
#'
#' @srrstats {TS2.0} Time Series Software which presumes or requires regular
#'   data should only allow explicit missing values, and should issue
#'   appropriate diagnostic messages, potentially including errors, in response
#'   to any implicit missing values.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R.
#'
#' @srrstats {TS2.1} Where possible, all functions should provide options for
#'   users to specify how to handle missing data.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R.
#'
#' @srrstats {TS2.1a} Provide an option to error on missing data.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R.
#'
#' @srrstats {TS2.1b} Provide an option to warn or ignore missing data, and
#'   proceed to analyse irregular data, ensuring that results from function
#'   calls with regular yet missing data return identical values to submitting
#'   equivalent irregular data with no missing values.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R.
#'
#' @srrstats {TS2.1c} Provide an option to replace missing data with
#'   appropriately imputed values.
#' Evidence: R/prepare.R; R/kardl.R; R/multipliers.R.
#'
#' @srrstats {TS2.2} Consider stationarity of all relevant moments - typically
#'   first (mean) and second (variance) order, or otherwise document why such
#'   consideration may be restricted to lower orders only.
#' Evidence: R/kardl.R; R/tests.R; vignettes/intro.Rmd.
#'
#' @srrstats {TS2.3} The scope help documents I(0)/I(1), exclusion of I(2) for
#'   the relevant bounds procedure, residual/stability assumptions and
#'   conditional interpretation. It does not automatically verify them.
#' Evidence: R/kardl.R; R/tests.R; vignettes/intro.Rmd.
#'
#' @srrstats {TS2.4} Implement appropriate checks for all relevant forms of
#'   stationarity, and either issue diagnostic messages/warnings or
#'   enable/advise on appropriate transformations.
#' Evidence: R/kardl.R; R/tests.R; vignettes/intro.Rmd.
#'
#' @srrstats {TS2.4a} Issue diagnostic messages or warnings for stationarity
#'   checks.
#' Evidence: R/kardl.R; R/tests.R; vignettes/intro.Rmd.
#'
#' @srrstats {TS2.4b} Enable or advise on appropriate transformations to ensure
#'   stationarity.
#' Evidence: R/kardl.R; R/tests.R; vignettes/intro.Rmd.
#'
#' @srrstats {TS4.0} Results use documented kardl_lm, kardl_longrun,
#'   kardl_mplier, kardl_boot and test classes with extraction methods.
#'   Returning the input data class is not required for the chosen alternative.
#' Evidence: R/extract.R; R/kardl.R; R/longrun.R; R/multipliers.R;
#'   tests/testthat/test-extract.R.
#'
#' @srrstats {TS4.0b} Results use documented kardl_lm, kardl_longrun,
#'   kardl_mplier, kardl_boot and test classes with extraction methods.
#'   Returning the input data class is not required for the chosen alternative.
#' Evidence: R/extract.R; R/kardl.R; R/longrun.R; R/multipliers.R;
#'   tests/testthat/test-extract.R.
#'
#' @srrstats {TS4.1} Any units included as attributes of input data should also
#'   be included within return values.
#' Evidence: R/extract.R; R/multipliers.R; R/prepare.R.
#'
#' @srrstats {TS4.2} Results use documented kardl_lm, kardl_longrun,
#'   kardl_mplier, kardl_boot and test classes with extraction methods.
#'   Returning the input data class is not required for the chosen alternative.
#' Evidence: R/extract.R; R/kardl.R; R/longrun.R; R/multipliers.R;
#'   tests/testthat/test-extract.R.
#'
#' @srrstats {TS4.3} Return values should explicitly include all appropriate
#'   units and/or time scales.
#' Evidence: R/extract.R; R/multipliers.R; R/prepare.R.
#'
#' @srrstats {TS5.0} Implement default plot methods for any implemented class
#'   system.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.
#'
#' @srrstats {TS5.1} Multiplier plots use the horizon index on the horizontal
#'   axis. Calendar/frequency-specific automatic axis units are a separate
#'   unresolved requirement.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.
#'
#' @srrstats {TS5.2} Multiplier plots use the horizon index on the horizontal
#'   axis. Calendar/frequency-specific automatic axis units are a separate
#'   unresolved requirement.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.
#'
#' @srrstats {TS5.3} Ensure that units of the time, frequency, or index variable
#'   are printed by default on the axis.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.
#'
#' @srrstats {TS5.5} Provide options to determine whether plots of data with
#'   missing values should generate continuous or broken lines.
#' Evidence: R/print.R; R/multipliers.R; tests/testthat/test-print.R.
#'
#' @noRd
NULL

#' NA_standards
#'
#' Requirements outside the implemented workflow or alternative output design.
#'
#' @srrstatsNA {G1.6} No numerical accuracy, speed or scaling advantage over
#'   another implementation is claimed. Documentation comparisons are not
#'   numerical performance benchmarks. Reassess if comparative performance
#'   claims are added.
#' Evidence: README.md; ../manuscript/article.Rnw.
#'
#' @srrstatsNA {G2.4d} The supported econometric input contract is numeric
#'   series and explicit numeric dummy controls, not factor conversion or
#'   ordered-factor response modelling. This is not a claim that every
#'   unsupported factor is rejected clearly.
#' Evidence: R/kardl.R; R/prepare.R.
#'
#' @srrstatsNA {G2.4e} The supported econometric input contract is numeric
#'   series and explicit numeric dummy controls, not factor conversion or
#'   ordered-factor response modelling. This is not a claim that every
#'   unsupported factor is rejected clearly.
#' Evidence: R/kardl.R; R/prepare.R.
#'
#' @srrstatsNA {G2.5} The supported econometric input contract is numeric series
#'   and explicit numeric dummy controls, not factor conversion or
#'   ordered-factor response modelling. This is not a claim that every
#'   unsupported factor is rejected clearly.
#' Evidence: R/kardl.R; R/prepare.R.
#'
#' @srrstatsNA {G4.0} Public estimation/post-estimation APIs return R objects
#'   rather than writing statistical-result files. User/revision scripts that
#'   save outputs do not add a package file-export API.
#' Evidence: NAMESPACE; R/extract.R.
#'
#' @srrstatsNA {G5.4a} This revision implements existing methods; the exception
#'   for novel methods without a reference implementation is not invoked to
#'   replace cross-implementation validation.
#' Evidence: README.md.
#'
#' @srrstatsNA {G5.10} No separate extended package-test facility or downloaded
#'   package-test assets is supplied. External manuscript/revision scripts are
#'   not an extended package-test framework. Reassess when such a facility is
#'   added.
#' Evidence: tests/testthat.R; tests/testthat/; .Rbuildignore.
#'
#' @srrstatsNA {G5.11} No separate extended package-test facility or downloaded
#'   package-test assets is supplied. External manuscript/revision scripts are
#'   not an extended package-test framework. Reassess when such a facility is
#'   added.
#' Evidence: tests/testthat.R; tests/testthat/; .Rbuildignore.
#'
#' @srrstatsNA {G5.11a} No separate extended package-test facility or downloaded
#'   package-test assets is supplied. External manuscript/revision scripts are
#'   not an extended package-test framework. Reassess when such a facility is
#'   added.
#' Evidence: tests/testthat.R; tests/testthat/; .Rbuildignore.
#'
#' @srrstatsNA {G5.12} No separate extended package-test facility or downloaded
#'   package-test assets is supplied. External manuscript/revision scripts are
#'   not an extended package-test framework. Reassess when such a facility is
#'   added.
#' Evidence: tests/testthat.R; tests/testthat/; .Rbuildignore.
#'
#' @srrstatsNA {TS2.5} The package does not expose temporal auto-covariance
#'   matrices as inputs or outputs. Coefficient covariance in regression/delta
#'   inference is distinct from a time-indexed auto-covariance matrix.
#' Evidence: R/longrun.R; R/tests.R.
#'
#' @srrstatsNA {TS2.6} The package does not expose temporal auto-covariance
#'   matrices as inputs or outputs. Coefficient covariance in regression/delta
#'   inference is distinct from a time-indexed auto-covariance matrix.
#' Evidence: R/longrun.R; R/tests.R.
#'
#' @srrstatsNA {TS3.0} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS3.1} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS3.2} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS3.3} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS3.3a} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS3.3b} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.0a} The package deliberately uses the documented
#'   class-defined output alternative TS4.0b instead of restoring input data
#'   classes.
#' Evidence: R/extract.R; R/kardl.R.
#'
#' @srrstatsNA {TS4.4} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.5} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.5a} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.5b} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.5c} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.6} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.6a} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.6b} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.6c} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.7} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.7a} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.7b} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS4.7c} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS5.4} No spectral/frequency-domain visualization is
#'   implemented; horizon plots are in the observation-period domain.
#' Evidence: R/print.R; R/multipliers.R.
#'
#' @srrstatsNA {TS5.6} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS5.7} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @srrstatsNA {TS5.8} No package forecasting distribution/forecast-plot API is
#'   supplied. Conditional multiplier paths and signed-contrast intervals are
#'   not forecasts. Inherited lm prediction does not supply a documented
#'   time-series forecasting workflow.
#' Evidence: NAMESPACE; R/multipliers.R; R/print.R.
#'
#' @noRd
NULL
