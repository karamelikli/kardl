# Internal bounds critical values

`critical-values.csv` is the editable input to `build-critical-values.R`.
From the **package root**, run:

```sh
Rscript --vanilla data-raw/build-critical-values.R
```

The script uses base R, validates the complete supported key set, rejects
missing/nonfinite values and duplicate keys, orders significance levels,
and saves the private object `.kardl_critical_values` in `R/sysdata.rda`
with xz compression. No download or package dependency is required.
`data-raw/` is excluded from source builds; it remains in the source
repository. The installed package needs only the generated internal data
and the lookup functions in `R/critvals.R`.

## Schema and coverage

Each row has `method`, deterministic `case`, long-run regressor count `k`,
effective tabulated sample size `n` (blank for asymptotic tables),
`significance` as a character label, and critical values `L` and `U`.

| Method | Cases stored | k | Sample sizes | Significance levels | Rows |
|---|---|---|---|---|---|
| PSS F (`pssf`) | I–V | 0–10 | Asymptotic | 0.10, 0.05, 0.025, 0.01 | 220 |
| PSS t (`psst`) | I, III, V | 0–10 | Asymptotic | 0.10, 0.05, 0.025, 0.01 | 132 |
| Narayan F (`narayan`) | II–V | 0–7 | 30, 35, …, 80 | 0.10, 0.05, 0.01 | 1,056 |

There are 1,408 rows and 2,816 numeric critical-value entries. `L`/`U`
retain the existing I(0)/I(1) labels. For negative-tail t statistics, `L`
need not be numerically smaller than `U`; the data are not sorted or
relabelled by magnitude. Existing t lookup aliases II → III and IV → V
are retained in the internal lookup code, rather than duplicating the tables.
Public `psst()` now rejects explicit cases II/IV; it does not use these
internal aliases to replace a requested deterministic hypothesis. This storage
migration does not validate the statistical applicability of those aliases.
The Narayan helper's `obs_number` remains an index 1–11, corresponding to
sample sizes 30–80; it is not itself an observation count. Public functions
continue to apply their existing coverage and sample-rounding rules.

## Source provenance and audit status

Migration date: 21 October 2026. The CSV was extracted from **every supported
lookup in the package's pre-migration `R/critvals.R`**, rather than copied
again by hand or recalculated by simulation. That original transcription
and the exhaustive migration verifier are preserved in the project's
`revision-evidence/internal-critical-values-before.R` and
`verify-internal-critical-values.R` outside the package build tree.

The original source attributes these tables to:

- Pesaran, M. H., Shin, Y., and Smith, R. J. (2001), *Bounds testing
  approaches to the analysis of level relationships*, Journal of Applied
  Econometrics 16(3), 289–326. [Published paper](https://doi.org/10.1002/jae.616).
  Source-table targets for the separate numerical audit are CI(i)–CI(v)
  for F statistics and CII(i), CII(iii), CII(v) for t statistics. An
  [author working paper](https://doi.org/10.17863/CAM.5093) is available,
  but must not be assumed identical to the final published tables.
- Narayan, P. K. (2005), *The saving and investment nexus for China:
  evidence from cointegration tests*, Applied Economics 37(17), 1979–1990.
  [Published paper](https://doi.org/10.1080/00036840500278103).
  The Appendix, pp. 1987–1990, gives the cases II, III, IV, and V tables
  respectively. The author-hosted PDF was consulted to locate these tables:
  [author's copy](https://www.researchgate.net/profile/Paresh-Narayan/publication/24075564_The_Saving_and_Investment_Nexus_for_China_Evidence_From_Cointegration_Tests/links/568ab37a08ae051f9afa6bb7/The-Saving-and-Investment-Nexus-for-China-Evidence-From-Cointegration-Tests.pdf).

All 462 supported lookup results (including t aliases) were compared for
exact equality with the previous implementation, preserving all numbers,
column names, row labels, and ordering. The regenerated internal object
was also checked for identity with the saved one. This proves lossless
migration, **not** that every existing transcription agrees with the
publication. The PSS and Narayan cell-by-cell follow-ups are recorded below. No critical
values were silently corrected during this storage change.

The storage layout follows [R Packages, internal data](https://r-pkgs.org/data.html#sec-data-sysdata).

## PSS publication audit completed 23 October 2026

All **704 PSS asymptotic numeric entries** (352 rows) now agree with the
published article's CI(i)–CI(v) and CII(i)/CII(iii)/CII(v) tables: cases
I–V for F and I/III/V for t, k=0–10, all four implemented sizes. No numeric
changes were required. The reference was extracted separately from the
public text rendering of the published article, with its DOI, authors,
journal pagination and table labels checked against publisher metadata;
the Cambridge preprint was not substituted. The rendered minus glyph was
decoded explicitly, without sorting signed bounds or eliminating printed
k=0 I(0)/I(1) differences.

`tests/testthat/fixtures/pss-published-values.csv` and its attribution note
provide the independently sourced numeric reference. The regression test
checks all 88 PSS case/k matrices, covering all 704 numeric entries.
Source-byte hashes, extraction script and full discrepancy report (zero
rows) are in the revision project's `revision-evidence/pss-table-audit/`.
The prior migration-equality claim remains distinct and valid. The corresponding
Narayan audit is recorded below.
This table audit verifies transcription, not universal finite-sample
calibration, arbitrary covariance choices, NARDL specifications or the
package's separate generated-residual ECM inference.

## Narayan publication audit completed 23 October 2026

All **2,112 Narayan numeric entries** (1,056 rows) agree with the published
appendix text: cases II–V, k=0–7, n=30–80 in steps of five, 10%/5%/1%,
both bounds. No numeric changes were required. The reference was extracted
independently from cached text of the author-hosted published PDF before
reading package data. The numerical source snapshots, extraction script,
SHA-256 hashes and zero-row discrepancy report are retained in the revision
project's `revision-evidence/narayan-table-audit/`.

`tests/testthat/fixtures/narayan-published-values.csv` and its attribution
note accompany a regression test for all 352 case/k/n matrices. The root
Excel archive also stores the reference and source record. Direct PDF
download returned HTTP 403; no local PDF or visual verification is claimed.
Apparent printed irregularities, including case II n=80 k=5 10% lower
bound 2.303, are preserved rather than smoothed or speculatively repaired.
Agreement with published text does not prove freedom from publication
errors, NARDL calibration or validity for other covariance/specification choices.
