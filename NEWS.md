# magentabook (development version)

## Cut to nine functions

The package had 35 functions. It now does two things: size a study, and compare options on cost and
effect. The rest is gone. Some of it stored text and printed it back. Some gave
quick estimates that other packages do properly. Fewer functions can be checked
more thoroughly.

| Removed | Use instead |
|---|---|
| `mb_inb()` | `mb_icer(wtp = )`, which returns `net_benefit` |
| `mb_cea()`, `mb_daly()` | Cost divided by effect; years lost plus years lived with disability |
| `mb_sms_explain()`, `mb_sms_rate()` | The Magenta Book does not use the Maryland scale. The What Works Centre for Local Economic Growth (2016) sets out its levels |
| `mb_schedule_table()`, `mb_data_versions()` | `mb_icc_reference()` |
| `mb_did_2x2()`, `mb_event_study()` | The fixest or did package |
| `mb_its()` | `lm()` or `nlme::gls()`, with errors that allow for correlation over time |
| `mb_balance_table()` | The cobalt package |
| Theory of change, plans, questions, stakeholders, confidence ratings, reports, and Word, Excel and LaTeX export | Your own report |

It now needs only base R. The error messages used to need a package, rlang, that
was not declared.

## If you used a removed function

These faults are in version 0.1.1:

* `mb_event_study()` was wrong whenever the data ran beyond the `leads` and
  `lags` window. With 12 periods, treatment from period 6 and a true effect of 1,
  it gave 0.50.
* `mb_did_2x2()`, `mb_event_study()` and `mb_its()` gave standard errors that were
  too small in common cases: few clusters, or outcomes correlated over time.
  In a simulation with one treated cluster out of 20, `mb_did_2x2()` found an
  effect that was not there 65 percent of the time.
* `mb_sms_explain()` had designs at the wrong level: difference-in-differences and
  interrupted time series at Level 4, and matching at Level 3. The What Works Centre
  for Local Economic Growth (2016) puts difference-in-differences at 3 and matching on
  one period at 2. It counts a time series for the treated group alone as a
  before-and-after study, at most 2.
* `mb_balance_table()` reported a covariate that separates the two groups
  completely as balanced.

## New

* `mb_cluster_design()` takes `r2_cluster` and `r2_individual`: the share of the
  variance that earlier results explain. The help used to send you to an adjusted ICC,
  which leaves out most of the gain. In the example in Hedges and Hedberg (2007) that
  asked for 54 schools per arm, where 18 are enough.
  The help says how far to trust it with fewer than about 10 clusters per arm, where
  the formula is too optimistic: 67 percent power in place of 80 with 2 per arm.
* The help says how much weaker a trial gets when clusters differ in size.

## Corrections: results change

* `mb_stepped_wedge()` now returns the exact design effect for the Hussey and
  Hughes (2007) model. The formula was wrong. With 5 periods, 20 people per
  cluster per period and an ICC of 0.05, `deff_sw` was 1.77 and is now 2.86.
  **Recheck any sample size taken from it.** `n_total` now counts every cluster,
  and at least 3 periods are needed.

* `mb_icc_reference()` keeps only the three rows with a published source, and
  gives the published figures. Primary school attainment was 0.15 and is now
  0.245; secondary was 0.13 and is now 0.196; the health row was 0.05 and is now
  0.010. That row was called `clinical_outcome` and is now `patient_measures`,
  because its source covers more than clinical outcomes. No source was found for
  the other 11 rows.

* `mb_power()`, `mb_mde()` and `mb_sample_size()` use the t distribution for two
  means, not the normal approximation. Sample sizes rise by up to two in each
  arm: 63 becomes 64 for an effect of 0.5.

* `mb_icer()` returns `NA` for the ratio when there is no trade-off. It gave a
  negative ratio, or an infinite one. Effects that are equal except for
  rounding now count as equal: it gave a ratio of 1.8 million million million.

* `mb_qaly()` counts a part-year as a part: a quality of life of 0.8 for 2.5 years
  at 3.5 percent gave 2.32 and now gives 1.95. It accepts values below zero,
  for states worse than death.

## Other changes

* `mb_cluster_design()` can now give the smallest detectable effect, the power, or
  the number of clusters needed. These allow for the number of clusters.
  Passing `n_effective_per_arm` to `mb_mde()`, as the help suggested, is too
  optimistic with few clusters: a trial that looks as though it has 80 percent
  power has about 56 percent with 3 clusters in each arm.

* `mb_ceac()` returns a plain data frame, ready to plot.

* `mb_mde()` stops when no increase from the baseline can be detected, as with a
  baseline of 95 percent and 20 people in each arm. It returned a small effect
  that the study could not detect.

* Arguments that do not make sense together, or that would be ignored, stop with
  a message. `mb_mde(500, baseline = 0.4)` ignored the baseline.

* Four references had the wrong DOI, and several statements about who uses the
  Maryland scale were wrong. They are corrected or gone.

# magentabook 0.1.1

* Aligned with the May 2026 republication of the HM Treasury Magenta
  Book. Every `@references` block now cites the 2026 edition, with
  pointers to the relevant chapter in the main book and section in
  Annex A: Analytical methods for use within an evaluation. No API
  changes.
* `DESCRIPTION`, package-level documentation, and `inst/CITATION`
  updated to the 2026 edition.
* `README.md` updated: new alignment banner; "current edition" line
  updated; Source documents section now points at the main Magenta
  Book, Annex A, and the Test and Learn annex.
* Vintage refreshed in `inst/extdata/data_versions.csv` (rebuilt from
  `data-raw/data_versions.R`); `last_updated` now `2026-05-19`.
* `CITATION.cff` bumped to 0.1.1 / `2026-05-19`.
* Coverage of new 2026 content (Test and Learn annex, value-for-money
  expansion, place-based evaluation, AI in evaluation, research
  transparency / TIGER) is planned in subsequent releases.

# magentabook 0.1.0

* First release. UK HM Treasury Magenta Book policy-evaluation primitives.
* Provenance is explicit: bundled rubrics carry honest source metadata
  distinguishing direct quotations from researcher synthesis. ICC
  reference values use a `value_source` flag (`"table_quote"` vs
  `"central_estimate"`).
* DOIs added to every `@references` block where available. Framework
  functions (`mb_evaluation_plan`, `mb_questions`,
  `mb_counterfactual`, `mb_theory_of_change`, etc.) cite the
  Magenta Book (2020) chapters they correspond to.
* `inst/CITATION` extended with footer pointing to the underlying
  primary sources for the methods implemented (Sherman 1997, Cohen
  1988, Hussey-Hughes 2007, Hemming 2015, Hedges & Hedberg 2007,
  Drummond 2015, Cameron & Miller 2015, Stuart 2010).
* Cross-validated against canonical reference implementations:
    - `pwr` for two-sample power, sample size, MDE, and proportion
      power (within ~3 percentage points; `test-pwr-equivalence.R`).
    - `sandwich` for `mb_did_2x2` cluster-robust SEs (CR1 / HC1
      to within `1e-6`; `test-sandwich-equivalence.R`).
    - `swCRTdesign` for `mb_stepped_wedge` (closed-form Hemming
      approximation tracks the exact Hussey-Hughes variance to
      within roughly 0.5x to 2x for typical UK designs;
      `test-swcrt-equivalence.R`). For decision-grade sample-size
      work prefer `swCRTdesign::swPwr`.
    - `BCEA` for `mb_icer` and `mb_ceac` (floating-point agreement;
      `test-bcea-equivalence.R`).
    - `cobalt` for `mb_balance_table` SMD on balanced samples
      (within `1e-8`; `test-cobalt-equivalence.R`).
* `mb_stepped_wedge` `formula` argument removed in favour of the
  single Hemming/Woertman closed-form approximation, which is
  documented as approximate (vs the exact Hussey-Hughes variance
  computed by `swCRTdesign`). The earlier `formula = "hussey_hughes"`
  branch was researcher-derived and not externally verifiable; it
  has been removed before the package leaves disk.
* `mb_balance_table()` added for pre-treatment balance checks (mean, SD,
  standardised mean difference, Welch t / chi-squared p, imbalance flag
  at user-controlled threshold).
* `mb_stepped_wedge(formula = c("hemming", "hussey_hughes"))`: choose
  between the Woertman/Hemming closed-form correction (default) and the
  Hussey-Hughes (2007) closed form. Both assume balanced design,
  complete data, no time-by-treatment interaction; for non-standard
  designs use `swCRTdesign` or `clusterPower`.
* `quiet = FALSE` argument added to `mb_did_2x2()`, `mb_its()`, and
  `mb_event_study()`. The print method now appends a one-line reminder
  that the estimator is canonical and points to specialist packages
  (`fixest`, `did`, `sandwich`) for staggered adoption, autocorrelation,
  or production work. Set `quiet = TRUE` to suppress.
* `cluster` argument added to `mb_event_study()`, mirroring
  `mb_did_2x2()`: cluster-robust SEs via CR1 with the Stata-style
  finite-sample correction `(G/(G-1)) * (N-1)/(N-K)`.
* `mb_power()` `@details` now states the normal-approximation
  assumption explicitly and points to `pwr::pwr.t.test` for small N
  (where the noncentral-t form differs by ~1-2 percentage points).
* 35 exported functions across 10 families: theory of change, evaluation
  planning, power and design, Maryland Scientific Methods Scale,
  Magenta Book confidence rating, lightweight estimators
  (difference-in-differences, interrupted time series, event study),
  cost-effectiveness analysis (CEA, ICER, CEAC, INB, QALY, DALY),
  realist / theory-based scaffolding, reporting, lookups.
* Bundled rubric and reference tables in `inst/extdata/` covering the
  five-level Maryland SMS rubric, the three-level magentabook
  confidence rubric (synthesised across What Works Centre traditions),
  reference intra-class correlation values across UK policy domains
  (education, health, employment, local government, criminal justice,
  housing) tagged with a `value_source` flag distinguishing direct
  table quotations from researcher synthesis, and the canonical
  Magenta Book evaluation question taxonomy. Vintage and provenance
  metadata accessible via `mb_data_versions()`.
* Provenance is explicit: see the README "Bundled rubrics: provenance"
  section for what is verbatim from primary sources and what is
  magentabook synthesis.
* Cross-validated against canonical reference implementations (when
  installed): power and sample size vs `pwr`, cluster-robust SEs vs
  `sandwich`. See `tests/testthat/test-pwr-equivalence.R` and
  `tests/testthat/test-sandwich-equivalence.R`.
* Pure computation: no network calls, no API keys.
* Designed as the evaluation companion to the appraisal package
  `greenbook`. See the vignette
  *Cost-effectiveness with magentabook and greenbook* for an end-to-end
  worked example.
