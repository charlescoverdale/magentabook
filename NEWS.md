# magentabook (development version)

## Corrected claims about sources

* The help and README no longer say that the Maryland scale is the What
  Works Network's standard, or that the Education Endowment Foundation,
  the College of Policing, the Early Intervention Foundation and the
  Justice Data Lab use it. The first two have scales of their own. The
  What Works Centre for Local Economic Growth does use an adjusted form.

* `mb_confidence()`: the three-level rubric was written for this package.
  It is not a synthesis of What Works Centre scales, and the Magenta Book
  has no confidence ratings.

* `mb_balance_table()`: the averaged-SD form is Austin's (2009). Stuart
  (2010) divides by the treated group's SD. The Magenta Book does not
  ask for a balance table.

* `mb_qaly()` cites NICE's current manual (PMG36). The title it gave belongs
  to the 2013 guide that the manual replaced.

## Bug fixes

These came from an audit of every exported function against independent
calculations. The difference-in-differences, event-study, power and
acceptability-curve calculations were correct. The most serious fault was
in the stepped-wedge function: recheck any sample size taken from it.

* `mb_stepped_wedge()` now returns the exact design effect for the Hussey
  and Hughes (2007) model. The formula was wrong, not approximate.
  **Results change**: with 5 periods, 20 people per cluster per period
  and an ICC of 0.05, `deff_sw` was 1.77 and is now 2.86. Across common
  designs the old figure ran from a third to two and a half times the
  right one. `deff_cluster` is unchanged; `correction_factor` is new. At
  least 3 periods are now needed, because with 2 the effect cannot be
  separated from time.

* `mb_stepped_wedge()` counts every cluster in `n_total`. **Results
  change**: 5 periods with 4 clusters crossing at each of the 4 steps and
  20 people gave 400 and now gives 1,600.

* `mb_did_2x2()` and `mb_event_study()` no longer count unused levels of
  a factor `cluster` as clusters. **Results change** after subsetting
  data with a factor id: with 12 clusters left of 100, a standard error
  of 0.315 is now 0.327.

* `mb_did_2x2()` and `mb_event_study()` stop when `cluster` has missing
  values. Those rows counted in the estimate but not in its standard
  error, which was too small.

* `print()` and `summary()` of a `mb_did_2x2()` result give the level of
  the interval. They said 95% whatever `alpha` was. The result now
  includes `alpha`.

* `mb_balance_table()` flags a covariate that separates the two arms
  completely, with an infinite `smd`. It reported such covariates as
  balanced. `imbalanced` is `NA`, not `FALSE`, when an arm has fewer than
  two values. Unused factor levels are left out, and a covariate that is
  the same everywhere has an `smd` of 0, not `NA`.

* `mb_mde()` stops when no increase from the baseline can be detected,
  as with a baseline of 95% and 20 people per arm. It returned a small
  effect that the study could not detect.

* `mb_qaly()` counts a part-year as a part. **Results change** when
  `years` is not whole and a discount rate or a vector of utilities is
  given: a utility of 0.8 for 2.5 years at 3.5% gave 2.32 and now gives
  1.95.

* `mb_its()` drops the last `lag` observations before the intervention,
  as documented. It treated `lag` as a span of time. **Results change**
  unless `time` goes up in ones: `lag = 1` on quarterly data with time in
  years dropped 4 rows and now drops 1.

* `mb_its()` works when `time` holds large numbers, such as seconds. It
  stopped and said that observations were missing.

* `mb_icer()` returns `NA` for the ICER when one option dominates, as
  documented. **Results change**: it returned a negative ratio, which
  means nothing on its own. The help page now says that the ICER is
  positive when the new option costs less and achieves less.

* `mb_power()`, `mb_mde()` and `mb_sample_size()` stop when `p1`, `p2` or
  `baseline` is given without `type = "proportion"`, and when `sd` is not
  positive. `mb_mde(500, baseline = 0.4)` ignored the baseline and
  returned 0.177, a standardised effect.

* `mb_confidence()` stops when `rating` is left out, and
  `mb_counterfactual()` when `source` is left out. They recorded "high"
  and "rct".

* `mb_to_word()` and `mb_to_excel()` include the methods, timing,
  governance and budget of the evaluation plan, and the assumptions and
  external factors of the theory of change. Excel also has the scope.

* Text containing braces prints as written in `mb_cea()` and
  `mb_contribution_claim()` results, rather than being run as code.
  `mb_to_latex()` escapes special characters in the name.

* `mb_did_2x2()`, `mb_event_study()` and `mb_balance_table()` say when
  `treated` or `post` is not logical or 0/1. A value of 2 was accepted as
  treated.

## Data

* `mb_icc_reference()` now gives the published figures in the three rows
  where the source could be checked. **Results change**: the central
  value for primary attainment was 0.15 and is now 0.245, for secondary
  attainment 0.13 and now 0.196 (Hedges and Hedberg 2007, Table 2, US
  schools, not adjusted for prior attainment), and for GP practice
  outcomes 0.05 and now 0.010 (Adams et al. 2004).

* The other 11 rows keep their values but are labelled "illustrative" in
  `value_source`, because no published source was found for them. They
  cited reports without naming them, or papers without those figures.

## Documentation

* Four references had the wrong DOI: Woertman et al. (2013), Adams et al.
  (2004), Campbell et al. (2001) and Card and Krueger (1994).

* The `mb_sms_rate()` example rates a difference-in-differences study at
  Level 4, as the bundled rubric does, not Level 5. The help page no
  longer says that the Magenta Book adopts the Maryland scale.

* The cost-effectiveness vignette follows the October 2026 Green Book: 3
  percent for costs and health, with the value of health raised by 2
  percent a year. Its `greenbook` code now runs, and it uses NICE's
  current range of GBP 25,000 to GBP 35,000.

## Earlier changes

* `mb_balance_table()` now works with `data =`. Passing the treatment
  as a column name (`mb_balance_table("treat", data = d)`) failed with
  an indexing error, and passing it as a column (`data$treat`) kept the
  treatment itself in the table as a covariate. Both forms now check
  every column except the treatment, as documented.
* The `cobalt` cross-check now covers unbalanced samples. Its comment
  wrongly said `cobalt`'s pooled SD is weighted by degrees of freedom;
  it is the same equal-weighted form `mb_balance_table()` uses, so the
  test can and now does check unequal group sizes, where the two
  pooled-SD forms disagree.
* The `BCEA` cross-check now reads the ICER, CEAC and expected
  incremental benefit from the object `BCEA::bcea()` returns.
  Previously it built a `bcea` object and then compared magentabook
  with hand-computed formulas, so it never tested against `BCEA`.
* `mb_event_study()` no longer lets treated observations outside the
  `[-leads, lags]` window fall into the `event_time = -1` reference
  category. Previously, whenever the panel ran beyond the window (for
  example 20 periods with the default `leads = 3, lags = 3`), the
  reference mixed the pre-treatment period with treated post-window
  periods, shifting every coefficient by the average effect in those
  periods. With a constant true effect of 1, pre-treatment
  coefficients came out near -0.8 and post-treatment coefficients
  between 0.1 and 0.6. Results change for any panel longer than the
  window. A new `endpoints` argument bins out-of-window event times
  into the endpoint dummies (`"bin"`, the default, following
  Schmidheiny and Siegloch 2023) or drops them (`"drop"`). The result
  gains `endpoints`, `binned_range` and `n_dropped`, and the print
  method reports which event times each endpoint covers.
* `mb_event_study()` documentation no longer says standard errors are
  OLS only; `cluster` gives CR1 cluster-robust errors.
* New tests check `mb_event_study()` against `lm()` with binned
  dummies and `sandwich::vcovCL()`, and confirm it recovers known
  effects exactly in noiseless panels.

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
