# magentabook

[![CRAN status](https://www.r-pkg.org/badges/version/magentabook)](https://CRAN.R-project.org/package=magentabook) [![CRAN downloads](https://cranlogs.r-pkg.org/badges/magentabook)](https://cran.r-project.org/package=magentabook) [![Total Downloads](https://cranlogs.r-pkg.org/badges/grand-total/magentabook)](https://CRAN.R-project.org/package=magentabook) [![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable) [![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

Policy-evaluation primitives from the HM Treasury Magenta Book, in R.

Aligned with the May 2026 republication of the Magenta Book. Coverage of new 2026 content (Test and Learn annex, value-for-money expansion including Four Es and SROI, place-based evaluation, AI in evaluation, research transparency / TIGER) is planned in subsequent releases.


## What is the Magenta Book?

The [Magenta Book](https://www.gov.uk/government/publications/the-magenta-book) is HM Treasury's guidance on how to evaluate policies, programmes, and projects funded by UK central government. It is the evaluation companion to the Green Book (which covers appraisal). Together they bookend the full ROAMEF cycle: rationale, objectives, appraisal, monitoring, evaluation, feedback. The current edition is the May 2026 republication, which moves the centre of gravity from "measuring what happened" to "learning how to improve in real-time".

The guidance covers four core areas:

- **Theory of change**: a structured logic model linking inputs, activities, outputs, outcomes, and impact, with explicit assumptions and external factors.
- **Evaluation design**: process, impact, and economic evaluation questions; counterfactual definition; choice of methods.
- **Quantitative methods**: power and minimum-detectable-effect calculations; randomised, quasi-experimental, and theory-based approaches.
- **Economic evaluation**: cost per outcome, incremental cost-effectiveness ratios, acceptability curves, QALYs / DALYs.

The Magenta Book is supplemented by sector-specific guidance (DESNZ, DfT, DHSC) and by the What Works Network's confidence-rating taxonomy.


## How is it used?

A practitioner planning or reporting a Magenta Book evaluation typically:

1. Builds a theory of change linking inputs, activities, outputs, outcomes, and impact.
2. Defines evaluation questions tagged by type (process, impact, economic, value-for-money).
3. Specifies a counterfactual and chooses an estimation strategy compatible with the desired Maryland SMS level.
4. Runs power / minimum-detectable-effect calculations to size the study, accounting for clustering when relevant.
5. Estimates impacts (RCT, DiD, ITS, event-study, RD, IV, synthetic control), then summarises confidence using a structured rubric.
6. Layers on cost-effectiveness analysis: cost per outcome, ICER, acceptability curves, INB.
7. Reports the bundle as a single evaluation report, including provenance for every rubric and reference value used.

Today, this is mostly assembled in Word documents and spreadsheets, with sample-size formulas hand-typed from textbooks and confidence rubrics copied from PDFs. `magentabook` puts the same primitives in R so an evaluation becomes code that can be tested, reviewed, and reproduced.


## Why this package?

No existing R or Python package implements the Magenta Book. UK evaluation practitioners hand-roll the same theory-of-change templates, sample-size formulas, and confidence rubrics every project. The arithmetic is simple but the framework is large, and the parameters change: the SMS rubric is a five-level table, ICCs vary by domain, the Magenta Book confidence rubric has three levels with explicit dimensions.

`magentabook` solves three problems:

- **Reproducibility**: every result object carries the package vintage. `mb_data_versions()` shows source and last-updated date for every bundled rubric and reference table.
- **Auditability**: evaluations are code, not Word documents. Reviewers can run the tests, inspect the inputs, verify the outputs.
- **Composability**: pairs cleanly with `greenbook` so the same R session covers appraisal and evaluation.

The package is pure computation: no network calls, no API keys. Bundled rubric and reference tables in `inst/extdata/` are refreshed via `data-raw/` scripts.


## Installation

```r
install.packages("magentabook")

# Development version:
# install.packages("remotes")
remotes::install_github("charlescoverdale/magentabook")
```


## Quick start

```r
library(magentabook)

# Theory of change for a skills programme
toc <- mb_theory_of_change(
  inputs     = c("GBP 50m grant", "12 FTE programme team"),
  activities = c("Design training", "Deliver workshops"),
  outputs    = c("500 workshops delivered", "8000 attendees"),
  outcomes   = c("Improved skills", "Increased confidence"),
  impact     = "Higher employment among the target group",
  assumptions = "Workshops cause skills uplift",
  external_factors = "Macro labour market remains stable",
  name = "Skills uplift programme"
)
mb_logframe(toc)

# Power and sample size
mb_sample_size(effect_size = 0.3, power = 0.8)
mb_mde(n_per_group = 500, type = "proportion", baseline = 0.4)
mb_cluster_design(individuals_per_cluster = 30, icc = 0.05, n_clusters = 20)

# Maryland SMS rating + confidence
mb_sms_rate(level = 4, study = "DiD on admin data",
            design = "Difference-in-differences with matched comparison")
mb_confidence(
  rating                 = "medium",
  question               = "Did the policy raise employment",
  evidence_strength      = "One Level 4 DiD; one Level 3 matched cohort",
  methodological_quality = "Adequate; parallel trends plausible",
  generalisability       = "Findings established in a single region",
  rationale              = "Effect direction consistent across two studies"
)

# Cost-effectiveness
mb_cea(cost = 1e6, effect = 250, label = "Workshop programme")
mb_icer(cost_a = 1e6, effect_a = 200,
        cost_b = 1.5e6, effect_b = 300,
        label_a = "Status quo", label_b = "Enhanced")

# Quick estimators
set.seed(1)
n <- 400
treated <- rep(c(0, 1), each = n / 2)
post    <- rep(c(0, 1), times = n / 2)
y       <- 0.4 * treated * post + rnorm(n)
mb_did_2x2(y, treated, post)

# Inspect bundled vintages
mb_data_versions()
```


## Function inventory

| Family | Functions |
|---|---|
| Theory of change | `mb_theory_of_change()`, `mb_logframe()`, `mb_assumptions()` |
| Planning | `mb_evaluation_plan()`, `mb_questions()`, `mb_counterfactual()`, `mb_stakeholders()`, `mb_balance_table()` |
| Power and design | `mb_power()`, `mb_mde()`, `mb_sample_size()`, `mb_cluster_design()`, `mb_stepped_wedge()`, `mb_icc_reference()` |
| Maryland SMS | `mb_sms_rate()`, `mb_sms_explain()` |
| Confidence | `mb_confidence()`, `mb_confidence_summary()` |
| Estimators | `mb_did_2x2()`, `mb_its()`, `mb_event_study()` |
| Cost-effectiveness | `mb_cea()`, `mb_icer()`, `mb_ceac()`, `mb_inb()`, `mb_qaly()`, `mb_daly()` |
| Realist / theory-based | `mb_cmo()`, `mb_contribution_claim()` |
| Reporting | `mb_evaluation_report()`, `mb_to_word()`, `mb_to_excel()`, `mb_to_latex()` |
| Lookups | `mb_data_versions()`, `mb_schedule_table()` |


## Bundled data sources

| Dataset | Source | Notes |
|---|---|---|
| Maryland SMS rubric | Sherman et al. (1997); not named in Magenta Book (2026) but widely used across UK What Works Centres (EEF, College of Policing, Justice Data Lab) | 1-5 rubric: design examples, causal inference, typical uses |
| Confidence rubric | Synthesis across What Works Centre traditions | 3-level rubric: evidence strength, methodological quality, generalisability |
| ICC reference values | Hedges & Hedberg (2007) for school attainment; Adams et al. (2004) for GP practices; the rest are illustrative | Low / central / high ICCs for planning, not adjusted for prior attainment |
| Question taxonomy | Magenta Book (2026, Chapter 1.8 and Chapter 2) | 19 canonical evaluation questions tagged by type and method |

All datasets are refreshed via the scripts in `data-raw/`. Vintages are visible via `mb_data_versions()`.


## Bundled rubrics: provenance

Decision-grade use depends on knowing what is a direct quotation and what is a researcher synthesis. magentabook is explicit about this:

| Bundled item | Status | What is verbatim | What is magentabook synthesis |
|---|---|---|---|
| **Maryland SMS levels 1-5** | Verbatim numeric scale | The five-level structure is direct from Sherman et al. (1997) | Word labels (Weakest / Weak / Moderate / Strong / Strongest) follow What Works UK / EEF convention. The design-examples and typical-use columns are practitioner-oriented synthesis. |
| **Magenta Book confidence rubric** | Synthesis | The three-level high / medium / low structure aligns with the value-for-money framing of the Magenta Book (HM Treasury, 2026, Chapter 3.6 and Annex A Section A3) | The full rubric is *not* a direct quotation from the Magenta Book. It is synthesised from EEF (5 padlocks), Early Intervention Foundation (Foundation Standards), College of Policing (1-5 scale), and Justice Data Lab (red / amber / green) confidence traditions. |
| **ICC reference values** | Mixed | The rows flagged `"table_quote"` in `value_source`: school attainment (Hedges & Hedberg 2007, Table 2, US schools, not adjusted for prior attainment) and GP practice outcomes (Adams et al. 2004) | The other 11 rows, flagged `"illustrative"`, are planning values chosen for this package and not taken from a published source. Compute ICCs from baseline data before relying on either in a published power calculation. |
| **Question taxonomy** | Verbatim structure | The four types (process, impact, economic, value-for-money) and their canonical questions are from Magenta Book (2026, Chapter 1.8 and Chapter 2) | Sub-types (e.g. "attribution", "fidelity") are conventional categories used across HMG evaluation practice. |

Practitioner rule: use the *structure* of the bundled rubrics with confidence; substitute your project-specific *content* (rubric values, ICC estimates) where decision-grade reporting requires it.


## Cross-validation

The arithmetic primitives are cross-validated against the canonical
reference implementations on every `R CMD check` (when the optional
packages are installed):

- **Power and sample size** vs `pwr` (`pwr.t.test`, `pwr.2p.test`):
  agreement within ~2-3 percentage points of power, ~5 per arm on
  required N. Discrepancy reflects magentabook's normal-approximation
  vs `pwr`'s noncentral t.
- **Cluster-robust SEs** in `mb_did_2x2` vs `sandwich::vcovCL` with
  `type = "HC1"`: agreement to within `1e-6`. The CR1 estimator and
  the Stata-style finite-sample correction `(G/(G-1)) * (N-1)/(N-K)`
  are implemented identically.
- **DiD point estimate** vs `lm(y ~ treated * post)$coefficients`:
  agreement to floating-point precision.
- **Stepped-wedge design effect** vs a generalised least squares
  calculation of the Hussey-Hughes variance: agreement to
  floating-point precision, and to the same power as
  `swCRTdesign::swPwr`. Both assume different individuals in each
  period and the same number of clusters crossing at each step.
- **ICER and CEAC** vs `BCEA`: `mb_icer` agrees with `BCEA::bcea`
  point ICER to floating-point precision; `mb_ceac` produces
  identical CEAC probabilities for the same draws.
- **Standardised mean difference** in `mb_balance_table` vs
  `cobalt::bal.tab` with `s.d.denom = "pooled"`: agreement to
  `1e-8` on balanced samples (where the equal-weighted and
  df-weighted pooled-SD forms coincide).

See the `tests/testthat/test-*-equivalence.R` files for the full test
grids.


## What this package is not

`magentabook` provides framework primitives plus light-weight versions of the most common quantitative methods. For production-grade quasi-experimental estimation, use the specialist packages:

- Heterogeneous-treatment-effect difference-in-differences: `did`, `didimputation`, `fixest::feols(... sunab(...))`
- Synthetic control: `Synth`, `tidysynth`, `augsynth`
- Regression discontinuity: `rdrobust`, `rddtools`
- Instrumental variables: `ivreg`, `fixest::feols(... | ... ~ ... )`, `ivcheck` for diagnostics
- Conformal prediction: `predictset`
- Cluster-robust inference: `sandwich`, `clubSandwich`

The light-weight implementations of `mb_did_2x2`, `mb_its`, and `mb_event_study` are deliberately canonical: they are useful for sanity checks, teaching, and headline estimates, and each docstring points to the right specialist package for production work.


## Related packages

`greenbook` is the companion appraisal package. Together, `greenbook` + `magentabook` cover the full appraisal-to-evaluation spine.

```r
# Appraisal: discount future net benefits to present value
greenbook::gb_npv(cashflow = c(-100, 30, 30, 30, 30, 30))

# Evaluation: did the realised effect justify the cost?
magentabook::mb_icer(cost_a = 1e6, effect_a = 200,
                     cost_b = 1.5e6, effect_b = 300)
```

See the vignette "Cost-effectiveness with magentabook and greenbook" for a worked end-to-end example.

| Package | Description |
|---|---|
| [`greenbook`](https://github.com/charlescoverdale/greenbook) | HM Treasury Green Book CBA primitives (STPR, NPV, optimism bias, distributional weights, METB, DESNZ carbon, VPF, WELLBYs) |
| [`ivcheck`](https://github.com/charlescoverdale/ivcheck) | IV diagnostics (LATE-assumption falsification for evaluation impact estimates) |
| [`predictset`](https://github.com/charlescoverdale/predictset) | Conformal prediction intervals (uncertainty around evaluation point estimates) |
| [`ons`](https://github.com/charlescoverdale/ons) | UK Office for National Statistics data (evaluation outcome data) |
| [`hmrc`](https://github.com/charlescoverdale/hmrc) | HM Revenue & Customs tax data (fiscal-impact evaluations) |


## References

HM Treasury (2026). *The Magenta Book: Central Government Guidance on Evaluation.* London: Crown Copyright. Available at: <https://www.gov.uk/government/publications/the-magenta-book>.

HM Treasury (2026). *The Magenta Book: Annex A, Analytical methods for use within an evaluation.* London: Crown Copyright. Available at: <https://www.gov.uk/government/publications/the-magenta-book>.

Sherman, L. W., Gottfredson, D. C., MacKenzie, D. L., Eck, J., Reuter, P., Bushway, S. (1997). *Preventing Crime: What Works, What Doesn't, What's Promising.* Report to the US Congress.

Cohen, J. (1988). *Statistical Power Analysis for the Behavioral Sciences* (2nd ed.). Lawrence Erlbaum.

Drummond, M. F., Sculpher, M. J., Claxton, K., Stoddart, G. L., Torrance, G. W. (2015). *Methods for the Economic Evaluation of Health Care Programmes* (4th ed.). Oxford University Press.

Woertman, W., de Hoop, E., Moerbeek, M., Zuidema, S. U., Gerritsen, D. L., Teerenstra, S. (2013). Stepped wedge designs could reduce the required sample size in cluster randomized trials. *Journal of Clinical Epidemiology* 66(7). doi:10.1016/j.jclinepi.2013.01.009

Hemming, K., Haines, T. P., Chilton, P. J., Girling, A. J., Lilford, R. J. (2015). The stepped wedge cluster randomised trial: rationale, design, analysis, and reporting. *BMJ* 350.


## Source documents

- [HM Treasury Magenta Book (May 2026 republication)](https://www.gov.uk/government/publications/the-magenta-book)
- [Magenta Book Annex A: Analytical methods for use within an evaluation (May 2026)](https://www.gov.uk/government/publications/the-magenta-book) — theory-based, experimental and quasi-experimental, value for money, synthesis, and generic research methods
- [Test and Learn annex (May 2026)](https://www.gov.uk/government/publications/the-magenta-book) — iterative, system-aware approach to policy development with EXPLORE / CO-DESIGN / TEST / GROW phases
- [Cabinet Office Evaluation Task Force](https://www.gov.uk/government/organisations/evaluation-task-force) — central HMG evaluation guidance
- Sherman, Gottfredson, MacKenzie, Eck, Reuter, Bushway (1997). *Preventing Crime: What Works, What Doesn't, What's Promising.* Report to the US Congress. Original Maryland Scientific Methods Scale.
- Hedges & Hedberg (2007). Intraclass Correlation Values for Planning Group-Randomized Trials in Education. *Educational Evaluation and Policy Analysis* 29(1). doi:10.3102/0162373707299706
- Hemming, Haines, Chilton, Girling, Lilford (2015). The stepped wedge cluster randomised trial. *BMJ* 350. doi:10.1136/bmj.h391
- Drummond, Sculpher, Claxton, Stoddart, Torrance (2015). *Methods for the Economic Evaluation of Health Care Programmes* (4th ed.). Oxford University Press.


## Citation

If you use `magentabook` in published work, please cite via:

```r
citation("magentabook")
```

The package citation and the underlying HM Treasury Magenta Book are both returned.


## Issues

Report bugs or request features at [GitHub Issues](https://github.com/charlescoverdale/magentabook/issues).


## Keywords

policy-evaluation, magenta-book, hm-treasury, theory-of-change, logframe, evaluation-design, power-analysis, sample-size, minimum-detectable-effect, cluster-rct, stepped-wedge, intra-class-correlation, maryland-sms, scientific-methods-scale, what-works, confidence-rating, cost-effectiveness, icer, ceac, qaly, daly, difference-in-differences, interrupted-time-series, event-study, realist-evaluation, contribution-analysis, cabinet-office-evaluation-task-force
