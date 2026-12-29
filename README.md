
<!-- README.md is built from README.Rmd. Edit that file. -->

# magentabook

[![CRAN
status](https://www.r-pkg.org/badges/version/magentabook)](https://CRAN.R-project.org/package=magentabook)
[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/magentabook)](https://CRAN.R-project.org/package=magentabook)
[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/magentabook)](https://CRAN.R-project.org/package=magentabook)
[![R-CMD-check](https://github.com/charlescoverdale/magentabook/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/charlescoverdale/magentabook/actions/workflows/R-CMD-check.yaml)
[![License:
MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

**magentabook** does two calculations that come up when evaluating a
policy: how big the study needs to be, and which option was better
value.

## What is the Magenta Book?

The [Magenta
Book](https://www.gov.uk/government/publications/the-magenta-book) is HM
Treasury’s guidance on evaluation: finding out whether a policy worked,
how, and whether it was worth the money. It is the partner of the Green
Book, which covers the decision to go ahead in the first place. The
current edition came out in May 2026.

Two of its questions need arithmetic:

- **Is the study big enough?** The Magenta Book asks evaluators to work
  out how likely their study is to detect the effect they hope for, and
  to publish the answer. A study that is too small can miss a policy
  that works, or find an effect that isn’t there. This gets harder when
  a policy reaches whole schools, surgeries or towns at once, because
  people in the same place are alike.
- **Was it value for money?** Two programmes with the same kind of
  outcome can be compared by what each extra unit of outcome costs.

The Magenta Book says what to calculate, and leaves the formulas to you.
Teams often type them into a spreadsheet for each project, and a mistake
in one is hard to see. `magentabook` has ten functions for the job. Each
calculation is tested against other software, the model behind it, or an
answer worked out by hand.

It is not an official HM Treasury product.

## How is this different from what already exists?

R has good packages for each part.
[pwr](https://CRAN.R-project.org/package=pwr) sizes studies that assign
people one by one,
[swCRTdesign](https://CRAN.R-project.org/package=swCRTdesign) covers
trials that start in one place after another, and
[BCEA](https://CRAN.R-project.org/package=BCEA) and
[hesim](https://CRAN.R-project.org/package=hesim) cover health economics
in depth. Use them when one part is your whole job.

`magentabook` is for the evaluator who needs a sound answer to several
of these in an afternoon. It has one style throughout, uses only base R,
and includes published figures for how alike people in the same school,
or in primary care, are, with their sources.

## Installation

``` r
install.packages("magentabook")

# Or install the development version from GitHub
# install.packages("devtools")
devtools::install_github("charlescoverdale/magentabook")
```

This page describes the development version. The version on CRAN, 0.1.1,
has 35 functions and some errors: the [change
log](https://github.com/charlescoverdale/magentabook/blob/main/NEWS.md)
lists them.

## Examples

Suppose you are evaluating a reading programme for primary schools.

### 1. How many pupils do we need?

You hope to detect an effect of 0.3 standard deviations, and could
choose pupils one by one:

``` r
library(magentabook)
mb_sample_size(effect_size = 0.3)
#> [1] 176
```

That is 176 pupils in each group, for an 80 per cent chance of detecting
the effect if it is real.

### 2. What if whole schools take part?

Pupils in one school have teachers and a neighbourhood in common, so 30
pupils from one school tell you less than 30 from thirty schools. The
intra-class correlation (ICC) measures how alike they are:

``` r
mb_icc_reference(domain = "education")[c("outcome", "icc_low", "icc_central", "icc_high")]
#>                outcome icc_low icc_central icc_high
#> 1   attainment_primary   0.204       0.245    0.271
#> 2 attainment_secondary   0.174       0.196    0.250

design <- mb_cluster_design(individuals_per_cluster = 30, icc = 0.245, effect_size = 0.3)
design$clusters_per_arm
#> [1] 49
```

You now need 49 schools in each group, or 1,470 pupils: 8 times as many
as before. The figures come from tests of reading in American schools,
before allowing for earlier results.

### 3. We can only afford ten schools in each group. What could we detect?

``` r
mde <- mb_cluster_design(individuals_per_cluster = 30, icc = 0.245, n_clusters = 10)$mde
round(mde, 2)
#> [1] 0.69
```

Only an effect of 0.69 standard deviations or more has an 80 per cent
chance of being found, and that is over twice what you hoped for. The
effect you hoped for would be found 23 per cent of the time. It is
better to know that before the study than after it.

### 4. Was the better programme worth the extra money?

Say the standard programme costs GBP 1m and helps 200 children to reach
the expected level. An enhanced one costs GBP 1.5m and helps 300:

``` r
mb_icer(cost_a = 1e6, effect_a = 200, cost_b = 1.5e6, effect_b = 300,
        wtp = c(4000, 6000), label_a = "Standard", label_b = "Enhanced")
#> Enhanced compared with Standard
#>   Extra cost:    500,000
#>   Extra effect:  100
#>   Cost per extra unit of effect: 5,000
#>   Net benefit at 4,000 per unit: -100,000
#>   Net benefit at 6,000 per unit: 100,000
```

Each extra child helped costs GBP 5,000. If you value that at GBP 6,000,
the enhanced programme is worth it. At GBP 4,000 it is not.

### 5. How sure can we be?

The costs and effects are estimates. Draw many possible values, and see
how often the enhanced programme comes out ahead:

``` r
set.seed(1)
extra_cost   <- rnorm(5000, mean = 500000, sd = 100000)
extra_effect <- rnorm(5000, mean = 100, sd = 25)
curve <- mb_ceac(extra_cost, extra_effect, wtp_grid = seq(0, 10000, by = 250))

par(mar = c(4.5, 4.5, 2.5, 1), las = 1, bty = "l")
plot(curve$wtp / 1000, 100 * curve$prob_cost_effective, type = "l", lwd = 2, col = "#1f4e79",
     xlim = c(0, 10), ylim = c(0, 100), xaxs = "i", yaxs = "i",
     xlab = "Value of each extra child helped (GBP thousand)", ylab = "Per cent of draws")
abline(h = 50, lty = 3, col = "grey50")
title("How often the enhanced programme is worth its cost", adj = 0, font.main = 1)
```

<img src="man/figures/README-ceac-1.png" alt="Line chart. The chance that the enhanced programme is worth its cost rises from near zero when each extra child helped is valued at nothing to over 90 per cent at GBP 10,000, and passes one half at about GBP 5,000."  />

This is called a cost-effectiveness acceptability curve. It answers the
question a finance director will ask: how high would our valuation need
to be before we could be confident?

## Functions

### Size of the study

| Function | What it gives |
|----|----|
| `mb_sample_size()` | People needed in each group, for means or proportions |
| `mb_mde()` | The smallest effect a study of a given size can detect |
| `mb_power()` | The chance of detecting a given effect |
| `mb_cluster_design()` | The same, when whole schools, surgeries or towns are assigned |
| `mb_stepped_wedge()` | How much larger a study must be when places start one after another. Its help shows how to turn that into the smallest effect it can detect |
| `mb_icc_reference()` | Published figures for how alike people in one school, or in primary care, are |

### Value for money

| Function    | What it gives                                          |
|-------------|--------------------------------------------------------|
| `mb_icer()` | Cost of each extra unit of outcome, and net benefit    |
| `mb_ceac()` | How often an option is worth its cost, over many draws |
| `mb_qaly()` | Quality-adjusted life years                            |

### Strength of the evidence

| Function | What it gives |
|----|----|
| `mb_sms_explain()` | The five levels of the Maryland Scientific Methods Scale, and the designs that reach each |

### Good to know

- **An effect size is in standard deviations** of the outcome, unless
  you ask for proportions.
- **ICCs differ a lot** between outcomes and countries. The table has
  only three rows, and two of them are for reading tests in American
  schools. Use your own estimate if you have one.
- **Earlier results help a lot.** If pupils sat a test before the
  programme, enter the share of the variance it explains as `r2_cluster`
  and `r2_individual`. In a published example that cuts the schools
  needed from 71 in each group to 18. Do not enter an adjusted ICC
  instead: it leaves out most of the gain.
- **Allow for people who drop out, and for places of different sizes.**
  Both make a study weaker, and the help for `mb_cluster_design()` says
  by how much.
- **Results are checked** against `power.t.test()`, the pwr and
  swCRTdesign packages, simulation, and published tables.

## Academic references

- HM Treasury (2026). [The Magenta Book: Central Government guidance on
  evaluation](https://www.gov.uk/government/publications/the-magenta-book).
  Section 3.5.1 covers power calculations, and Annex A covers
  cost-effectiveness.
- Hedges, L. V. and Hedberg, E. C. (2007). Intraclass correlation values
  for planning group-randomized trials in education. *Educational
  Evaluation and Policy Analysis*, 29(1), 60-87.
  [doi:10.3102/0162373707299706](https://doi.org/10.3102/0162373707299706).
  The source of the school ICCs.
- Hussey, M. A. and Hughes, J. P. (2007). Design and analysis of stepped
  wedge cluster randomized trials. *Contemporary Clinical Trials*,
  28(2), 182-191.
  [doi:10.1016/j.cct.2006.05.007](https://doi.org/10.1016/j.cct.2006.05.007).
  The model behind `mb_stepped_wedge()`.
- Fenwick, E., Claxton, K. and Sculpher, M. (2001). Representing
  uncertainty: the role of cost-effectiveness acceptability curves.
  *Health Economics*, 10(8), 779-787.
  [doi:10.1002/hec.635](https://doi.org/10.1002/hec.635). How to read
  the curve in example 5.

## Related packages

| Package | What it does |
|----|----|
| [greenbook](https://github.com/charlescoverdale/greenbook) | Appraisal under HM Treasury’s Green Book: discounting, optimism bias, carbon values |
| [ivcheck](https://github.com/charlescoverdale/ivcheck) | Tests whether an instrumental variable is valid |
| [fixest](https://CRAN.R-project.org/package=fixest), [did](https://CRAN.R-project.org/package=did) | Difference-in-differences and event studies |
| [cobalt](https://CRAN.R-project.org/package=cobalt) | Whether treated and comparison groups are balanced |
| [pwr](https://CRAN.R-project.org/package=pwr), [swCRTdesign](https://CRAN.R-project.org/package=swCRTdesign) | Other power calculations and stepped-wedge designs |

## Licence

The package is under the MIT licence. The Magenta Book is Crown
copyright, under the [Open Government Licence
v3.0](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/).

Please report problems at [GitHub
Issues](https://github.com/charlescoverdale/magentabook/issues).

## Keywords

policy evaluation, Magenta Book, HM Treasury, statistical power, sample
size, minimum detectable effect, cluster randomised trials, stepped
wedge, cost-effectiveness, QALY, impact evaluation
