
# magentabook

[![CRAN
status](https://www.r-pkg.org/badges/version/magentabook)](https://CRAN.R-project.org/package=magentabook)
[![R-CMD-check](https://github.com/charlescoverdale/magentabook/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/charlescoverdale/magentabook/actions/workflows/R-CMD-check.yaml)
[![License:
MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

Ten functions for two calculations that come up when evaluating a policy
under HM Treasury’s [Magenta
Book](https://www.gov.uk/government/publications/the-magenta-book): how
big the study needs to be, and which option is better value. It uses
only base R. It is not an official HM Treasury product.

| Question | Functions |
|----|----|
| How many people? | `mb_sample_size()`, `mb_mde()`, `mb_power()` |
| How many schools, GP practices or other groups? | `mb_cluster_design()`, `mb_stepped_wedge()`, `mb_icc_reference()` |
| Which option is better value? | `mb_icer()`, `mb_ceac()`, `mb_qaly()` |
| What can the design show? | `mb_sms_explain()` |

## Installation

``` r
# This version
remotes::install_github("charlescoverdale/magentabook")

# The CRAN version, 0.1.1, is older and has 35 functions. NEWS.md lists its errors.
install.packages("magentabook")
```

## How big does the study need to be?

To detect an effect of 0.3 standard deviations, assigning people one by
one:

``` r
library(magentabook)
mb_sample_size(effect_size = 0.3)
#> [1] 176
```

That is in each arm, for 80 percent power. If whole schools are
assigned, 30 pupils from each, with an intra-class correlation of 0.2:

``` r
design <- mb_cluster_design(individuals_per_cluster = 30, icc = 0.2, effect_size = 0.3)
design$clusters_per_arm
#> [1] 41
```

With only 10 schools in each arm, the smallest effect the trial can
detect, in standard deviations, is:

``` r
mb_cluster_design(individuals_per_cluster = 30, icc = 0.2, n_clusters = 10)$mde
#> [1] 0.6308011
```

## Which option is better value?

``` r
mb_icer(cost_a = 1e6, effect_a = 200, cost_b = 1.5e6, effect_b = 300,
        wtp = c(4000, 6000), label_a = "Status quo", label_b = "Enhanced")
#> Enhanced compared with Status quo
#>   Extra cost:    500,000
#>   Extra effect:  100
#>   Cost per extra unit of effect: 5,000
#>   Net benefit at 4,000 per unit: -100,000
#>   Net benefit at 6,000 per unit: 100,000
```

A net benefit above zero favours the second option. `mb_ceac()` does the
same sum for many draws, to show how sure you can be.

## How it is checked

The tests compare the results with other software, or with the
underlying model:

- power for two means with base R’s `power.t.test()`, and for two
  proportions with the pwr package
- cluster trials with a t-test on the cluster means, and by simulation
- stepped-wedge trials with the variance from the Hussey and
  Hughes (2007) model, and with the swCRTdesign package
- intra-class correlations with the published tables
- the Maryland scale with the [What Works Centre for Local Economic
  Growth’s
  version](https://whatworksgrowth.org/resource-library/the-maryland-scientific-methods-scale-sms/)

## For other jobs

| Job | Package |
|----|----|
| Difference-in-differences and event studies | [fixest](https://CRAN.R-project.org/package=fixest), [did](https://CRAN.R-project.org/package=did) |
| Balance tables | [cobalt](https://CRAN.R-project.org/package=cobalt) |
| Other power calculations | [pwr](https://CRAN.R-project.org/package=pwr) |
| Other stepped-wedge designs | [swCRTdesign](https://CRAN.R-project.org/package=swCRTdesign) |
| Appraisal under the Green Book | [greenbook](https://CRAN.R-project.org/package=greenbook) |

Report a problem at [GitHub
issues](https://github.com/charlescoverdale/magentabook/issues).
