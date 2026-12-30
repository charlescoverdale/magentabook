# Power of a two-sample test. `ncp` is the effect over its standard error, and
# infinite `df` gives the normal distribution.
test_power <- function(ncp, df, alpha, sides) {
  crit <- stats::qt(1 - alpha / sides, df)
  # pt() warns of small losses of precision far out in the tail
  p <- suppressWarnings(stats::pt(crit, df, ncp, lower.tail = FALSE))
  if (sides == 2) p <- p + suppressWarnings(stats::pt(-crit, df, ncp))
  p
}

# The noncentrality at which test_power() reaches `power`
needed_ncp <- function(power, df, alpha, sides) {
  guess <- stats::qt(1 - alpha / sides, df) + stats::qt(power, df)
  stats::uniroot(function(z) test_power(z, df, alpha, sides) - power,
                 c(0, 2 * guess + 10), tol = 1e-10)$root
}

check_test <- function(alpha, sides, power = NULL) {
  check_number(alpha, "alpha", above = 0, below = 1)
  if (!is.null(sides)) check_number(sides, "sides", from = 1, to = 2, whole = TRUE)
  if (!is.null(power)) {
    check_number(power, "power", above = 0, below = 1)
    if (power <= alpha) stop("`power` must be larger than `alpha`.", call. = FALSE)
  }
}

# Stops when an argument is given that the chosen type of test does not use
check_unused <- function(type, sd, ...) {
  given <- names(Filter(Negate(is.null), list(...)))
  if (type == "mean" && length(given)) {
    stop("`", given[1], "` needs `type = \"proportion\"`.", call. = FALSE)
  }
  check_number(sd, "sd", above = 0)
  if (type == "proportion" && sd != 1) {
    stop("`sd` is not used with `type = \"proportion\"`.", call. = FALSE)
  }
}

# The effect in standard deviation units: d for means, Cohen's h for proportions
standard_effect <- function(type, effect_size, sd, p1, p2) {
  check_unused(type, sd, p1 = p1, p2 = p2)
  if (is.null(p1) != is.null(p2)) stop("Give both `p1` and `p2`, or neither.", call. = FALSE)
  if (is.null(p1) == is.null(effect_size)) {
    stop("Give either `effect_size`, or `p1` and `p2` for proportions.", call. = FALSE)
  }
  if (!is.null(p1)) {
    check_number(p1, "p1", above = 0, below = 1)
    check_number(p2, "p2", above = 0, below = 1)
    return(cohens_h(p1, p2))
  }
  check_number(effect_size, "effect_size")
  effect_size / sd
}

cohens_h <- function(p1, p2) 2 * asin(sqrt(p1)) - 2 * asin(sqrt(p2))

#' Power for a two-sample test
#'
#' Computes statistical power for a two-sample test of equal-sized
#' arms: a t-test of two means with a common standard deviation, or a
#' test of two proportions on Cohen's `h` arcsine scale.
#'
#' @param n_per_group Numeric. Sample size per arm, more than 1.
#' @param effect_size Numeric. For `type = "mean"`, the difference in
#'   means, in the units of `sd`. With the default `sd = 1` this is
#'   Cohen's `d`. For `type = "proportion"`, Cohen's `h`, or leave it
#'   out and give `p1` and `p2`.
#' @param sd Numeric. Common standard deviation, for `type = "mean"`
#'   only. Default `1`.
#' @param alpha Numeric in `(0, 1)`. Significance level. Default
#'   `0.05`.
#' @param sides Integer. `2` (two-sided, default) or `1` (one-sided).
#' @param type Character. `"mean"` (default) or `"proportion"`.
#' @param p1,p2 Optional numeric in `(0, 1)`. The two proportions, for
#'   `type = "proportion"`. Give both, and not `effect_size`.
#'
#' @return Numeric scalar in `(0, 1)`: the power.
#'
#' @details
#' For two means, power comes from the noncentral t distribution on
#' \eqn{2n - 2} degrees of freedom, with noncentrality
#' \eqn{d\sqrt{n/2}}, as in [stats::power.t.test()] with `strict = TRUE`.
#'
#' For two proportions, it uses the normal distribution and the arcsine
#' transform \eqn{h = 2\arcsin\sqrt{p_1} - 2\arcsin\sqrt{p_2}}, as in
#' `pwr.2p.test()` in the \pkg{pwr} package. That is loose when events
#' are rare: with fewer than about 5 expected events per arm, use an
#' exact method.
#'
#' These functions are for trials that assign individuals. If whole
#' groups are assigned, use [mb_cluster_design()].
#'
#' @references
#' Cohen, J. (1988). Statistical Power Analysis for the
#' Behavioral Sciences (2nd ed.). Lawrence Erlbaum.
#'
#' HM Treasury (2026). The Magenta Book: Central Government Guidance
#' on Evaluation. Section 3.5.1 on power calculations.
#' <https://www.gov.uk/government/publications/the-magenta-book>.
#'
#' @family power
#'
#' @export
#' @examples
#' mb_power(n_per_group = 200, effect_size = 0.3)
#' mb_power(n_per_group = 500, type = "proportion", p1 = 0.40, p2 = 0.50)
mb_power <- function(n_per_group,
                     effect_size = NULL,
                     sd = 1,
                     alpha = 0.05,
                     sides = 2L,
                     type = c("mean", "proportion"),
                     p1 = NULL,
                     p2 = NULL) {
  type <- match.arg(type)
  check_number(n_per_group, "n_per_group", above = 1)
  check_test(alpha, sides)
  d <- standard_effect(type, effect_size, sd, p1, p2)
  df <- if (type == "mean") 2 * n_per_group - 2 else Inf
  test_power(abs(d) * sqrt(n_per_group / 2), df, alpha, sides)
}

#' Minimum detectable effect (MDE)
#'
#' Inverts [mb_power()]: given a sample size, target power, and
#' significance level, returns the smallest effect size the design
#' can reliably detect.
#'
#' @inheritParams mb_power
#' @param power Numeric in `(0, 1)`, larger than `alpha`. Target power.
#'   Default `0.8`.
#' @param baseline Optional numeric in `(0, 1)`. For
#'   `type = "proportion"`, the baseline proportion against
#'   which the MDE is calculated. The MDE is then returned in
#'   absolute proportion-point units, as an increase from the
#'   baseline. Supplying it with `type = "mean"` is an error.
#'
#' @return Numeric scalar. The minimum detectable effect in the
#'   units implied by `type`: the units of `sd` (`type =
#'   "mean"`), absolute proportion-point difference
#'   (`type = "proportion"` with `baseline` supplied), or Cohen's `h`
#'   (`type = "proportion"` without `baseline`).
#'
#' @details
#' With a high baseline and a small sample, even an increase to 100
#' percent can fall short of the target power. No detectable increase
#' then exists and the function stops.
#'
#' For proportions near 0 or 1 the answer is loose at small samples. With
#' 100 per arm and a baseline of 1 percent, the detectable increase it
#' gives has less than 80 percent power by a chi-squared or exact test.
#'
#' @family power
#'
#' @export
#' @examples
#' mb_mde(n_per_group = 200)
#' mb_mde(n_per_group = 500, type = "proportion", baseline = 0.4)
mb_mde <- function(n_per_group,
                   sd = 1,
                   power = 0.8,
                   alpha = 0.05,
                   sides = 2L,
                   type = c("mean", "proportion"),
                   baseline = NULL) {
  type <- match.arg(type)
  check_number(n_per_group, "n_per_group", above = 1)
  check_test(alpha, sides, power)
  check_unused(type, sd, baseline = baseline)

  df <- if (type == "mean") 2 * n_per_group - 2 else Inf
  d  <- needed_ncp(power, df, alpha, sides) * sqrt(2 / n_per_group)

  if (type == "mean") {
    return(d * sd)
  }
  # type = "proportion": d is Cohen's h. Convert to proportion-point
  # difference at the supplied baseline if provided.
  if (is.null(baseline)) return(d)
  check_number(baseline, "baseline", above = 0, below = 1)
  # Solve h = 2*asin(sqrt(p2)) - 2*asin(sqrt(p1)) for p2.
  angle <- d + 2 * asin(sqrt(baseline))
  # An angle of pi is a proportion of 1; past it, sin()^2 comes back down.
  if (angle > pi) {
    stop("No increase from a `baseline` of ", baseline, " is detectable with ", n_per_group,
         " per group: even an increase to 100 percent falls short. Use a larger sample. ",
         "For the smallest detectable decrease, use `baseline = ", 1 - baseline, "`.",
         call. = FALSE)
  }
  sin(angle / 2)^2 - baseline
}

#' Required sample size for a target power
#'
#' Given a target effect size, power, and significance level,
#' returns the required sample size per arm. Inverts [mb_power()].
#'
#' @inheritParams mb_power
#' @param power Numeric in `(0, 1)`, larger than `alpha`. Target power.
#'   Default `0.8`.
#'
#' @return The smallest whole number per arm that reaches the target
#'   power, at least 2.
#'
#' @family power
#'
#' @export
#' @examples
#' mb_sample_size(effect_size = 0.3, power = 0.8)
#' mb_sample_size(type = "proportion", p1 = 0.40, p2 = 0.50, power = 0.8)
mb_sample_size <- function(effect_size = NULL,
                           sd = 1,
                           power = 0.8,
                           alpha = 0.05,
                           sides = 2L,
                           type = c("mean", "proportion"),
                           p1 = NULL,
                           p2 = NULL) {
  type <- match.arg(type)
  check_test(alpha, sides, power)
  d <- abs(standard_effect(type, effect_size, sd, p1, p2))
  if (d == 0) stop("No sample is large enough to detect an effect of zero.", call. = FALSE)
  # The normal answer is a few too small for means, so count up from there
  n <- max(2, ceiling(2 * (needed_ncp(power, Inf, alpha, sides) / d)^2))
  if (type == "mean") {
    while (test_power(d * sqrt(n / 2), 2 * n - 2, alpha, sides) < power) n <- n + 1
  }
  n
}

#' Size a parallel cluster randomised trial
#'
#' Computes the design effect of a trial that assigns whole groups, such
#' as schools or GP practices, and from it the effect the trial can detect,
#' its power, or the number of clusters it needs.
#'
#' @param individuals_per_cluster Numeric. Number of individuals
#'   sampled per cluster (`m`).
#' @param icc Numeric in `[0, 1]`. Intra-class correlation
#'   coefficient, best estimated from your own baseline data.
#' @param n_clusters Optional whole number, 2 or more. Number of clusters
#'   per arm. With one per arm, the effect cannot be told from the cluster.
#' @param effect_size Optional numeric. The effect in standard deviations
#'   of the individual outcome (Cohen's `d`). For two proportions use
#'   Cohen's `h`, `2 * asin(sqrt(p1)) - 2 * asin(sqrt(p2))`.
#' @param power Numeric in `(0, 1)`. Target power. Default `0.8`.
#' @param alpha Numeric in `(0, 1)`. Two-sided significance level.
#'   Default `0.05`.
#' @param r2_cluster,r2_individual Numbers from 0 to below 1. The share of the
#'   variance that earlier results, such as a test before the programme,
#'   explain: between clusters, and between people in the same cluster.
#'   Default `0`, for an analysis without them.
#'
#' @return A list with:
#' - `deff`: the design effect, before any adjustment for earlier results.
#' - `n_total_per_arm`, `n_effective_per_arm`: individuals per arm, and
#'   the number of independent individuals they are worth, if `n_clusters`
#'   is given.
#' - `mde`: the smallest detectable effect in standard deviations, if
#'   `n_clusters` is given.
#' - `clusters_per_arm`: the clusters needed for the target power, if
#'   `effect_size` is given.
#' - `power`: the power of the design, if both are given.
#'
#' @details
#' \deqn{\text{DEFF} = 1 + (m - 1) \, \rho}
#' where `m` is the cluster size and `rho` is the ICC. The
#' effective sample size is `n_total / DEFF`.
#'
#' Power and the detectable effect allow for the number of clusters, which
#' sets the degrees of freedom of the test: \eqn{2(k - 1)} for \eqn{k}
#' clusters per arm. Passing `n_effective_per_arm` to [mb_mde()] or
#' [mb_power()] leaves that out and is too optimistic when clusters are few.
#' A design that looks as though it has 80 percent power that way has about
#' 69 percent with 5 clusters per arm and 56 percent with 3.
#'
#' **Earlier results.** Knowing how people did before the programme makes a
#' trial much stronger. Enter the share of the variance they explain, and keep
#' `icc` and `effect_size` as they were without that adjustment. Do not enter an
#' adjusted ICC instead: that leaves out most of the gain. The variance of the
#' difference between arms, in standard deviations, is
#' \deqn{\frac{2}{k} \left( (1 - R^2_B) \rho + \frac{(1 - R^2_W)(1 - \rho)}{m} \right)}
#' (Hedges and Hedberg 2007, whose \eqn{\eta^2} is \eqn{1 - R^2}). Adjusting for
#' an average of the cluster costs one degree of freedom. Their example has 10
#' schools per arm, 20 pupils each, an ICC of 0.239, an effect of 0.25, and a
#' pretest that explains 79 percent of the variance between schools and 64
#' percent of that within them. Its power is 0.55, against 0.17 without the
#' pretest. For 80 percent power it needs 18 schools per arm, not 71.
#'
#' With few clusters this is too optimistic. The two arms will differ a little on the
#' earlier results by chance, and correcting for that adds to the variance, which the
#' formula leaves out. In simulations of their example, designs that should have 80
#' percent power had 67 percent with 2 clusters per arm, 73 with 4, 75 with 5, 77 with 8
#' and 79 with 18. Add a cluster or two per arm if you have fewer than about 10.
#'
#' **Clusters of different sizes.** The clusters are taken to be the same size.
#' If they are not, the design effect is about
#' \eqn{1 + ((cv^2 + 1) \bar{m} - 1) \rho}, where \eqn{\bar{m}} is the average size
#' and \eqn{cv} the standard deviation of the sizes divided by that average
#' (Rutterford, Copas and Eldridge 2015, equation 17), and a little less for most
#' analyses of individuals. With an average of 50, an ICC of 0.04 and a \eqn{cv}
#' of 0.65 it is 3.8, not 3.0.
#'
#' **Drop-out.** `individuals_per_cluster` is the number who are measured at the
#' end. Divide it by the share you expect to keep to get the number to recruit.
#'
#' @references
#' Donner, A., Klar, N. (2000). Design and Analysis of Cluster
#' Randomization Trials in Health Research. Arnold.
#'
#' Hedges, L. V., Hedberg, E. C. (2007). Intraclass Correlation
#' Values for Planning Group-Randomized Trials in Education.
#' Educational Evaluation and Policy Analysis 29(1).
#' <doi:10.3102/0162373707299706>. The formula and the example are on pages 28
#' and 32 to 34 of the working paper version (Institute for Policy Research,
#' Northwestern University, WP-06-12).
#'
#' Rutterford, C., Copas, A., Eldridge, S. (2015). Methods for sample size
#' determination in cluster randomized trials. International Journal of
#' Epidemiology 44(3). <doi:10.1093/ije/dyv113>.
#'
#' @family power
#'
#' @export
#' @examples
#' # What can 20 clusters of 30 per arm detect?
#' mb_cluster_design(individuals_per_cluster = 30, icc = 0.05, n_clusters = 20)
#' # How many clusters does an effect of 0.3 need?
#' mb_cluster_design(individuals_per_cluster = 30, icc = 0.05, effect_size = 0.3)
#' # The same, when earlier results explain half of the variance at both levels
#' mb_cluster_design(individuals_per_cluster = 30, icc = 0.05, effect_size = 0.3,
#'                   r2_cluster = 0.5, r2_individual = 0.5)
mb_cluster_design <- function(individuals_per_cluster, icc, n_clusters = NULL,
                              effect_size = NULL, power = 0.8, alpha = 0.05,
                              r2_cluster = 0, r2_individual = 0) {
  check_number(individuals_per_cluster, "individuals_per_cluster", from = 1)
  check_number(icc, "icc", from = 0, to = 1)
  check_number(r2_cluster, "r2_cluster", from = 0, below = 1)
  check_number(r2_individual, "r2_individual", from = 0, below = 1)
  check_test(alpha, NULL, power)
  if (!is.null(n_clusters)) check_number(n_clusters, "n_clusters", from = 2, whole = TRUE)
  if (!is.null(effect_size)) {
    check_number(effect_size, "effect_size")
    if (effect_size == 0) stop("`effect_size` must not be zero.", call. = FALSE)
  }
  m <- individuals_per_cluster
  deff <- 1 + (m - 1) * icc
  # Variance of one cluster's mean after the adjustment, in SDs squared. It is
  # deff / m when nothing is adjusted for
  v <- (1 - r2_cluster) * icc + (1 - r2_individual) * (1 - icc) / m
  # Standard error of the difference between arms of k clusters
  se <- function(k) sqrt(2 * v / k)
  # Adjusting for a cluster's average takes one degree of freedom
  used <- if (r2_cluster > 0) 1 else 0
  df <- function(k) 2 * (k - 1) - used
  out <- list(deff = deff)
  if (!is.null(n_clusters)) {
    k <- n_clusters
    out$n_total_per_arm     <- k * m
    out$n_effective_per_arm <- k / v
    out$mde <- needed_ncp(power, df(k), alpha, 2) * se(k)
  }
  if (!is.null(effect_size)) {
    d <- abs(effect_size)
    k <- max(2, ceiling(2 * v * (needed_ncp(power, Inf, alpha, 2) / d)^2))
    while (test_power(d / se(k), df(k), alpha, 2) < power) k <- k + 1
    out$clusters_per_arm <- k
    if (!is.null(n_clusters)) {
      out$power <- test_power(d / se(n_clusters), df(n_clusters), alpha, 2)
    }
  }
  out
}

#' Stepped-wedge design effect
#'
#' Computes the design effect for a stepped-wedge cluster
#' randomised trial relative to an individually-randomised parallel
#' design with the same total observations.
#'
#' @param steps Whole number, 3 or more. **The number of measurement periods**
#'   (also called `T`), not the number of steps, whatever the name says. It
#'   includes the baseline, so clusters cross over at `T - 1` steps: if they
#'   start at four different times, enter 5.
#' @param clusters_per_step Whole number. Number of clusters that
#'   cross over at each step. The trial has `T - 1` times this many
#'   clusters.
#' @param individuals_per_cluster Numeric. Individuals measured per
#'   cluster per period.
#' @param icc Numeric in `[0, 1]`. Intra-class correlation
#'   coefficient.
#'
#' @return A list with elements:
#' - `deff_cluster`: the design effect of a parallel cluster trial that
#'   measures each cluster in all `T` periods, relative to an
#'   individually-randomised trial.
#' - `correction_factor`: the variance of the stepped-wedge trial
#'   relative to that parallel cluster trial.
#' - `deff_sw`: the stepped-wedge design effect, the product of the two.
#' - `n_total`: total observations across the trial,
#'   `(T - 1) * clusters_per_step * T * individuals_per_cluster`.
#'
#' @details
#' The trial is worth `n_total / deff_sw` independent observations, half in
#' each arm. Pass that half to [mb_mde()] for the smallest effect the trial can
#' detect, as in the example. It is a large-sample answer, so it is optimistic
#' with few clusters.
#'
#' All comparisons hold the total number of observations fixed. Write
#' \eqn{m} for the individuals per cluster per period, \eqn{\rho} for
#' the ICC and \eqn{k = T - 1} for the number of steps.
#'
#' A parallel cluster trial has \eqn{mT} observations per cluster:
#' \deqn{\text{DEFF}_c = 1 + (mT - 1)\rho}
#'
#' The stepped-wedge correction is
#' \deqn{\text{CF} = \frac{k + 1}{1 + \rho(km/2 + m - 1)} \cdot \frac{3(1-\rho)}{2(k - 1/k)}}
#'
#' and `DEFF_sw = DEFF_c * CF`. This is the closed form of Woertman et
#' al. (2013), who state it per period; the factor \eqn{k + 1} converts
#' it to observations over the whole trial. It equals the variance from
#' Hussey and Hughes (2007) exactly, not approximately.
#'
#' The model assumes a random intercept for each cluster, period
#' effects common to all clusters, and an immediate and constant
#' treatment effect. The design is balanced: equal cluster sizes, the
#' same number of clusters crossing at each step, one measurement period
#' before the first step and one after each step, and different
#' individuals in each period. For other designs, such as closed
#' cohorts or cluster correlations that decay over time, use a
#' specialist package such as \pkg{swCRTdesign}.
#'
#' At least 3 periods are needed. With 2, every cluster crosses at the
#' same time, so the treatment effect cannot be separated from the
#' change between periods.
#'
#' @references
#' Hussey, M. A., Hughes, J. P. (2007). Design and analysis of
#' stepped wedge cluster randomized trials. Contemporary Clinical
#' Trials 28(2). <doi:10.1016/j.cct.2006.05.007>.
#'
#' Woertman, W., de Hoop, E., Moerbeek, M., Zuidema, S. U.,
#' Gerritsen, D. L., Teerenstra, S. (2013). Stepped wedge designs
#' could reduce the required sample size in cluster randomized
#' trials. Journal of Clinical Epidemiology 66(7).
#' <doi:10.1016/j.jclinepi.2013.01.009>.
#'
#' Hemming, K., Haines, T. P., Chilton, P. J., Girling, A. J.,
#' Lilford, R. J. (2015). The stepped wedge cluster randomised
#' trial: rationale, design, analysis, and reporting. BMJ 350.
#' <doi:10.1136/bmj.h391>.
#'
#' @family power
#'
#' @export
#' @examples
#' sw <- mb_stepped_wedge(steps = 5, clusters_per_step = 4,
#'                        individuals_per_cluster = 20, icc = 0.05)
#' sw
#' # Smallest effect the trial can detect, in standard deviations
#' mb_mde(n_per_group = sw$n_total / sw$deff_sw / 2)
mb_stepped_wedge <- function(steps,
                             clusters_per_step,
                             individuals_per_cluster,
                             icc) {
  check_number(steps, "steps", from = 3, whole = TRUE)
  check_number(clusters_per_step, "clusters_per_step", from = 1, whole = TRUE)
  check_number(individuals_per_cluster, "individuals_per_cluster", from = 1)
  check_number(icc, "icc", from = 0, to = 1)

  T_steps <- steps
  k       <- T_steps - 1
  m       <- individuals_per_cluster
  rho     <- icc

  deff_cluster      <- 1 + (m * T_steps - 1) * rho
  correction_factor <- (k + 1) / (1 + rho * (k * m / 2 + m - 1)) *
    3 * (1 - rho) / (2 * (k - 1 / k))
  deff_sw           <- deff_cluster * correction_factor
  n_total           <- k * clusters_per_step * T_steps * m

  list(
    deff_cluster      = deff_cluster,
    correction_factor = correction_factor,
    deff_sw           = deff_sw,
    n_total           = n_total
  )
}

#' Published intra-class correlations
#'
#' Three sets of published intra-class correlations (ICCs), as a starting point
#' for [mb_cluster_design()] and [mb_stepped_wedge()]. Two are for US schools.
#' An ICC estimated from your own baseline data is better.
#'
#' @param domain Optional, `"education"` or `"health"`. Default is both.
#'
#' @return A data frame with columns `domain`, `outcome`,
#'   `unit_of_clustering`, `icc_low`, `icc_central`, `icc_high`, `source` and
#'   `notes`.
#'
#' @details
#' For the two school rows, the three values are the lowest, mean and highest
#' of the reading ICCs by grade. They are not adjusted for prior attainment. If
#' you will adjust for a pretest, keep these and enter the share of the variance
#' that it explains as `r2_cluster` and `r2_individual` in [mb_cluster_design()].
#' The paper gives those shares by grade. Do not enter an adjusted ICC: it leaves
#' out most of the gain.
#'
#' For primary care, they are the lower quartile, median and upper quartile
#' over 1,039 variables from 31 studies, not only clinical outcomes. The clusters
#' are groups of patients in primary care, such as a GP practice.
#'
#' @references
#' Hedges, L. V., Hedberg, E. C. (2007). Intraclass Correlation
#' Values for Planning Group-Randomized Trials in Education.
#' Educational Evaluation and Policy Analysis 29(1).
#' <doi:10.3102/0162373707299706>. Table 2 was read in the working
#' paper version (Institute for Policy Research, Northwestern
#' University, WP-06-12).
#'
#' Adams, G., Gulliford, M. C., Ukoumunne, O. C., Eldridge, S.,
#' Chinn, S., Campbell, M. J. (2004). Patterns of intra-cluster
#' correlation from primary care research to inform study design and
#' analysis. Journal of Clinical Epidemiology 57(8).
#' <doi:10.1016/j.jclinepi.2003.12.013>.
#'
#' @family power
#'
#' @export
#' @examples
#' mb_icc_reference()
#' mb_icc_reference("health")$icc_central
mb_icc_reference <- function(domain = NULL) {
  tbl <- read_table("icc_reference.csv")
  if (is.null(domain)) return(tbl)
  check_text(domain, "domain")
  if (!domain %in% tbl$domain) stop("`domain` must be \"education\" or \"health\".", call. = FALSE)
  tbl[tbl$domain == domain, ]
}
