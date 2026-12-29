# Expected values come from other software, not from the package: base R's
# power.t.test(), and pwr 1.3-0 and swCRTdesign 4.1 where a number is typed in.

exact_t <- function(...) stats::power.t.test(..., strict = TRUE)

test_that("power for two means equals the exact t-test power", {
  for (n in c(3, 10, 64, 500)) for (d in c(0.1, 0.5, 1.2)) for (a in c(0.01, 0.05)) {
    expect_equal(mb_power(n, d, alpha = a), exact_t(n = n, delta = d, sig.level = a)$power,
                 tolerance = 1e-8)
    expect_equal(mb_power(n, d, alpha = a, sides = 1),
                 exact_t(n = n, delta = d, sig.level = a, alternative = "one.sided")$power,
                 tolerance = 1e-8)
  }
  # The sign and the units of the effect do not matter
  expect_equal(mb_power(50, -0.4), mb_power(50, 0.4))
  expect_equal(mb_power(50, 40, sd = 100), mb_power(50, 0.4))
})

test_that("sample size is the smallest that reaches the power", {
  for (d in c(0.1, 0.3, 0.5, 0.8, 2)) for (p in c(0.8, 0.9)) {
    n <- mb_sample_size(d, power = p)
    expect_equal(n, ceiling(exact_t(delta = d, power = p, sig.level = 0.05)$n))
    expect_gte(mb_power(n, d), p)
    if (n > 2) expect_lt(mb_power(n - 1, d), p)
  }
  # Cohen (1988), Table 2.4.1: 64 per group for a medium effect
  expect_equal(mb_sample_size(0.5), 64)
})

test_that("the detectable effect has the power asked for", {
  for (n in c(3, 20, 200)) {
    expect_equal(mb_power(n, mb_mde(n, power = 0.9)), 0.9, tolerance = 1e-7)
    expect_equal(mb_mde(n, sd = 15), exact_t(n = n, sd = 15, power = 0.8)$delta, tolerance = 1e-5)
  }
})

test_that("proportions match pwr.2p.test()", {
  expect_equal(mb_power(500, type = "proportion", p1 = 0.4, p2 = 0.5), 0.889483328, tolerance = 1e-6)
  expect_equal(mb_power(200, type = "proportion", p1 = 0.3, p2 = 0.4), 0.55633637, tolerance = 1e-6)
  expect_equal(mb_sample_size(type = "proportion", p1 = 0.30, p2 = 0.35), 1376)
  h <- 2 * asin(sqrt(0.4)) - 2 * asin(sqrt(0.5))
  expect_equal(mb_power(500, h, type = "proportion"),
               mb_power(500, type = "proportion", p1 = 0.4, p2 = 0.5))
  m <- mb_mde(500, type = "proportion", baseline = 0.4)
  expect_equal(mb_power(500, type = "proportion", p1 = 0.4, p2 = 0.4 + m), 0.8, tolerance = 1e-7)
})

test_that("mb_mde() stops when no increase is detectable", {
  expect_error(mb_mde(20, type = "proportion", baseline = 0.95), "100 percent falls short")
  expect_error(mb_mde(100, type = "proportion", baseline = 0.98), "100 percent falls short")
})

test_that("a cluster trial has the power of a t-test on its cluster means", {
  for (k in c(2, 3, 10, 40)) for (m in c(1, 20, 200)) for (icc in c(0, 0.05, 0.3, 1)) {
    sd <- sqrt(icc + (1 - icc) / m)
    z <- mb_cluster_design(m, icc, n_clusters = k, effect_size = 0.4)
    expect_equal(z$power, exact_t(n = k, delta = 0.4, sd = sd)$power, tolerance = 1e-7)
    expect_equal(z$mde, exact_t(n = k, sd = sd, power = 0.8, tol = 1e-10)$delta, tolerance = 1e-6)
    need <- z$clusters_per_arm
    expect_gte(exact_t(n = need, delta = 0.4, sd = sd)$power, 0.8)
    if (need > 2) expect_lt(exact_t(n = need - 1, delta = 0.4, sd = sd)$power, 0.8)
  }
})

test_that("a cluster trial with few clusters has the power it has in simulation", {
  skip_on_cran()
  set.seed(1)
  k <- 4; m <- 30; icc <- 0.05
  effect <- mb_cluster_design(m, icc, n_clusters = k)$mde
  p <- replicate(4000, {
    means <- rnorm(2 * k, sd = sqrt(icc)) + rnorm(2 * k, sd = sqrt((1 - icc) / m)) +
      rep(c(0, effect), each = k)
    t.test(means[1:k], means[-(1:k)], var.equal = TRUE)$p.value
  })
  expect_equal(mean(p < 0.05), 0.8, tolerance = 0.03)
})

test_that("a pretest gives the power in Hedges and Hedberg's worked examples", {
  # Working paper WP-06-12, page 31: no covariate, power 0.53
  expect_equal(mb_cluster_design(20, 0.228, n_clusters = 10, effect_size = 0.5)$power, 0.53, tolerance = 0.015)
  # Pages 32 and 33: eta squared of 0.210 between schools and 0.360 within, 17 degrees of freedom, power 0.55
  with <- mb_cluster_design(20, 0.239, n_clusters = 10, effect_size = 0.25, r2_cluster = 0.79, r2_individual = 0.64)
  expect_equal(round(with$power, 2), 0.55)
  expect_equal(with$n_effective_per_arm, 200 / 1.2778, tolerance = 1e-4)  # their variance inflation factor
  without <- mb_cluster_design(20, 0.239, n_clusters = 10, effect_size = 0.25)
  expect_equal(round(without$power, 2), 0.17)
  expect_equal(c(with$clusters_per_arm, without$clusters_per_arm), c(18, 71))
  expect_equal(with$deff, without$deff)
})

test_that("a pretest gives the power it has in simulation", {
  skip_on_cran()
  set.seed(2)
  k <- 8; m <- 20; icc <- 0.2; r2b <- 0.7; r2w <- 0.5
  effect <- mb_cluster_design(m, icc, n_clusters = k, r2_cluster = r2b, r2_individual = r2w)$mde
  arm <- rep(0:1, each = k)
  p <- replicate(4000, {
    # Cluster means of the pretest and the outcome. The pupils' own pretests are
    # taken out within schools first, so only what they leave adds noise
    pre <- rnorm(2 * k)
    y <- effect * arm + sqrt(icc) * (sqrt(r2b) * pre + sqrt(1 - r2b) * rnorm(2 * k)) +
      rnorm(2 * k, sd = sqrt((1 - r2w) * (1 - icc) / m))
    summary(lm(y ~ arm + pre))$coefficients["arm", 4]
  })
  expect_equal(mean(p < 0.05), 0.8, tolerance = 0.04)
  expect_error(mb_cluster_design(20, 0.2, r2_cluster = 79), "`r2_cluster`")
  expect_error(mb_cluster_design(20, 0.2, r2_individual = 1), "`r2_individual`")
})

test_that("the design effect and what it does to the sample", {
  z <- mb_cluster_design(30, 0.05, n_clusters = 20)
  expect_equal(z$deff, 2.45)
  expect_equal(z$n_total_per_arm, 600)
  expect_equal(z$n_effective_per_arm, 600 / 2.45)
  expect_named(mb_cluster_design(30, 0.05), "deff")
  expect_named(mb_cluster_design(30, 0.05, effect_size = 0.3), c("deff", "clusters_per_arm"))
})

# Variance of the treatment effect in the Hussey and Hughes (2007) model by
# generalised least squares, over that of an individually randomised trial
# with the same number of observations. Outcome variance is 1.
hussey_hughes_deff <- function(periods, per_step, m, icc) {
  crossed_after <- rep(seq_len(periods - 1), each = per_step)
  v_inv <- solve(matrix(icc, periods, periods) + diag((1 - icc) / m, periods))
  info <- 0
  for (after in crossed_after) {
    x <- cbind(diag(periods), as.numeric(seq_len(periods) > after))
    info <- info + t(x) %*% v_inv %*% x
  }
  solve(info)[periods + 1, periods + 1] / (4 / (length(crossed_after) * periods * m))
}

test_that("stepped-wedge design effect equals the Hussey-Hughes variance", {
  designs <- expand.grid(periods = c(3, 5, 9), m = c(1, 20, 100), icc = c(0, 0.01, 0.1, 0.6))
  for (i in seq_len(nrow(designs))) {
    d <- designs[i, ]
    expect_equal(mb_stepped_wedge(d$periods, 4, d$m, d$icc)$deff_sw,
                 hussey_hughes_deff(d$periods, 4, d$m, d$icc), tolerance = 1e-10)
  }
})

test_that("the parts of a stepped-wedge design mean what the help says", {
  z <- mb_stepped_wedge(5, 4, 20, 0.05)
  # 4 clusters at each of 4 steps, 5 periods, 20 people
  expect_equal(z$n_total, 4 * 4 * 5 * 20)
  # Parallel trial of 16 clusters, each measured in all 5 periods
  parallel <- (4 / 16) * (0.05 + 0.95 / 100)
  expect_equal(z$deff_cluster, parallel / (4 / 1600))
  expect_equal(z$deff_sw, z$deff_cluster * z$correction_factor)
  # The example in the help gives the effect at which swCRTdesign::swPwr() has power 0.8
  expect_equal(mb_mde(z$n_total / z$deff_sw / 2), 0.2369791, tolerance = 5e-3)
})

test_that("ICCs are the published ones", {
  icc <- function(outcome) {
    tbl <- mb_icc_reference()
    unlist(tbl[tbl$outcome == outcome, c("icc_low", "icc_central", "icc_high")], use.names = FALSE)
  }
  # Hedges and Hedberg (2007), Table 2: reading, unconditional, grades K to 6 and 7 to 12
  k6  <- c(0.233, 0.239, 0.204, 0.271, 0.242, 0.263, 0.260)
  g12 <- c(0.174, 0.197, 0.250, 0.183, 0.174)
  expect_equal(icc("attainment_primary"),   round(c(min(k6), mean(k6), max(k6)), 3))
  expect_equal(icc("attainment_secondary"), round(c(min(g12), mean(g12), max(g12)), 3))
  # Adams et al. (2004), abstract: median 0.010, interquartile range 0 to 0.032
  expect_equal(icc("patient_measures"), c(0, 0.010, 0.032))
  expect_equal(nrow(mb_icc_reference()), 3)
  expect_equal(nrow(mb_icc_reference("health")), 1)
  expect_error(mb_icc_reference("housing"), "education")
})

test_that("inputs that make no sense stop, and say why", {
  expect_error(mb_power(1, 0.3), "`n_per_group` must be one number, more than 1")
  expect_error(mb_power(c(50, 100), 0.3), "one number")
  expect_error(mb_power(100), "effect_size")
  expect_error(mb_power(100, 0.3, type = "proportion", p1 = 0.4, p2 = 0.5), "either")
  expect_error(mb_power(100, type = "proportion", p1 = 0.5), "both")
  expect_error(mb_power(100, p1 = 0.4, p2 = 0.5), "type = \"proportion\"", fixed = TRUE)
  expect_error(mb_power(100, 0.3, sd = 0), "`sd`")
  expect_error(mb_power(100, 0.3, sd = 2, type = "proportion"), "`sd` is not used")
  expect_error(mb_power(100, 0.3, sides = 3), "`sides`")
  expect_error(mb_power(100, 0.3, sides = 1.5), "`sides`")
  expect_error(mb_power(100, 0.3, alpha = 5), "`alpha`")
  expect_error(mb_power(NA, 0.3), "`n_per_group`")
  expect_error(mb_power("100", 0.3), "`n_per_group`")
  expect_error(mb_sample_size(0), "effect of zero")
  expect_error(mb_sample_size(0.3, power = 80), "`power`")
  expect_error(mb_sample_size(0.3, power = 0.02), "larger than `alpha`")
  expect_error(mb_mde(200, power = 0.01), "larger than `alpha`")
  expect_error(mb_mde(500, baseline = 0.4), "type = \"proportion\"", fixed = TRUE)
  expect_error(mb_cluster_design(0, 0.05), "`individuals_per_cluster`")
  expect_error(mb_cluster_design(30, 5), "`icc`")
  expect_error(mb_cluster_design(30, 0.05, n_clusters = 1), "at least 2")
  expect_error(mb_cluster_design(30, 0.05, effect_size = 0), "zero")
  expect_error(mb_stepped_wedge(2, 4, 20, 0.05), "at least 3")
  expect_error(mb_stepped_wedge(4.5, 4, 20, 0.05), "whole")
})
