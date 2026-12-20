# Cross-validation of mb_icer / mb_ceac / mb_inb against BCEA.
#
# BCEA is the canonical R implementation of Bayesian
# cost-effectiveness analysis. magentabook implements the same
# arithmetic (point ICER, CEAC, INB) as a deterministic /
# frequentist baseline. Each test below reads the number from the
# object BCEA::bcea() returns, so a change in either package's
# arithmetic or sign convention shows up here.
#
# BCEA with ref = 2 compares intervention B with A: its delta_e and
# delta_c are B minus A, which matches magentabook's convention.

skip_if_not_installed("BCEA")

bcea_fit <- function(effect_a, effect_b, cost_a, cost_b, k) {
  suppressMessages(BCEA::bcea(
    eff = cbind(effect_a, effect_b), cost = cbind(cost_a, cost_b),
    ref = 2, interventions = c("A", "B"), k = k
  ))
}

test_that("mb_icer point estimate agrees with BCEA's ICER", {
  set.seed(20260427)
  n <- 1000
  effect_a <- rnorm(n, mean = 2.0, sd = 0.5)
  effect_b <- rnorm(n, mean = 2.5, sd = 0.5)
  cost_a   <- rnorm(n, mean = 1e6, sd = 1e5)
  cost_b   <- rnorm(n, mean = 1.5e6, sd = 1e5)

  res_bcea <- bcea_fit(effect_a, effect_b, cost_a, cost_b, k = c(0, 1e6))

  mb <- mb_icer(
    cost_a   = mean(cost_a), effect_a = mean(effect_a),
    cost_b   = mean(cost_b), effect_b = mean(effect_b),
    label_a = "A", label_b = "B"
  )

  expect_equal(mb$icer, unname(res_bcea$ICER), tolerance = 1e-10)
})

test_that("mb_ceac probabilities agree with BCEA's CEAC", {
  set.seed(20260428)
  n <- 2000
  effect_a <- rnorm(n, mean = 3, sd = 0.4)
  effect_b <- rnorm(n, mean = 5, sd = 0.4)
  cost_a   <- rnorm(n, mean = 100000, sd = 7000)
  cost_b   <- rnorm(n, mean = 150000, sd = 7000)
  wtp_grid <- seq(0, 100000, by = 5000)

  res_bcea <- bcea_fit(effect_a, effect_b, cost_a, cost_b, k = wtp_grid)
  mb <- mb_ceac(cost_b - cost_a, effect_b - effect_a, wtp_grid = wtp_grid)

  expect_equal(as.numeric(res_bcea$k), wtp_grid)
  expect_equal(mb$prob_cost_effective, as.numeric(res_bcea$ceac), tolerance = 1e-12)
  # The curve should actually move over this grid, or the test proves little.
  expect_lt(min(mb$prob_cost_effective), 0.05)
  expect_gt(max(mb$prob_cost_effective), 0.95)
})

test_that("mb_inb agrees with BCEA's expected incremental benefit", {
  set.seed(1)
  n <- 500
  effect_a <- rnorm(n, mean = 1, sd = 0.3)
  effect_b <- rnorm(n, mean = 3, sd = 0.3)
  cost_a   <- rnorm(n, mean = 20000, sd = 4000)
  cost_b   <- rnorm(n, mean = 70000, sd = 4000)
  wtp_grid <- c(0, 10000, 24000, 25000, 30000, 60000)

  res_bcea <- bcea_fit(effect_a, effect_b, cost_a, cost_b, k = wtp_grid)
  mb <- vapply(wtp_grid, function(k) {
    mb_inb(mean(cost_b - cost_a), mean(effect_b - effect_a), k)
  }, numeric(1))

  expect_equal(mb, as.numeric(res_bcea$eib), tolerance = 1e-8)
  # Both cross zero between the same two willingness-to-pay values.
  expect_identical(sign(mb), sign(as.numeric(res_bcea$eib)))
  expect_true(any(mb < 0) && any(mb > 0))
})
