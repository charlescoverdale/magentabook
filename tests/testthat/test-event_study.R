test_that("mb_event_study returns expected event-time grid", {
  set.seed(3)
  n_units <- 50; n_periods <- 10; tt <- 6
  panel <- expand.grid(unit = 1:n_units, time = 1:n_periods)
  panel$treated <- as.integer(panel$unit <= 25)
  panel$y <- 0.1 * panel$time +
             0.5 * (panel$treated * (panel$time >= tt)) + rnorm(nrow(panel))
  res <- mb_event_study(panel$y, panel$unit, panel$time,
                        treatment_time = tt, treated = panel$treated,
                        leads = 3, lags = 3)
  expect_s3_class(res, "mb_event_study")
  expect_equal(sort(res$event_time), c(-3, -2, 0, 1, 2, 3))
  expect_equal(length(res$estimate), length(res$event_time))
  expect_equal(res$n_units, 50L)
  expect_equal(res$n_periods, 10L)
})

test_that("mb_event_study post-treatment leads are positive in noiseless DGP", {
  n_units <- 50; n_periods <- 10; tt <- 6
  panel <- expand.grid(unit = 1:n_units, time = 1:n_periods)
  panel$treated <- as.integer(panel$unit <= 25)
  panel$y <- 0.5 * (panel$treated * (panel$time >= tt))
  res <- mb_event_study(panel$y, panel$unit, panel$time,
                        treatment_time = tt, treated = panel$treated,
                        leads = 3, lags = 3)
  post_idx <- which(res$event_time >= 0)
  expect_true(all(res$estimate[post_idx] > 0))
})

test_that("mb_event_study errors when no controls are present", {
  panel <- expand.grid(unit = 1:5, time = 1:6)
  panel$y <- rnorm(nrow(panel))
  panel$treated <- 1L
  expect_error(
    mb_event_study(panel$y, panel$unit, panel$time, treatment_time = 4,
                   treated = panel$treated),
    "never-treated"
  )
})

test_that("mb_event_study validates leads/lags as non-negative integers", {
  panel <- expand.grid(unit = 1:5, time = 1:6)
  panel$y <- rnorm(nrow(panel))
  panel$treated <- as.integer(panel$unit <= 3)
  expect_error(
    mb_event_study(panel$y, panel$unit, panel$time, treatment_time = 4,
                   treated = panel$treated, leads = -1),
    "non-negative"
  )
  expect_error(
    mb_event_study(panel$y, panel$unit, panel$time, treatment_time = 4,
                   treated = panel$treated, leads = 1.5),
    "non-negative integer"
  )
})

test_that("mb_event_study errors on length mismatch", {
  expect_error(
    mb_event_study(rnorm(10), 1:5, 1:5, treatment_time = 3, treated = c(1, 0)),
    "same length"
  )
})

# Panel with a long post-period, so treated periods fall outside a
# +/-3 window. Before 0.1.1.9000 these leaked into the k = -1
# reference category and shifted every coefficient.
long_panel <- function(n_units = 40, n_periods = 20, tt = 10,
                       effect = function(k) ifelse(k >= 0, 1, 0)) {
  panel <- expand.grid(unit = 1:n_units, time = 1:n_periods)
  panel$treated <- as.integer(panel$unit <= n_units / 2)
  k <- panel$time - tt
  panel$y <- 0.3 * panel$unit + 0.1 * panel$time +
    panel$treated * effect(k)
  panel
}

test_that("mb_event_study recovers a static effect when the panel outruns the window", {
  panel <- long_panel()
  res <- mb_event_study(panel$y, panel$unit, panel$time,
                        treatment_time = 10, treated = panel$treated,
                        leads = 3, lags = 3, quiet = TRUE)
  truth <- ifelse(res$event_time >= 0, 1, 0)
  expect_equal(res$estimate, truth, tolerance = 1e-8)
  expect_equal(res$binned_range[["-3"]], c(-9, -3))
  expect_equal(res$binned_range[["3"]], c(3, 10))
})

test_that("mb_event_study endpoints = 'drop' recovers dynamic effects exactly", {
  panel <- long_panel(effect = function(k) ifelse(k >= 0, 1 + 0.2 * k, 0))
  res <- mb_event_study(panel$y, panel$unit, panel$time,
                        treatment_time = 10, treated = panel$treated,
                        leads = 3, lags = 3, endpoints = "drop",
                        quiet = TRUE)
  truth <- ifelse(res$event_time >= 0, 1 + 0.2 * res$event_time, 0)
  expect_equal(res$estimate, truth, tolerance = 1e-8)
  expect_equal(res$n_dropped, 20L * (6 + 7))
})

test_that("mb_event_study with leads = 0 pools all pre-periods into the reference", {
  panel <- long_panel()
  res <- mb_event_study(panel$y, panel$unit, panel$time,
                        treatment_time = 10, treated = panel$treated,
                        leads = 0, lags = 2, quiet = TRUE)
  expect_equal(res$event_time, 0:2)
  expect_equal(res$estimate, rep(1, 3), tolerance = 1e-8)
})

test_that("mb_event_study matches lm() with binned dummies and sandwich CR1 SEs", {
  skip_if_not_installed("sandwich")
  set.seed(20261214)
  panel <- long_panel(effect = function(k) ifelse(k >= 0, 1 + 0.1 * k, 0))
  panel$y <- panel$y + rnorm(nrow(panel))
  res <- mb_event_study(panel$y, panel$unit, panel$time,
                        treatment_time = 10, treated = panel$treated,
                        leads = 3, lags = 3, cluster = panel$unit,
                        quiet = TRUE)

  k <- pmin(pmax(panel$time - 10, -3), 3)
  for (j in c(-3, -2, 0, 1, 2, 3)) {
    panel[[paste0("d", j + 10)]] <- as.integer(panel$treated == 1 & k == j)
  }
  fit <- stats::lm(y ~ factor(unit) + factor(time) + d7 + d8 + d10 + d11 +
                     d12 + d13, data = panel)
  b <- stats::coef(fit)[c("d7", "d8", "d10", "d11", "d12", "d13")]
  v <- sandwich::vcovCL(fit, cluster = ~unit, type = "HC1")
  se <- sqrt(diag(v))[names(b)]

  expect_equal(res$estimate, unname(b), tolerance = 1e-8)
  expect_equal(unname(res$se), unname(se), tolerance = 1e-8)
})
