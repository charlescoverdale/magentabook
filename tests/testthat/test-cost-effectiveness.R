test_that("each quadrant of the cost-effectiveness plane", {
  case <- function(cost_b, effect_b) mb_icer(100, 10, cost_b, effect_b)[c("dominance", "icer")]
  expect_equal(case(200, 30), list(dominance = "b_more_costly_more_effective", icer = 5))
  expect_equal(case(60, 5),   list(dominance = "b_less_costly_less_effective", icer = 8))
  for (b in list(c(60, 30), c(60, 10), c(100, 30))) {
    expect_equal(case(b[1], b[2]), list(dominance = "b_dominates", icer = NA_real_))
  }
  for (b in list(c(200, 5), c(200, 10), c(100, 5))) {
    expect_equal(case(b[1], b[2]), list(dominance = "a_dominates", icer = NA_real_))
  }
  expect_equal(case(100, 10), list(dominance = "no_difference", icer = NA_real_))
})

test_that("effects equal up to rounding count as equal", {
  z <- mb_icer(100, 0.3, 200, 0.1 + 0.2)
  expect_equal(z$dominance, "a_dominates")
  expect_identical(z$delta_effect, 0)
  # Real differences, however small beside the totals, are kept
  expect_equal(mb_icer(1e9, 1e6, 1e9 + 1, 1e6 + 1)$icer, 1)
})

test_that("net benefit is above zero exactly when B is worth its cost", {
  # The ICER is 5,000, so B is worth it at more than 5,000 a unit
  z <- mb_icer(1e6, 200, 1.5e6, 300, wtp = c(4000, 5000, 6000))
  expect_equal(z$net_benefit, c(-1e5, 0, 1e5))
  # B saves 8 for each unit given up, so it is worth it at less than 8
  expect_equal(mb_icer(100, 10, 60, 5, wtp = c(7, 9))$net_benefit, c(5, -5))
  expect_null(mb_icer(100, 10, 60, 5)$net_benefit)
})

test_that("a comparison prints in full, in words that fit the case", {
  shown <- function(...) paste(capture.output(print(mb_icer(...))), collapse = "\n")
  out <- shown(0, 0, 2996000, 100, wtp = 35000, label_a = "Now", label_b = "New {x} 5%")
  expect_match(out, "New {x} 5% compared with Now", fixed = TRUE)
  expect_match(out, "Extra cost:    2,996,000", fixed = TRUE)
  expect_match(out, "Cost per extra unit of effect: 29,960", fixed = TRUE)
  expect_match(out, "Net benefit at 35,000 per unit: 504,000", fixed = TRUE)
  expect_match(shown(1, 0, 1.5, 25), "extra unit of effect: 0.02", fixed = TRUE)
  expect_match(shown(100, 10, 60, 5), "Saving per unit of effect given up: 8", fixed = TRUE)
  expect_match(shown(100, 10, 60, 30, label_b = "New"), "New is the better value")
  expect_match(shown(100, 10, 160, 3), "A is the better value")
  expect_match(shown(100, 10, 100, 10), "No difference")
})

test_that("the acceptability curve is the share of draws with a net benefit", {
  # By hand: B is worth it above 5, above 20, always, and never
  z <- mb_ceac(c(10, 20, -5, 5), c(2, 1, 1, -1), wtp_grid = c(0, 6, 25))
  expect_equal(z, data.frame(wtp = c(0, 6, 25), prob_cost_effective = c(0.25, 0.5, 0.75)))
})

test_that("the acceptability curve agrees with a normal approximation", {
  set.seed(1)
  dc <- rnorm(2e5, 50000, 10000); de <- rnorm(2e5, 2, 0.5)
  wtp <- c(10000, 25000, 40000)
  expect_equal(mb_ceac(dc, de, wtp)$prob_cost_effective,
               pnorm((2 * wtp - 50000) / sqrt((0.5 * wtp)^2 + 10000^2)), tolerance = 5e-3)
})

test_that("QALYs add up", {
  expect_equal(mb_qaly(0.8, persons = 100, years = 5), 400)
  expect_equal(mb_qaly(c(0.5, 0.7, 0.9), persons = 50), 105)
  expect_equal(mb_qaly(0.8, years = 3, discount_rate = 0.035),
               0.8 + 0.8 / 1.035 + 0.8 / 1.035^2)
  # A part-year counts as a part
  expect_equal(mb_qaly(0.8, years = 2.5), 2)
  expect_equal(mb_qaly(c(0.8, 0.7, 0.6), years = 2.5), 0.8 + 0.7 + 0.3)
  expect_equal(mb_qaly(1, years = 0.5, discount_rate = 0.035), 0.5)
  # Worse than death: the UK EQ-5D-3L scale goes down to -0.594
  expect_equal(mb_qaly(c(-0.594, 0.5)), -0.094)
})

test_that("inputs that make no sense stop, and say why", {
  expect_error(mb_icer(1, 2, c(3, 4), 5), "`cost_b` must be one number")
  expect_error(mb_icer(1, 2, 3, NA), "`effect_b`")
  expect_error(mb_icer(1, 2, 3, 4, wtp = -1), "`wtp`")
  expect_error(mb_icer(1, 2, 3, 4, label_a = 1), "`label_a`")
  expect_error(mb_ceac(1:2, 1:3, 1), "same length")
  expect_error(mb_ceac(numeric(0), numeric(0), 1), "`delta_cost`")
  expect_error(mb_ceac(c(1, NA), 1:2, 1), "none missing")
  expect_error(mb_ceac(1, 1, -5), "negative")
  expect_error(mb_qaly(80), "full health")
  expect_error(mb_qaly(c(0.8, 0.7), years = 5), "each of the 5 years. It has 2")
  expect_error(mb_qaly(0.8, persons = 0), "`persons`")
  expect_error(mb_qaly(0.8, years = 5, discount_rate = 3.5), "`discount_rate`")
})
