# Cross-validation of mb_stepped_wedge against swCRTdesign.
#
# swCRTdesign::swPwr computes the Hussey-Hughes (2007) variance from the
# design matrix, so the two should give the same power. Both take the
# number of clusters crossing at each step: `clusters_per_step = N` is
# `clusters = rep(N, T - 1)` in swDsn. The outcome has variance 1, split
# into icc between clusters and 1 - icc within.

skip_if_not_installed("swCRTdesign")

test_that("mb_stepped_wedge gives the same power as swCRTdesign", {
  cases <- list(
    list(T = 5, cps = 4, m = 20, rho = 0.05, mu_diff = 0.20),
    list(T = 5, cps = 2, m = 50, rho = 0.02, mu_diff = 0.20),
    list(T = 6, cps = 1, m = 30, rho = 0.05, mu_diff = 0.25),
    list(T = 4, cps = 3, m = 40, rho = 0.10, mu_diff = 0.20),
    list(T = 3, cps = 5, m = 100, rho = 0.10, mu_diff = 0.15)
  )
  for (cc in cases) {
    dsn <- swCRTdesign::swDsn(clusters = rep(cc$cps, cc$T - 1))
    ref <- suppressWarnings(swCRTdesign::swPwr(
      design = dsn, distn = "gaussian", n = cc$m,
      mu0 = 0, mu1 = cc$mu_diff,
      sigma = sqrt(1 - cc$rho), tau = sqrt(cc$rho),
      alpha = 0.05
    ))[["treatment.1"]]

    mb <- mb_stepped_wedge(
      steps = cc$T, clusters_per_step = cc$cps,
      individuals_per_cluster = cc$m, icc = cc$rho
    )
    se <- sqrt(mb$deff_sw * 4 / mb$n_total)
    power <- stats::pnorm(cc$mu_diff / se - stats::qnorm(0.975))
    expect_equal(power, ref, tolerance = 1e-3,
                 label = sprintf("power at T=%d, m=%d, rho=%.2f", cc$T, cc$m, cc$rho))
  }
})

test_that("mb_stepped_wedge correctly orders designs by efficiency", {
  # More steps at the same total N should give a smaller
  # correction factor (the SW efficiency improvement is larger).
  short <- mb_stepped_wedge(steps = 3, clusters_per_step = 4,
                            individuals_per_cluster = 25, icc = 0.05)
  long  <- mb_stepped_wedge(steps = 6, clusters_per_step = 2,
                            individuals_per_cluster = 25, icc = 0.05)
  expect_lt(long$correction_factor, short$correction_factor)
})
