test_that("designs sit at the level the 2016 guide gives them", {
  # Box 1 and chapters 3 to 7 of the What Works Centre for Local Economic
  # Growth's Guide to scoring evidence (June 2016): the highest level each
  # design can reach
  guide <- c("Simple before-and-after" = 1, "simple cross-sectional" = 1,
             "Cross-sectional regression" = 2, "propensity score matching on one period" = 2,
             "before-and-after with controls" = 2, "Difference-in-differences;" = 3,
             "panel fixed effects" = 3, "Instrumental variables" = 4,
             "regression discontinuity" = 4, "Randomised controlled trial" = 5)
  capture.output(scale <- mb_sms_explain())
  expect_equal(scale$level, 1:5)
  for (design in names(guide)) {
    expect_equal(scale$level[grepl(design, scale$designs, ignore.case = TRUE)], guide[[design]],
                 label = design)
  }
})

test_that("one level prints on its own", {
  out <- capture.output(z <- mb_sms_explain(3))
  expect_equal(z$level, 3)
  expect_equal(grep("^Level", out, value = TRUE), "Level 3")
  expect_true(any(grepl("Difference-in-differences", out)))
  expect_error(mb_sms_explain(6), "`level`")
  expect_error(mb_sms_explain(2.5), "`level`")
})
