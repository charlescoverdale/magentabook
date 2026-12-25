# Each test pins a fault found in the December 2026 audit.

# Variance of the treatment effect in the Hussey and Hughes (2007) model by
# generalised least squares, over that of an individually randomised trial
# with the same number of observations. Outcome variance is 1.
hussey_hughes_deff <- function(T, clusters_per_step, m, icc) {
  n_clusters <- (T - 1) * clusters_per_step
  crossed_after <- rep(seq_len(T - 1), each = clusters_per_step)
  v_inv <- solve(matrix(icc, T, T) + diag((1 - icc) / m, T))
  info <- matrix(0, T + 1, T + 1)
  for (i in seq_len(n_clusters)) {
    x <- cbind(diag(T), as.numeric(seq_len(T) > crossed_after[i]))
    info <- info + t(x) %*% v_inv %*% x
  }
  solve(info)[T + 1, T + 1] / (4 / (n_clusters * T * m))
}

test_that("stepped-wedge design effect equals the Hussey-Hughes variance", {
  designs <- expand.grid(T = c(3, 5, 6, 9), m = c(1, 5, 20, 100), icc = c(0, 0.01, 0.05, 0.1, 0.6))
  for (i in seq_len(nrow(designs))) {
    d <- designs[i, ]
    expect_equal(mb_stepped_wedge(d$T, 4, d$m, d$icc)$deff_sw,
                 hussey_hughes_deff(d$T, 4, d$m, d$icc), tolerance = 1e-10)
  }
  expect_equal(mb_stepped_wedge(5, 4, 20, 0.05)$deff_sw, 2.862, tolerance = 1e-3)
})

test_that("the two factors of the stepped-wedge design effect mean what the help says", {
  T <- 5; m <- 20; icc <- 0.05
  res <- mb_stepped_wedge(T, 4, m, icc)
  # Parallel cluster trial, 16 clusters, each measured in all 5 periods
  parallel <- (4 / 16) * (icc + (1 - icc) / (m * T))
  individual <- 4 / (16 * T * m)
  expect_equal(res$deff_cluster, parallel / individual)
  expect_equal(res$correction_factor,
               hussey_hughes_deff(T, 4, m, icc) * individual / parallel)
})

test_that("a stepped-wedge trial with two periods stops", {
  expect_error(mb_stepped_wedge(2, 4, 20, 0.05), "at least 3")
})

test_that("stepped-wedge n_total counts every cluster", {
  trial <- expand.grid(person = 1:20, period = 1:5, cluster = 1:4, step = 1:4)
  expect_equal(mb_stepped_wedge(5, 4, 20, 0.05)$n_total, nrow(trial))
})

test_that("print and summary of a DiD give the level of the interval", {
  set.seed(1)
  d <- expand.grid(i = 1:50, tr = 0:1, po = 0:1)
  y <- 0.5 * d$tr * d$po + rnorm(200)
  z <- mb_did_2x2(y, d$tr, d$po, alpha = 0.1, quiet = TRUE)
  ci <- confint(lm(y ~ tr * po, d), "tr:po", level = 0.9)
  expect_equal(c(z$ci_low, z$ci_high), as.numeric(ci))
  expect_message(print(z), "90% CI")
  expect_output(summary(z), "90% CI")
  expect_message(print(mb_did_2x2(y, d$tr, d$po, quiet = TRUE)), "95% CI")
  expect_message(print(mb_did_2x2(y, d$tr, d$po, alpha = 0.001, quiet = TRUE)), "99.9% CI")
})

test_that("unused cluster levels are not counted as clusters", {
  skip_if_not_installed("sandwich")
  set.seed(2)
  id <- rep(1:100, each = 10); tr <- as.integer(id %% 2 == 0)
  po <- rep(rep(0:1, each = 5), 100)
  y <- rnorm(100)[id] + rnorm(1000)
  keep <- id <= 12
  f <- factor(id)[keep]
  ref <- sandwich::vcovCL(lm(y ~ tr * po, subset = keep), cluster = id[keep], type = "HC1")
  z <- mb_did_2x2(y[keep], tr[keep], po[keep], cluster = f)
  expect_equal(z$se, sqrt(ref[4, 4]))
  expect_equal(z$df, 11)

  p <- expand.grid(id = 1:40, t = 1:6)
  p$tr <- as.integer(p$id %% 2 == 0)
  p$y <- rnorm(40)[p$id] + rnorm(240)
  p$f <- factor(p$id)
  q <- p[p$id <= 10, ]
  numeric_id <- mb_event_study(q$y, q$id, q$t, 4, q$tr, 2, 2, cluster = q$id)
  factor_id  <- mb_event_study(q$y, q$f, q$t, 4, q$tr, 2, 2, cluster = q$f)
  expect_equal(factor_id$se, numeric_id$se)
  expect_equal(factor_id$n_units, 10)
})

test_that("a missing cluster stops", {
  tr <- rep(0:1, each = 20); po <- rep(0:1, 20); y <- as.numeric(1:40)
  cl <- c(NA, rep(1:20, 2)[-1])
  expect_error(mb_did_2x2(y, tr, po, cluster = cl), "cluster.*NA")
  p <- expand.grid(id = 1:10, t = 1:6)
  p$cl <- p$id; p$cl[1] <- NA
  expect_error(
    mb_event_study(seq_len(60), p$id, p$t, 4, p$id <= 5, 2, 2, cluster = p$cl),
    "cluster.*NA"
  )
})

test_that("a covariate that separates the arms is flagged", {
  tr <- rep(0:1, each = 50)
  b <- mb_balance_table(treated = tr, region = tr, lower = 1 - tr,
                        kind = ifelse(tr == 1, "b", "a"), same = rep(0.1, 100))
  expect_equal(b$smd, c(Inf, -Inf, Inf, 0))
  expect_equal(b$imbalanced, c(TRUE, TRUE, TRUE, FALSE))
})

test_that("balance is unknown when an arm has one value", {
  b <- mb_balance_table(treated = c(1, 0, 0, 0), x = c(9, 1, 2, 3))
  expect_true(is.na(b$smd))
  expect_true(is.na(b$imbalanced))
  expect_message(print(b), "Imbalanced rows")
})

test_that("balance ignores unused levels and explains a single level", {
  tr <- rep(0:1, each = 30)
  region <- factor(rep(c("n", "s"), 30), levels = c("e", "n", "s"))
  expect_equal(mb_balance_table(treated = tr, region = region)$covariate, "region:s")
  expect_error(mb_balance_table(treated = tr, one = rep("a", 60)), "single level")
})

test_that("mb_mde() stops when no increase is detectable", {
  power <- function(p1, p2, n) {
    h <- abs(2 * asin(sqrt(p2)) - 2 * asin(sqrt(p1)))
    pnorm(h * sqrt(n / 2) - qnorm(0.975)) + pnorm(-h * sqrt(n / 2) - qnorm(0.975))
  }
  for (z in list(c(0.95, 20), c(0.95, 50), c(0.98, 100))) {
    expect_lt(power(z[1], 1, z[2]), 0.8)
    expect_error(mb_mde(z[2], type = "proportion", baseline = z[1]), "detectable")
  }
  # Where an answer exists, it has the power asked for
  m <- mb_mde(100, type = "proportion", baseline = 0.9)
  expect_equal(power(0.9, 0.9 + m, 100), 0.8, tolerance = 1e-4)
})

test_that("mb_qaly() counts a part-year as a part", {
  expect_equal(mb_qaly(0.8, years = 2.5), 2)
  expect_equal(mb_qaly(0.8, years = 2.5, discount_rate = 0), 2)
  expect_equal(mb_qaly(0.8, years = 2.5, discount_rate = 0.035),
               0.8 * (1 + 1 / 1.035 + 0.5 / 1.035^2))
  expect_equal(mb_qaly(1, years = 0.5, discount_rate = 0.035), 0.5)
  expect_equal(mb_qaly(c(0.8, 0.7, 0.6), years = 2.5), 0.8 + 0.7 + 0.3)
  # Whole years are unchanged
  expect_equal(mb_qaly(c(0.8, 0.7), years = 2, discount_rate = 0.035), 0.8 + 0.7 / 1.035)
})

test_that("mb_its() drops `lag` observations, whatever the units of time", {
  set.seed(5)
  y <- rnorm(40)
  same_fit <- function(time, t0, lag) {
    d <- data.frame(y, time, post = as.numeric(time >= t0))
    d <- d[-(20 - seq_len(lag) + 1), ]
    b <- coef(lm(y ~ time + post + I((time - t0) * post), d))
    z <- mb_its(y, time, t0, lag = lag)
    expect_equal(z$n, 40 - lag)
    expect_equal(z$level_change, b[[3]], tolerance = 1e-6)
    expect_equal(z$slope_change, b[[4]], tolerance = 1e-6)
  }
  quarters <- 2000 + (0:39) / 4
  same_fit(quarters, quarters[21], 1)
  days <- seq(0, by = 30, length.out = 40)
  same_fit(days, days[21], 3)
  # By time, not by row
  o <- c(40:1)
  expect_equal(mb_its(y[o], days[o], days[21], lag = 3)$level_change,
               mb_its(y, days, days[21], lag = 3)$level_change)
})

test_that("mb_its() copes with time in seconds", {
  set.seed(6)
  day <- 1:40
  y <- 0.1 * day + 2 * (day > 20) + rnorm(40)
  sec <- 1.7e9 + 86400 * day
  fit <- lm(y ~ day + post + since, data.frame(y, day, post = as.numeric(day > 20),
                                               since = pmax(day - 21, 0)))
  z <- mb_its(y, sec, sec[21])
  se <- sqrt(diag(vcov(fit)))
  expect_equal(z$level_change, coef(fit)[[3]])
  expect_equal(z$slope_change * 86400, coef(fit)[[4]])
  expect_equal(z$se[["post"]], se[[3]])
  expect_equal(z$se[["post_time"]] * 86400, se[[4]])
  # In the original units, every coefficient and standard error agrees with lm()
  d <- mb_its(y, day, 21)
  expect_equal(unname(d$coefficients), unname(coef(fit)))
  expect_equal(unname(d$se), unname(se))
})

test_that("bundled ICCs are the published ones, or say they are not", {
  tbl <- mb_icc_reference()
  icc <- function(outcome) {
    unlist(tbl[tbl$outcome == outcome, c("icc_low", "icc_central", "icc_high")], use.names = FALSE)
  }
  # Hedges and Hedberg (2007), Table 2: reading, unconditional, grades K to 6 and 7 to 12
  k6  <- c(0.233, 0.239, 0.204, 0.271, 0.242, 0.263, 0.260)
  g12 <- c(0.174, 0.197, 0.250, 0.183, 0.174)
  expect_equal(icc("attainment_primary"),   c(min(k6), mean(k6), max(k6)),    tolerance = 3e-3)
  expect_equal(icc("attainment_secondary"), c(min(g12), mean(g12), max(g12)), tolerance = 3e-3)
  # Adams et al. (2004), abstract: median 0.010, interquartile range 0 to 0.032
  expect_equal(icc("clinical_outcome"), c(0, 0.010, 0.032))

  quoted <- tbl$outcome %in% c("attainment_primary", "attainment_secondary", "clinical_outcome")
  expect_true(all(tbl$value_source[quoted] == "table_quote"))
  expect_true(all(tbl$value_source[!quoted] == "illustrative"))
  expect_true(all(grepl("not taken from a published source", tbl$source[!quoted])))
  expect_true(all(grepl("[Nn]ot adjusted for prior attainment", tbl$notes[1:2])))
})

test_that("mb_icer() gives no ratio when one option dominates", {
  expect_equal(mb_icer(500, 50, 400, 40)$icer, 10)       # saves 100, loses 10
  expect_true(is.na(mb_icer(400, 50, 500, 40)$icer))     # A dominates
  expect_true(is.na(mb_icer(500, 40, 400, 50)$icer))     # B dominates
  expect_equal(mb_icer(500, 40, 400, 40)$icer, -Inf)
  expect_equal(mb_icer(400, 40, 500, 40)$icer, Inf)
  expect_message(print(mb_icer(400, 50, 500, 40)), "one option dominates")
})

test_that("proportions without type = \"proportion\" stop", {
  expect_error(mb_mde(500, baseline = 0.4), "proportion")
  expect_error(mb_power(500, p1 = 0.4, p2 = 0.5), "proportion")
  expect_error(mb_power(500, 0.3, p1 = 0.4), "proportion")
  expect_error(mb_sample_size(p1 = 0.4, p2 = 0.5), "type = \"proportion\"", fixed = TRUE)
})

test_that("sd must be positive", {
  expect_error(mb_mde(200, sd = -1), "positive")
  expect_error(mb_power(200, 0.3, sd = 0), "positive")
  expect_error(mb_sample_size(0.3, sd = -1), "positive")
})

test_that("the Maryland scale example matches the bundled rubric", {
  rubric <- mb_schedule_table("sms")
  did <- rubric$level[grepl("ifference-in-difference", rubric$design_examples)]
  rd <- tools::Rd_db("magentabook")[["mb_sms_rate.Rd"]]
  example <- capture.output(tools::Rd2ex(rd))
  level <- as.integer(gsub("\\D", "", grep("level +=", example, value = TRUE)))
  expect_equal(level, did)
  expect_false(any(grepl("adopts SMS", capture.output(tools::Rd2txt(rd)))))
})

test_that("exports include the whole plan and theory of change", {
  plan <- mb_evaluation_plan(
    "SCOPE1", mb_questions("QUESTION1", type = "impact"),
    c(impact = "METHOD1", process = "METHOD2"), list(baseline = "TIMING1", endline = "TIMING2"),
    "GOVERNANCE1", budget = 1234567
  )
  toc <- mb_theory_of_change("i", "a", "o", "u", "z", assumptions = "ASSUMED1",
                             external_factors = c("EXTERNAL1", "EXTERNAL2"))
  report <- mb_evaluation_report(plan = plan, toc = toc)
  wanted <- c("SCOPE1", "QUESTION1", "impact: METHOD1", "process: METHOD2", "baseline: TIMING1",
              "endline: TIMING2", "GOVERNANCE1", "GBP 1,234,567", "ASSUMED1",
              "EXTERNAL1; EXTERNAL2")

  skip_if_not_installed("openxlsx")
  f <- tempfile(fileext = ".xlsx"); on.exit(unlink(f), add = TRUE)
  mb_to_excel(report, f)
  text <- unlist(lapply(openxlsx::getSheetNames(f), function(s) unlist(openxlsx::read.xlsx(f, s))))
  for (w in wanted) expect_true(any(grepl(w, text, fixed = TRUE)), label = paste(w, "in Excel"))

  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  g <- tempfile(fileext = ".docx"); on.exit(unlink(g), add = TRUE)
  mb_to_word(report, g)
  text <- officer::docx_summary(officer::read_docx(g))$text
  for (w in wanted) expect_true(any(grepl(w, text, fixed = TRUE)), label = paste(w, "in Word"))
})

test_that("a rating or source that is left out is not recorded as the best one", {
  expect_error(
    mb_confidence(question = "q", evidence_strength = "weak", methodological_quality = "weak",
                  generalisability = "none", rationale = "r"),
    "rating.*missing"
  )
  expect_error(mb_counterfactual("no comparison group"), "source.*missing")
})

test_that("text with braces prints as written", {
  expect_message(print(mb_cea(10, 2, "Pilot {phase 1}")), "Pilot {phase 1}", fixed = TRUE)
  claim <- mb_contribution_claim("c", "Interviews {1 + 1}", "Survey {x}", strength = "weak")
  expect_message(print(claim), "Interviews {1 + 1}", fixed = TRUE)
  expect_message(print(claim), "Survey {x}", fixed = TRUE)
})

test_that("mb_to_latex() escapes the name of the evaluation", {
  row <- function(name) {
    grep("^Name", strsplit(mb_to_latex(mb_evaluation_report(name = name)), "\n")[[1]], value = TRUE)
  }
  expect_equal(row("A & B 50%"), "Name & A \\& B 50\\% \\\\")
  expect_equal(row("a_b #1 $2 {x}"), "Name & a\\_b \\#1 \\$2 \\{x\\} \\\\")
  expect_equal(row("C:\\x"), "Name & C:\\textbackslash{}x \\\\")
})

test_that("treated and post must be logical or 0/1", {
  y <- as.numeric(1:8); post <- rep(0:1, 4)
  expect_error(mb_did_2x2(y, rep(c("yes", "no"), each = 4), post), "logical or 0/1")
  expect_error(mb_did_2x2(y, rep(c(0, 2), each = 4), post), "logical or 0/1")
  expect_error(mb_did_2x2(y, c(NA, 0, 0, 0, 1, 1, 1, 1), post), "NA")
  expect_error(mb_balance_table(treated = rep(c(0, 2), 4), x = y), "logical or 0/1")
  p <- expand.grid(id = 1:10, t = 1:6)
  tr <- p$id <= 5; tr[1] <- NA
  expect_error(mb_event_study(seq_len(60), p$id, p$t, 4, tr, 2, 2), "treated.*NA")
  id <- p$id; id[1] <- NA
  expect_error(mb_event_study(seq_len(60), id, p$t, 4, p$id <= 5, 2, 2), "unit.*NA")
})
