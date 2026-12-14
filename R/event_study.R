#' Simple event-study coefficients
#'
#' Estimates a panel event-study with unit and time fixed effects
#' and event-time dummies. Treatment time is fixed across treated
#' units (no staggered adoption). Returns coefficients for `leads`
#' periods before and `lags` periods after treatment, with the
#' period immediately before treatment (`event_time = -1`) omitted
#' as the reference category.
#'
#' @param y Numeric vector of outcomes.
#' @param unit Vector identifying units (panel ID).
#' @param time Numeric vector of time indices.
#' @param treatment_time Numeric scalar. The first treated period.
#'   Units with `treated = 0` (never-treated) are pure controls.
#' @param treated Logical or 0/1 numeric vector indicating
#'   whether each observation belongs to a treated unit. The design
#'   requires at least some never-treated control units; without
#'   them the event-time dummies are collinear with the time fixed
#'   effects.
#' @param leads Integer >= 0. Number of pre-treatment periods to
#'   include. Default `3`.
#' @param lags Integer >= 0. Number of post-treatment periods.
#'   Default `3`.
#' @param endpoints How to treat treated observations whose event
#'   time falls outside the `[-leads, lags]` window. `"bin"` (default)
#'   pools them into the endpoint dummies, so the `-leads` coefficient
#'   covers every event time at or before `-leads` and the `lags`
#'   coefficient every event time at or after `lags` (Schmidheiny and
#'   Siegloch 2023). `"drop"` removes those observations instead.
#'   Either way, the reference category is `event_time = -1` alone. With
#'   `leads` of 0 or 1 there are no lead dummies, so all pre-treatment
#'   periods form the reference category.
#' @param cluster Optional vector identifying clusters for
#'   cluster-robust standard errors (CR1 with finite-sample
#'   correction `(G/(G-1)) * (N-1)/(N-K)`). Common choice: pass
#'   `unit` to cluster at the unit level. If `NULL` (default),
#'   conventional OLS SEs are returned.
#' @param quiet Logical. If `FALSE` (default), the print method
#'   appends a one-line reminder that this is a fixed-treatment-
#'   time event study and points to \pkg{fixest} (`sunab()`) or
#'   \pkg{did} for staggered adoption. Set to `TRUE` to suppress.
#'
#' @return An `mb_event_study` object: a list with `event_time`,
#'   `estimate`, `se`, plus `n`, `n_units`, `n_periods`,
#'   `treatment_time`, `endpoints`, `binned_range` (the event times
#'   each endpoint coefficient covers, or `NULL`), `n_dropped`,
#'   `cluster_robust`, and `vintage`.
#'
#' @details
#' Implements the canonical two-way fixed-effects event study:
#' \deqn{Y_{it} = \alpha_i + \gamma_t + \sum_{k \neq -1} \beta_k \mathbf{1}\{t - t^* = k, D_i = 1\} + \epsilon_{it}}
#'
#' For staggered adoption (units treated at different times), this
#' specification is biased under treatment-effect heterogeneity. Use
#' the heterogeneity-robust estimators of Callaway & Sant'Anna
#' (2021) or de Chaisemartin & D'Haultfoeuille (2020), available in
#' the \pkg{did}, \pkg{didimputation}, or \pkg{fixest} packages
#' (`fixest::feols` with `sunab()`).
#'
#' Treated observations outside the event window must not fall into
#' the reference category. If they did, the reference would mix
#' `event_time = -1` with treated post-window periods, and every
#' coefficient would be shifted by the average effect in those periods.
#' The `endpoints` argument controls this; see above.
#'
#' Standard errors are conventional OLS by default, or CR1
#' cluster-robust when `cluster` is supplied (they match
#' `sandwich::vcovCL(type = "HC1")` on the equivalent `lm()` fit).
#'
#' @references
#' Callaway, B., Sant'Anna, P. H. C. (2021). Difference-in-Differences
#' with Multiple Time Periods. Journal of Econometrics 225(2).
#' <doi:10.1016/j.jeconom.2020.12.001>.
#'
#' Schmidheiny, K., Siegloch, S. (2023). On Event Studies and
#' Distributed-Lags in Two-Way Fixed Effects Models: Identification,
#' Equivalence, and Generalization. Journal of Applied Econometrics
#' 38(5). <doi:10.1002/jae.2971>.
#'
#' de Chaisemartin, C., D'Haultfoeuille, X. (2020). Two-Way Fixed
#' Effects Estimators with Heterogeneous Treatment Effects. American
#' Economic Review 110(9). <doi:10.1257/aer.20181169>.
#'
#' HM Treasury (2026). The Magenta Book: Annex A, Analytical methods
#' for use within an evaluation. Section A2.7 on difference-in-difference
#' (the event study is a time-resolved generalisation of two-period
#' difference-in-difference).
#' <https://www.gov.uk/government/publications/the-magenta-book>.
#'
#' @family estimators
#' @seealso [mb_did_2x2()], [mb_its()].
#'
#' @export
#' @examples
#' set.seed(3)
#' n_units <- 50; n_periods <- 10; treat_time <- 6
#' panel <- expand.grid(unit = 1:n_units, time = 1:n_periods)
#' panel$treated <- as.integer(panel$unit <= 25)
#' panel$post    <- as.integer(panel$time >= treat_time)
#' panel$y <- 0.1 * panel$time + 0.5 * (panel$treated * panel$post) +
#'            rnorm(nrow(panel))
#' mb_event_study(
#'   y = panel$y, unit = panel$unit, time = panel$time,
#'   treatment_time = treat_time, treated = panel$treated,
#'   leads = 3, lags = 3
#' )
mb_event_study <- function(y, unit, time, treatment_time,
                           treated, leads = 3L, lags = 3L,
                           endpoints = c("bin", "drop"),
                           cluster = NULL, quiet = FALSE) {
  endpoints <- match.arg(endpoints)
  validate_numeric(y,    arg = "y")
  validate_numeric(time, arg = "time")
  if (length(unit) != length(y) || length(time) != length(y)) {
    cli::cli_abort("{.arg y}, {.arg unit}, and {.arg time} must be the same length.")
  }
  validate_numeric(treatment_time, arg = "treatment_time")
  validate_scalar(treatment_time,  arg = "treatment_time")
  validate_numeric(leads, arg = "leads", require_non_negative = TRUE)
  validate_scalar(leads,  arg = "leads")
  validate_numeric(lags,  arg = "lags",  require_non_negative = TRUE)
  validate_scalar(lags,   arg = "lags")
  if (leads != as.integer(leads)) cli::cli_abort("{.arg leads} must be a non-negative integer.")
  if (lags  != as.integer(lags))  cli::cli_abort("{.arg lags} must be a non-negative integer.")

  if (length(treated) != length(y)) {
    cli::cli_abort("{.arg treated} must be the same length as {.arg y}.")
  }
  treated <- as.integer(as.logical(treated))
  if (sum(treated == 0L) == 0L) {
    cli::cli_abort(
      "Need at least one never-treated control unit; otherwise event-time dummies are collinear with time fixed effects."
    )
  }

  if (!is.null(cluster) && length(cluster) != length(y)) {
    cli::cli_abort("{.arg cluster} must have length {.val {length(y)}}.")
  }

  event_time <- time - treatment_time
  lo <- -max(leads, 1)
  is_tr <- treated == 1L
  below <- is_tr & event_time < lo
  above <- is_tr & event_time > lags

  binned_range <- NULL
  n_dropped <- 0L
  if (endpoints == "bin") {
    binned_range <- list()
    if (leads >= 2 && any(below)) {
      binned_range[[as.character(-leads)]] <- c(min(event_time[below]), -leads)
    }
    if (any(above)) {
      binned_range[[as.character(lags)]] <- c(lags, max(event_time[above]))
    }
    if (length(binned_range) == 0L) binned_range <- NULL
    event_time[below] <- lo
    event_time[above] <- lags
  } else {
    keep <- !(below | above)
    n_dropped <- sum(!keep)
    y <- y[keep]; unit <- unit[keep]; time <- time[keep]
    treated <- treated[keep]; event_time <- event_time[keep]
    if (!is.null(cluster)) cluster <- cluster[keep]
  }

  ks <- setdiff(seq(-leads, lags), -1L)
  D_event <- vapply(ks, function(k) as.integer(event_time == k & treated == 1L), integer(length(y)))
  D_event <- matrix(D_event, nrow = length(y))
  colnames(D_event) <- sprintf("k_%s", ks)

  unit_f <- as.factor(unit)
  time_f <- as.factor(time)

  X_unit <- stats::model.matrix(~ unit_f - 1)[, -1, drop = FALSE]
  X_time <- stats::model.matrix(~ time_f - 1)[, -1, drop = FALSE]
  X <- cbind(1, X_unit, X_time, D_event)

  XtX_inv <- tryCatch(
    solve(crossprod(X)),
    error = function(e) cli::cli_abort("Design matrix is singular. Check unit/time coverage and event-time grid.")
  )
  beta <- drop(XtX_inv %*% crossprod(X, y))
  resid <- y - drop(X %*% beta)
  n <- length(y); k <- ncol(X)

  cluster_robust <- FALSE
  if (is.null(cluster)) {
    sigma2 <- sum(resid^2) / max(n - k, 1L)
    vcov_b <- sigma2 * XtX_inv
  } else {
    if (length(cluster) != n) {
      cli::cli_abort("{.arg cluster} must have length {.val {n}}.")
    }
    g <- as.factor(cluster)
    G <- nlevels(g)
    if (G < 2L) cli::cli_abort("Need at least 2 clusters for cluster-robust SEs.")
    meat <- matrix(0, nrow = k, ncol = k)
    for (lvl in levels(g)) {
      idx <- which(g == lvl)
      X_g <- X[idx, , drop = FALSE]
      u_g <- resid[idx]
      Xu  <- crossprod(X_g, u_g)
      meat <- meat + tcrossprod(Xu)
    }
    correction <- (G / (G - 1)) * ((n - 1) / (n - k))
    vcov_b <- correction * XtX_inv %*% meat %*% XtX_inv
    cluster_robust <- TRUE
  }

  event_idx <- (k - length(ks) + 1L):k
  estimate <- unname(beta[event_idx])
  se       <- sqrt(diag(vcov_b)[event_idx])

  out <- list(
    event_time     = ks,
    estimate       = estimate,
    se             = se,
    n              = n,
    n_units        = nlevels(unit_f),
    n_periods      = nlevels(time_f),
    treatment_time = treatment_time,
    endpoints      = endpoints,
    binned_range   = binned_range,
    n_dropped      = n_dropped,
    cluster_robust = cluster_robust,
    quiet          = isTRUE(quiet),
    vintage        = .mb_vintage()
  )
  class(out) <- c("mb_event_study", "list")
  out
}
