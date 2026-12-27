#' Compare two options on cost and effect
#'
#' Works out what option B costs and achieves beyond option A, the
#' incremental cost-effectiveness ratio (ICER) where there is a trade-off,
#' and the net benefit at any value per unit of effect.
#'
#' @param cost_a,effect_a Cost and effect of option A.
#' @param cost_b,effect_b Cost and effect of option B, in the same units, price
#'   year and discounting as option A.
#' @param wtp Optional. What one unit of effect is worth (willingness to pay),
#'   in the units of cost. One number or several.
#' @param label_a,label_b Names of the two options, for printing.
#'
#' @return A list, which prints as a short summary:
#' - `delta_cost`, `delta_effect`: B minus A.
#' - `dominance`: which case applies (see below).
#' - `icer`: `delta_cost / delta_effect`, or `NA` if there is no trade-off.
#' - `wtp`, `net_benefit`: if `wtp` is given,
#'   `wtp * delta_effect - delta_cost` for each value. B is worth
#'   choosing over A when it is above zero.
#'
#' together with the inputs.
#'
#' @details
#' `dominance` is one of:
#' - `"b_dominates"`: B costs no more and achieves no less, and is better on
#'   at least one of them. Choose B.
#' - `"a_dominates"`: the reverse. Choose A.
#' - `"b_more_costly_more_effective"`: the ICER is what B pays for each extra
#'   unit of effect. Lower is better for B.
#' - `"b_less_costly_less_effective"`: the ICER is what B saves for each unit
#'   of effect given up, so *higher* is better for B.
#' - `"no_difference"`: the same cost and the same effect.
#'
#' Net benefit needs no such care: above zero always favours B.
#'
#' @references
#' HM Treasury (2026). The Magenta Book: Annex A, Analytical methods
#' for use within an evaluation. Section A3.3 on cost-effectiveness
#' analysis and Section A3.4 on cost utility analysis.
#' <https://www.gov.uk/government/publications/the-magenta-book>.
#'
#' Drummond, M. F., Sculpher, M. J., Claxton, K., Stoddart, G. L.,
#' Torrance, G. W. (2015). Methods for the Economic Evaluation of
#' Health Care Programmes (4th ed.). Oxford University Press.
#'
#' @family cost-effectiveness
#'
#' @export
#' @examples
#' mb_icer(cost_a = 1e6, effect_a = 200, cost_b = 1.5e6, effect_b = 300,
#'         wtp = c(4000, 6000), label_a = "Status quo", label_b = "Enhanced")
mb_icer <- function(cost_a, effect_a, cost_b, effect_b, wtp = NULL,
                    label_a = "A", label_b = "B") {
  check_number(cost_a, "cost_a")
  check_number(effect_a, "effect_a")
  check_number(cost_b, "cost_b")
  check_number(effect_b, "effect_b")
  check_text(label_a, "label_a")
  check_text(label_b, "label_b")
  if (!is.null(wtp)) {
    check_numbers(wtp, "wtp")
    if (any(wtp < 0)) stop("`wtp` must not be negative.", call. = FALSE)
  }
  # 0.1 + 0.2 is not quite 0.3, so treat amounts equal up to rounding as equal
  gap <- function(a, b) if (abs(b - a) <= 1e-12 * max(abs(a), abs(b))) 0 else b - a
  delta_cost   <- gap(cost_a, cost_b)
  delta_effect <- gap(effect_a, effect_b)
  dominance <- if (delta_cost == 0 && delta_effect == 0) {
    "no_difference"
  } else if (delta_cost <= 0 && delta_effect >= 0) {
    "b_dominates"
  } else if (delta_cost >= 0 && delta_effect <= 0) {
    "a_dominates"
  } else if (delta_cost > 0) {
    "b_more_costly_more_effective"
  } else {
    "b_less_costly_less_effective"
  }
  trade_off <- grepl("costly", dominance)
  out <- list(
    label_a = label_a, label_b = label_b,
    cost_a = cost_a, effect_a = effect_a, cost_b = cost_b, effect_b = effect_b,
    delta_cost = delta_cost, delta_effect = delta_effect, dominance = dominance,
    icer = if (trade_off) delta_cost / delta_effect else NA_real_
  )
  if (!is.null(wtp)) {
    out$wtp <- wtp
    out$net_benefit <- wtp * delta_effect - delta_cost
  }
  structure(out, class = "mb_icer")
}

#' @export
print.mb_icer <- function(x, ...) {
  cat(x$label_b, " compared with ", x$label_a, "\n", sep = "")
  cat("  Extra cost:    ", in_full(x$delta_cost), "\n", sep = "")
  cat("  Extra effect:  ", in_full(x$delta_effect), "\n", sep = "")
  cat("  ", switch(
    x$dominance,
    no_difference = "No difference",
    b_dominates = paste(x$label_b, "is the better value: no trade-off"),
    a_dominates = paste(x$label_a, "is the better value: no trade-off"),
    b_more_costly_more_effective = paste("Cost per extra unit of effect:", in_full(x$icer)),
    b_less_costly_less_effective = paste("Saving per unit of effect given up:", in_full(x$icer))
  ), "\n", sep = "")
  if (!is.null(x$wtp)) {
    cat(paste0("  Net benefit at ", in_full(x$wtp), " per unit: ", in_full(x$net_benefit), "\n"),
        sep = "")
  }
  invisible(x)
}

#' Cost-effectiveness acceptability curve
#'
#' For draws of the extra cost and extra effect of option B over option A, such
#' as those from a probabilistic sensitivity analysis or a bootstrap, gives the
#' share of draws in which B is worth its cost, at each value per unit of
#' effect.
#'
#' @param delta_cost,delta_effect Numeric vectors of the same length: the extra
#'   cost and extra effect of B in each draw.
#' @param wtp_grid Values per unit of effect (willingness to pay) to try.
#'
#' @return A data frame with one row for each value: `wtp`, and
#'   `prob_cost_effective`, the share of draws in which
#'   `wtp * delta_effect - delta_cost` is above zero.
#'
#' @references
#' Fenwick, E., Claxton, K., Sculpher, M. (2001). Representing
#' uncertainty: the role of cost-effectiveness acceptability
#' curves. Health Economics 10(8). <doi:10.1002/hec.635>.
#'
#' @family cost-effectiveness
#'
#' @export
#' @examples
#' set.seed(4)
#' delta_cost   <- rnorm(1000, mean = 50000, sd = 10000)
#' delta_effect <- rnorm(1000, mean = 2, sd = 0.5)
#' curve <- mb_ceac(delta_cost, delta_effect, wtp_grid = seq(0, 60000, by = 10000))
#' curve
#' plot(curve, type = "l", ylim = c(0, 1))
mb_ceac <- function(delta_cost, delta_effect, wtp_grid) {
  check_numbers(delta_cost, "delta_cost")
  check_numbers(delta_effect, "delta_effect")
  check_numbers(wtp_grid, "wtp_grid")
  if (any(wtp_grid < 0)) stop("`wtp_grid` must not be negative.", call. = FALSE)
  if (length(delta_cost) != length(delta_effect)) {
    stop("`delta_cost` and `delta_effect` must be the same length.", call. = FALSE)
  }
  data.frame(
    wtp = wtp_grid,
    prob_cost_effective = vapply(wtp_grid, function(value) {
      mean(value * delta_effect - delta_cost > 0)
    }, numeric(1))
  )
}

#' Quality-adjusted life years
#'
#' Adds up years lived, each weighted by its health-related quality of life.
#'
#' @param utility Quality of life, at most 1 (full health). Death is 0, and
#'   states worse than death are below 0. Either one number, or one for each
#'   year.
#' @param persons Number of people. Default `1`.
#' @param years Number of years. Default is one for each value of `utility`. A
#'   part-year counts as that fraction of the last year.
#' @param discount_rate Annual discount rate as a decimal, such as `0.035`.
#'   Default `0`, no discounting. The first year is not discounted.
#'
#' @return One number: the total QALYs.
#'
#' @details
#' \deqn{\text{QALYs} = \text{persons} \times \sum_{t=0}^{T-1} \frac{u_t}{(1+r)^t}}
#'
#' where \eqn{u_t} is the quality of life in year \eqn{t} and \eqn{r} the
#' discount rate.
#'
#' @references
#' Drummond, M. F., Sculpher, M. J., Claxton, K., Stoddart, G. L.,
#' Torrance, G. W. (2015). Methods for the Economic Evaluation of
#' Health Care Programmes (4th ed.). Oxford University Press.
#'
#' @family cost-effectiveness
#'
#' @export
#' @examples
#' mb_qaly(utility = 0.8, persons = 100, years = 5)
#' mb_qaly(utility = 0.8, persons = 100, years = 5, discount_rate = 0.035)
#' mb_qaly(utility = c(0.5, 0.7, 0.9), persons = 50)
mb_qaly <- function(utility, persons = 1, years = length(utility), discount_rate = 0) {
  check_numbers(utility, "utility")
  if (any(utility > 1)) stop("`utility` must be at most 1, which is full health.", call. = FALSE)
  check_number(persons, "persons", above = 0)
  check_number(years, "years", above = 0)
  check_number(discount_rate, "discount_rate", from = 0, below = 1)
  n <- ceiling(years)
  if (length(utility) == 1L) utility <- rep(utility, n)
  if (length(utility) != n) {
    stop("`utility` must be one number, or one for each of the ", n, " years. It has ",
         length(utility), ".", call. = FALSE)
  }
  # With 2.5 years, the third year counts for half
  lived <- c(rep(1, n - 1), years - n + 1)
  persons * sum(utility * lived / (1 + discount_rate)^(seq_len(n) - 1))
}
