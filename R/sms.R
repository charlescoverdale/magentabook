#' The Maryland Scientific Methods Scale
#'
#' Prints the five levels used to judge how far a study design can show cause
#' and effect, with examples of the designs that can reach each.
#'
#' @param level Optional, 1 to 5. Default is all five.
#'
#' @return Invisibly, a data frame with columns `level`, `definition` and
#'   `designs`.
#'
#' @details
#' The Magenta Book does not use this scale. It is here because it is a common way in
#' the UK to say how strong a design is.
#'
#' The levels follow the version used by the What Works Centre for Local
#' Economic Growth (2016), in this package's words. They are the highest a
#' design can reach: a study that carries out its design badly scores lower.
#'
#' The original scale of Sherman et al. (1997) differs. It puts a
#' before-and-after study at Level 2, and some difference-in-differences studies
#' at Level 4. Say which version you used.
#'
#' The 2016 guide counts a time series for the treated group alone as a
#' before-and-after study, at most Level 2. That covers most interrupted time
#' series, a term it does not use. Nor does it name synthetic controls. They
#' compare treated and untreated units before and after, which by its
#' definitions is Level 3.
#'
#' @references
#' What Works Centre for Local Economic Growth (2016). Guide to scoring evidence
#' using the Maryland Scientific Methods Scale. The levels are also at
#' <https://whatworksgrowth.org/resource-library/the-maryland-scientific-methods-scale-sms/>.
#'
#' Sherman, L. W., Gottfredson, D. C., MacKenzie, D. L., Eck, J., Reuter, P.,
#' Bushway, S. (1997). Preventing Crime: What Works, What Doesn't, What's
#' Promising. Report to the US Congress. National Institute of Justice.
#'
#' @export
#' @examples
#' mb_sms_explain()
#' mb_sms_explain(3)
mb_sms_explain <- function(level = NULL) {
  scale <- read_table("sms_scale.csv")
  if (!is.null(level)) {
    check_number(level, "level", from = 1, to = 5, whole = TRUE)
    scale <- scale[scale$level == level, ]
  }
  wrap <- function(text) cat(strwrap(text, indent = 2, exdent = 2), sep = "\n")
  for (i in seq_len(nrow(scale))) {
    cat("Level ", scale$level[i], "\n", sep = "")
    wrap(scale$definition[i])
    wrap(paste("Designs:", scale$designs[i]))
  }
  invisible(scale)
}
