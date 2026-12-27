#' magentabook: size policy evaluations and compare cost-effectiveness
#'
#' Ten functions for two calculations that come up when evaluating a policy
#' under HM Treasury's Magenta Book. The package is not an official HM Treasury
#' product.
#'
#' **How big does the study need to be?** [mb_sample_size()], [mb_mde()] and
#' [mb_power()] for trials that assign people; [mb_cluster_design()] and
#' [mb_stepped_wedge()] for trials that assign schools, GP practices or other
#' groups; [mb_icc_reference()] for published intra-class correlations.
#'
#' **Which option is better value?** [mb_icer()] compares two options,
#' [mb_ceac()] allows for uncertainty and [mb_qaly()] adds up quality-adjusted
#' life years.
#'
#' [mb_sms_explain()] prints the five levels of the Maryland Scientific Methods
#' Scale, for judging how far a study design can show cause and effect.
#'
#' @references
#' HM Treasury (2026). The Magenta Book: Central Government Guidance on
#' Evaluation. <https://www.gov.uk/government/publications/the-magenta-book>.
#'
#' @keywords internal
"_PACKAGE"
