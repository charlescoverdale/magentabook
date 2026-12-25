# Build inst/extdata/data_versions.csv
#
# Vintage metadata for every CSV bundled in inst/extdata/. Critical
# for reproducibility AND for being honest about which content is a
# direct quotation from a primary source vs. a researcher synthesis.

data_versions <- data.frame(
  dataset = c(
    "sms_rubric",
    "confidence_rubric",
    "icc_reference",
    "question_taxonomy"
  ),
  source = c(
    paste(
      "Sherman, Gottfredson, MacKenzie, Eck, Reuter & Bushway (1997).",
      "Preventing Crime: What Works, What Doesn't, What's Promising.",
      "Numeric levels 1-5 are the original Maryland Scientific Methods Scale."
    ),
    paste(
      "Synthesised from What Works Centre confidence-rating traditions:",
      "Education Endowment Foundation (5 padlocks), Early Intervention",
      "Foundation (Foundation Standards), College of Policing (1-5 scale),",
      "and the Justice Data Lab (red / amber / green). Three-level high /",
      "medium / low structure adopted to align with HM Treasury Magenta",
      "Book (2026) Chapter 3.6 and Annex A Section A3 on value-for-money",
      "evaluation methods."
    ),
    paste(
      "Hedges & Hedberg (2007) Table 2 for school attainment; Adams,",
      "Gulliford, Ukoumunne, Eldridge, Chinn & Campbell (2004) for GP",
      "practices; the other rows are illustrative values chosen for this",
      "package."
    ),
    paste(
      "HM Treasury Magenta Book (2026) Chapter 1.8 on types of evaluation",
      "(process, impact, value for money) and Chapter 2 on evaluation",
      "scoping; Annex A on analytical methods for use within an",
      "evaluation."
    )
  ),
  last_updated = c("2026-05-19", "2026-05-19", "2026-12-25", "2026-05-19"),
  notes = c(
    paste(
      "Numeric levels 1-5 are direct from Sherman et al. (1997). Word",
      "labels (Weakest / Weak / Moderate / Strong / Strongest) follow",
      "What Works UK / Education Endowment Foundation convention.",
      "Design examples and typical-use columns are magentabook synthesis."
    ),
    paste(
      "Not a direct quotation from the Magenta Book. magentabook",
      "synthesis of cross-What-Works-Centre confidence-rating traditions.",
      "Three-level structure designed for Treasury / consultancy",
      "decision-grade reporting."
    ),
    paste(
      "Intra-class correlation coefficients for planning. Each row is",
      "tagged with value_source = 'table_quote' (taken from the published",
      "table or abstract named in source) or 'illustrative' (chosen for",
      "this package, not from a published source). School attainment",
      "values are for US schools and not adjusted for prior attainment.",
      "Compute ICCs from baseline data wherever feasible."
    ),
    paste(
      "Magenta Book canonical evaluation question taxonomy with methods",
      "and chapter references. Sub-types (e.g. 'attribution',",
      "'fidelity') are conventional categories used across HMG",
      "evaluation practice."
    )
  ),
  stringsAsFactors = FALSE
)

utils::write.csv(
  data_versions,
  file = "inst/extdata/data_versions.csv",
  row.names = FALSE
)
