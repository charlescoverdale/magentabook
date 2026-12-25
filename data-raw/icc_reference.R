# Build inst/extdata/icc_reference.csv
#
# Reference intra-class correlation coefficients for cluster-RCT
# planning across UK policy domains.
#
# Every row carries a `value_source` flag.
#   "table_quote"  = taken from the published table or abstract named in
#                    `source`
#   "illustrative" = a plausible planning value chosen for this package,
#                    not taken from a published source
#
# To upgrade a row, open the source, copy its figures and name the table.
#
# Sources read:
# - Hedges & Hedberg (2007). Intraclass Correlation Values for
#   Planning Group-Randomized Trials in Education. Educational
#   Evaluation and Policy Analysis 29(1). Read in the working paper
#   version: https://www.ipr.northwestern.edu/documents/working-papers/2006/IPR-WP-06-12.pdf
# - Adams, Gulliford, Ukoumunne, Eldridge, Chinn & Campbell (2004).
#   Patterns of intra-cluster correlation from primary care research
#   to inform study design and analysis. Journal of Clinical
#   Epidemiology 57(8). Read in the abstract.

# Hedges & Hedberg Table 2, reading, all schools, unconditional model.
# Grade 11 is not in the table.
hh_table2 <- c(K = 0.233, "1" = 0.239, "2" = 0.204, "3" = 0.271, "4" = 0.242,
               "5" = 0.263, "6" = 0.260, "7" = 0.174, "8" = 0.197, "9" = 0.250,
               "10" = 0.183, "12" = 0.174)
primary   <- hh_table2[c("K", "1", "2", "3", "4", "5", "6")]
secondary <- hh_table2[c("7", "8", "9", "10", "12")]
lmh <- function(x) round(c(min(x), mean(x), max(x)), 3)

icc_reference <- data.frame(
  domain = c(
    "education", "education", "education", "education",
    "health", "health", "health",
    "employment", "employment",
    "local_government", "local_government",
    "criminal_justice", "criminal_justice",
    "housing"
  ),
  outcome = c(
    "attainment_primary", "attainment_secondary", "attendance", "attainment_classroom",
    "clinical_outcome", "patient_satisfaction", "bp_management",
    "job_entry", "wage",
    "service_use", "satisfaction",
    "reoffending", "case_disposal_time",
    "tenancy_sustainment"
  ),
  unit_of_clustering = c(
    "school", "school", "school", "classroom",
    "gp_practice", "gp_practice", "gp_practice",
    "jobcentre", "jobcentre",
    "local_authority", "local_authority",
    "probation_office", "court",
    "housing_association"
  ),
  icc_low     = c(NA, NA, 0.05, 0.15, 0, 0.02, 0.02, 0.02, 0.03,
                  0.03, 0.05, 0.02, 0.05, 0.04),
  icc_central = c(NA, NA, 0.08, 0.20, 0.010, 0.04, 0.03, 0.04, 0.06,
                  0.06, 0.08, 0.04, 0.10, 0.07),
  icc_high    = c(NA, NA, 0.12, 0.25, 0.032, 0.08, 0.05, 0.08, 0.10,
                  0.10, 0.12, 0.07, 0.15, 0.12),
  value_source = "illustrative",
  source = "Illustrative planning value, not taken from a published source",
  notes = c(
    "Pupil-level reading within US schools, kindergarten to grade 6. Lowest, mean and highest of the grade-level ICCs. Not adjusted for prior attainment",
    "Pupil-level reading within US schools, grades 7 to 12 (grade 11 not reported). Lowest, mean and highest of the grade-level ICCs. Not adjusted for prior attainment",
    "Pupil-level attendance within schools",
    "Pupil-level outcomes within classrooms",
    "Patient-level outcomes within GP practices. Lower quartile, median and upper quartile over 1,039 variables from 31 primary care studies, not only clinical outcomes. Unadjusted",
    "Patient-level satisfaction within GP practices",
    "Hypertension management within GP practices",
    "Claimant-level outcomes within Jobcentre Plus offices",
    "Claimant wage outcomes within Jobcentres",
    "Resident-level outcomes within local authorities",
    "Resident satisfaction within local authorities",
    "Offender-level reoffending within probation areas",
    "Case-level disposal time within courts",
    "Tenant-level outcomes within housing associations"
  ),
  stringsAsFactors = FALSE
)

iccs <- c("icc_low", "icc_central", "icc_high")
icc_reference[1, iccs] <- lmh(primary)
icc_reference[2, iccs] <- lmh(secondary)
quoted <- c(1, 2, 5)
icc_reference$value_source[quoted] <- "table_quote"
icc_reference$source[1:2] <- "Hedges & Hedberg (2007), Table 2, unconditional model"
icc_reference$source[5] <- "Adams et al. (2004), Journal of Clinical Epidemiology 57(8), abstract"

utils::write.csv(
  icc_reference,
  file = "inst/extdata/icc_reference.csv",
  row.names = FALSE
)
