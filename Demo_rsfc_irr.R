# Descriptive statistics and Table 1: irritability and resting-state functional connectivity
# Output files (summary statistics only) are written to the results folder:
#   table1_demographics.csv       - Table 1
#   irritability_descriptives.csv - alpha, M, SD, and tonic-phasic r (Measures section)

library(dplyr)
library(psych)

# Data folder
data_dir <- "/Users/kaczka1/Documents/Irr_rsfc/Latest analysis scripts"

# Folder for summary output files
results_dir <- file.path(data_dir, "results")
dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)

## load data ##
data <- readRDS(file.path(data_dir, "Standard", "Irr_rsfc_standard.rds"))
N <- nrow(data)
N

# Helper: n and percent for each category; stops if counts do not sum to N
n_pct <- function(x, variable, labels = NULL) {
  tab <- table(x, useNA = "ifany")
  stopifnot("Category counts do not sum to N" = sum(tab) == N)
  category <- names(tab)
  if (!is.null(labels)) category <- labels[category]
  data.frame(
    variable = variable,
    category = unname(category),
    n = as.vector(tab),
    pct = round(100 * as.vector(tab) / N, 1),
    M = NA_real_,
    SD = NA_real_
  )
}

###################################
#### Irritability descriptives ####
###################################

items_total  <- c("cbcl_q03_p_b", "cbcl_q68_p_b", "cbcl_q86_p_b", "cbcl_q87_p_b", "cbcl_q88_p_b", "cbcl_q95_p_b")
items_tonic  <- c("cbcl_q86_p_b", "cbcl_q87_p_b", "cbcl_q88_p_b")
items_phasic <- c("cbcl_q03_p_b", "cbcl_q68_p_b", "cbcl_q95_p_b")

# Internal consistency (Cronbach's alpha)
alpha_total  <- psych::alpha(data[, items_total])
alpha_tonic  <- psych::alpha(data[, items_tonic])
alpha_phasic <- psych::alpha(data[, items_phasic])
alpha_total; alpha_tonic; alpha_phasic

# Alpha, mean, and SD for each score, plus the tonic-phasic correlation
irritability_descriptives <- data.frame(
  measure = c("Overall irritability", "Tonic irritability", "Phasic irritability",
              "Tonic-phasic correlation"),
  n_items = c(6, 3, 3, NA),
  alpha = c(alpha_total$total$raw_alpha, alpha_tonic$total$raw_alpha,
            alpha_phasic$total$raw_alpha, NA),
  M = c(mean(data$irritability_b), mean(data$tonic_b), mean(data$phasic_b), NA),
  SD = c(sd(data$irritability_b), sd(data$tonic_b), sd(data$phasic_b), NA),
  r = c(NA, NA, NA, cor(data$tonic_b, data$phasic_b)),
  N = N
)
irritability_descriptives
write.csv(irritability_descriptives,
          file.path(results_dir, "irritability_descriptives.csv"), row.names = FALSE)

###############################
#### Table 1: Demographics ####
###############################

# Age (months)
age_row <- data.frame(
  variable = "Age (months)", category = "M (SD)", n = N, pct = NA_real_,
  M = mean(data$interview_age_b), SD = sd(data$interview_age_b)
)

# Sex (0 = male, 1 = female)
sex_rows <- n_pct(data$FEMALE_b, "Sex", labels = c("0" = "Male", "1" = "Female"))

# Race/ethnicity (ABCD race_ethnicity)
race_rows <- n_pct(data$race_ethnicity, "Race/ethnicity", labels = c(
  "1" = "White", "2" = "Black", "3" = "Hispanic",
  "4" = "Asian", "5" = "Other/multiracial"
))

# Household income
income_rows <- n_pct(data$demo_comb_income_v2_b, "Household income", labels = c(
  "1" = "Less than $5,000",
  "2" = "$5,000 through $11,999",
  "3" = "$12,000 through $15,999",
  "4" = "$16,000 through $24,999",
  "5" = "$25,000 through $34,999",
  "6" = "$35,000 through $49,999",
  "7" = "$50,000 through $74,999",
  "8" = "$75,000 through $99,999",
  "9" = "$100,000 through $199,999",
  "10" = "$200,000 and greater"
))

# Highest parental education
# Codes not listed below are reported as "Unexpected code"
parent_ed_group <- case_when(
  data$parent_education %in% 0:11 ~ "No high school diploma",
  data$parent_education == 12 ~ "High school graduate/GED",
  data$parent_education == 13 ~ "Some college",
  data$parent_education == 14 ~ "Associate degree",
  data$parent_education == 16 ~ "Bachelor's degree",
  data$parent_education == 18 ~ "Master's degree",
  data$parent_education == 20 ~ "Professional/doctoral degree",
  TRUE ~ "Unexpected code"
)
parent_ed_group <- factor(parent_ed_group, levels = c(
  "No high school diploma", "High school graduate/GED", "Some college",
  "Associate degree", "Bachelor's degree", "Master's degree",
  "Professional/doctoral degree", "Unexpected code"
))
parent_ed_rows <- n_pct(droplevels(parent_ed_group), "Highest parental education")

# Combine and save Table 1
table1 <- bind_rows(age_row, sex_rows, race_rows, income_rows, parent_ed_rows)
print(table1, row.names = FALSE)
write.csv(table1, file.path(results_dir, "table1_demographics.csv"), row.names = FALSE)
