# Data preparation: irritability and resting-state functional connectivity
# ABCD Study Release 5.1, baseline visit

# Load libraries
library(dplyr)
library(readr)

# Data folder
data_dir <- "/Users/kaczka1/Documents/Irr_rsfc/Latest analysis scripts"

# Folder for summary output files 
results_dir <- file.path(data_dir, "results")
dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)

# Read in ABCD dataset
abcd <- readRDS(file.path(data_dir, "ABCD_5.1.rds"))

# Read in additional rsfmri quality variables
rsfmri_qc <- read_csv(file.path(data_dir, "mri_y_qc_motion.csv"))

# Keep baseline qc variables
baseline_qc <- rsfmri_qc %>%
  filter(eventname == "baseline_year_1_arm_1") %>%
  select(src_subject_id, rsfmri_meanmotion, rsfmri_ntpoints) %>%
  distinct(src_subject_id, .keep_all = TRUE) %>%
  rename_with(~ paste0(.x, "_b"), .cols = c("rsfmri_meanmotion", "rsfmri_ntpoints"))

# Merge
abcd <- abcd %>%
  left_join(baseline_qc, by = "src_subject_id", relationship = "one-to-one")

# Define variables of interest
demographics <- c(
  "src_subject_id",
  "interview_age_b",       # age in months
  "FEMALE_b",              # 0 = male, 1 = female
  "race_ethnicity",        # 1 = White, 2 = Black, 3 = Hispanic, 4 = Asian, 5 = Other
  "demo_comb_income_v2_b", # household income, 1-10
  "parent_education"       # highest parental education
)
adjustments <- c(
  "rel_family_id_b",
  "mri_info_deviceserialnumber_b",
  "brought_medications_b"
)
irritability <- c(
  "cbcl_q03_p_b", # argues a lot
  "cbcl_q68_p_b", # screams a lot
  "cbcl_q86_p_b", # stubborn, sullen, or irritable
  "cbcl_q87_p_b", # sudden changes in mood or feelings
  "cbcl_q88_p_b", # sulks a lot
  "cbcl_q95_p_b"  # temper tantrums or hot temper
)
quality <- c(
  "excluded_missing",         # structural exclusions and missing demographics
  "imgincl_rsfmri_include_b", # rsfmri specific exclusions (but doesn't account for motion)
  "rsfmri_meanmotion_b",      # mean framewise displacement (mm)
  "rsfmri_ntpoints_b"         # number of usable frames
)
rsfmri <- grep("^rsfmri_(c|cor)_ngd_.*(_b)$", names(abcd), value = TRUE)

# Variable names
vars <- unique(c(demographics, adjustments, irritability, quality, rsfmri))

# Data for variables of interest
data <- abcd %>% select(all_of(vars))

# Generate total sum scores for irritability, phasic, and tonic at baseline only
data$irritability_b <- data$cbcl_q03_p_b + data$cbcl_q68_p_b + data$cbcl_q86_p_b +
  data$cbcl_q87_p_b + data$cbcl_q88_p_b + data$cbcl_q95_p_b
data$phasic_b <- data$cbcl_q03_p_b + data$cbcl_q68_p_b + data$cbcl_q95_p_b
data$tonic_b <- data$cbcl_q86_p_b + data$cbcl_q87_p_b + data$cbcl_q88_p_b
data <- data %>%
  relocate(irritability_b, phasic_b, tonic_b, .after = cbcl_q95_p_b)

# Medication variable: any medication in the past two weeks
# 1 = no meds, 0 = meds
# ABCD 5.1 brought_medications coding:
#   3 = took no medications; 0 = yes, brought; 1 = yes, did not bring;
#   4 = yes, unable to verify within 30 days; 2 = refused
data <- data %>%
  mutate(
    meds_binary = case_when(
      brought_medications_b == 3 ~ 1L,
      brought_medications_b %in% c(0, 1, 4) ~ 0L,
      TRUE ~ NA_integer_
    )
  ) %>%
  relocate(meds_binary, .after = brought_medications_b)

# Sample selection, with the number of participants remaining at each step
n_flow <- c("Baseline ABCD participants" = nrow(data))

# Remove subjects missing any variable of interest
data_complete <- data %>%
  filter(if_all(all_of(vars), ~ !is.na(.)))
n_flow["Complete data on all variables"] <- nrow(data_complete)

# Standard rsfc dataset (<= 0.20 mm FD)
step1 <- data_complete %>% filter(excluded_missing == 1)
n_flow["Meets structural and demographic inclusion"] <- nrow(step1)

step2 <- step1 %>% filter(imgincl_rsfmri_include_b == 1)
n_flow["Passes ABCD rsfMRI quality control"] <- nrow(step2)

step3 <- step2 %>% filter(rsfmri_ntpoints_b >= 375)
n_flow["At least 375 usable frames"] <- nrow(step3)

data_rsfc_standard <- step3 %>% filter(rsfmri_meanmotion_b <= 0.20)
n_flow["Mean framewise displacement <= 0.20 mm"] <- nrow(data_rsfc_standard)

sample_flow <- data.frame(
  step = names(n_flow),
  n_remaining = as.vector(n_flow),
  n_excluded = c(NA, -diff(as.vector(n_flow)))
)
print(sample_flow)
write.csv(sample_flow, file.path(results_dir, "sample_flow.csv"), row.names = FALSE)

# Data checks: stop if any value falls outside its expected codes
with(data_rsfc_standard, stopifnot(
  "Duplicate subject IDs" = !anyDuplicated(src_subject_id),
  "Sex not coded 0/1" = all(FEMALE_b %in% 0:1),
  "Race/ethnicity outside 1-5" = all(race_ethnicity %in% 1:5),
  "Income outside 1-10" = all(demo_comb_income_v2_b %in% 1:10),
  "Parent education outside 0-20" = all(parent_education %in% 0:20),
  "Medication code outside 0-4" = all(brought_medications_b %in% 0:4)
))
stopifnot(
  "CBCL item outside 0-2" =
    all(unlist(data_rsfc_standard[irritability]) %in% 0:2)
)

# Medication codes in the analytic sample (code 2 = refused, set to NA)
table(data_rsfc_standard$brought_medications_b, useNA = "ifany")

# Set variable types used in the analysis scripts
data_rsfc_standard <- data_rsfc_standard %>%
  mutate(
    src_subject_id = factor(src_subject_id),
    rel_family_id_b = factor(rel_family_id_b),
    mri_info_deviceserialnumber_b = factor(mri_info_deviceserialnumber_b),
    demo_comb_income_v2_b = factor(demo_comb_income_v2_b),
    FEMALE_b = factor(FEMALE_b),
    parent_education = as.numeric(as.character(parent_education))
  ) %>%
  droplevels()

# Save to the location read by the analysis scripts
saveRDS(data_rsfc_standard, file.path(data_dir, "Standard", "Irr_rsfc_standard.rds"))
