library(lme4)
library(lmerTest)
library(parameters)

# Data folder
data_dir <- "/Users/kaczka1/Documents/Irr_rsfc/Latest analysis scripts"

# Folder for summary output files
results_dir <- file.path(data_dir, "results")
dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)

# Load the dataset (created by Data_prep_irr_rsfc.R)
abcd <- readRDS(file.path(data_dir, "Standard", "Irr_rsfc_standard.rds"))

# Variable types are set in Data_prep_irr_rsfc.R; stop if an older dataset is loaded
stopifnot(
  is.factor(abcd$rel_family_id_b),
  is.factor(abcd$mri_info_deviceserialnumber_b),
  is.factor(abcd$demo_comb_income_v2_b),
  is.factor(abcd$FEMALE_b),
  is.numeric(abcd$parent_education)
)

# List of brain regions
regions <- c("rsfmri_cor_ngd_au_scs_aalh",  
             "rsfmri_cor_ngd_au_scs_aarh",  
             "rsfmri_cor_ngd_au_scs_aglh",  
             "rsfmri_cor_ngd_au_scs_agrh",  
             "rsfmri_cor_ngd_au_scs_bs",  
             "rsfmri_cor_ngd_au_scs_cdelh",  
             "rsfmri_cor_ngd_au_scs_cderh",  
             "rsfmri_cor_ngd_au_scs_crcxlh",  
             "rsfmri_cor_ngd_au_scs_crcxrh",  
             "rsfmri_cor_ngd_au_scs_hplh",  
             "rsfmri_cor_ngd_au_scs_hprh",  
             "rsfmri_cor_ngd_au_scs_pllh",  
             "rsfmri_cor_ngd_au_scs_plrh",  
             "rsfmri_cor_ngd_au_scs_ptlh",  
             "rsfmri_cor_ngd_au_scs_ptrh",  
             "rsfmri_cor_ngd_au_scs_thplh",  
             "rsfmri_cor_ngd_au_scs_thprh",  
             "rsfmri_cor_ngd_au_scs_vtdclh",  
             "rsfmri_cor_ngd_au_scs_vtdcrh",  
             "rsfmri_cor_ngd_cerc_scs_aalh",  
             "rsfmri_cor_ngd_cerc_scs_aarh",  
             "rsfmri_cor_ngd_cerc_scs_aglh",  
             "rsfmri_cor_ngd_cerc_scs_agrh",  
             "rsfmri_cor_ngd_cerc_scs_bs",  
             "rsfmri_cor_ngd_cerc_scs_cdelh",  
             "rsfmri_cor_ngd_cerc_scs_cderh",  
             "rsfmri_cor_ngd_cerc_scs_crcxlh",  
             "rsfmri_cor_ngd_cerc_scs_crcxrh",  
             "rsfmri_cor_ngd_cerc_scs_hplh",  
             "rsfmri_cor_ngd_cerc_scs_hprh",  
             "rsfmri_cor_ngd_cerc_scs_pllh",  
             "rsfmri_cor_ngd_cerc_scs_plrh",  
             "rsfmri_cor_ngd_cerc_scs_ptlh",  
             "rsfmri_cor_ngd_cerc_scs_ptrh",  
             "rsfmri_cor_ngd_cerc_scs_thplh",  
             "rsfmri_cor_ngd_cerc_scs_thprh",  
             "rsfmri_cor_ngd_cerc_scs_vtdclh",  
             "rsfmri_cor_ngd_cerc_scs_vtdcrh",  
             "rsfmri_cor_ngd_copa_scs_aalh",  
             "rsfmri_cor_ngd_copa_scs_aarh",  
             "rsfmri_cor_ngd_copa_scs_aglh",  
             "rsfmri_cor_ngd_copa_scs_agrh",  
             "rsfmri_cor_ngd_copa_scs_bs",  
             "rsfmri_cor_ngd_copa_scs_cdelh",  
             "rsfmri_cor_ngd_copa_scs_cderh",  
             "rsfmri_cor_ngd_copa_scs_crcxlh",  
             "rsfmri_cor_ngd_copa_scs_crcxrh",  
             "rsfmri_cor_ngd_copa_scs_hplh",  
             "rsfmri_cor_ngd_copa_scs_hprh",  
             "rsfmri_cor_ngd_copa_scs_pllh",  
             "rsfmri_cor_ngd_copa_scs_plrh",  
             "rsfmri_cor_ngd_copa_scs_ptlh",  
             "rsfmri_cor_ngd_copa_scs_ptrh",  
             "rsfmri_cor_ngd_copa_scs_thplh",  
             "rsfmri_cor_ngd_copa_scs_thprh",  
             "rsfmri_cor_ngd_copa_scs_vtdclh",  
             "rsfmri_cor_ngd_copa_scs_vtdcrh",  
             "rsfmri_cor_ngd_df_scs_aalh",  
             "rsfmri_cor_ngd_df_scs_aarh",  
             "rsfmri_cor_ngd_df_scs_aglh",  
             "rsfmri_cor_ngd_df_scs_agrh",  
             "rsfmri_cor_ngd_df_scs_bs",  
             "rsfmri_cor_ngd_df_scs_cdelh",  
             "rsfmri_cor_ngd_df_scs_cderh",  
             "rsfmri_cor_ngd_df_scs_crcxlh",  
             "rsfmri_cor_ngd_df_scs_crcxrh",  
             "rsfmri_cor_ngd_df_scs_hplh",  
             "rsfmri_cor_ngd_df_scs_hprh",  
             "rsfmri_cor_ngd_df_scs_pllh",  
             "rsfmri_cor_ngd_df_scs_plrh",  
             "rsfmri_cor_ngd_df_scs_ptlh",  
             "rsfmri_cor_ngd_df_scs_ptrh",  
             "rsfmri_cor_ngd_df_scs_thplh",  
             "rsfmri_cor_ngd_df_scs_thprh",  
             "rsfmri_cor_ngd_df_scs_vtdclh",  
             "rsfmri_cor_ngd_df_scs_vtdcrh",  
             "rsfmri_cor_ngd_dsa_scs_aalh",  
             "rsfmri_cor_ngd_dsa_scs_aarh",  
             "rsfmri_cor_ngd_dsa_scs_aglh",  
             "rsfmri_cor_ngd_dsa_scs_agrh",  
             "rsfmri_cor_ngd_dsa_scs_bs",  
             "rsfmri_cor_ngd_dsa_scs_cdelh",  
             "rsfmri_cor_ngd_dsa_scs_cderh",  
             "rsfmri_cor_ngd_dsa_scs_crcxlh",  
             "rsfmri_cor_ngd_dsa_scs_crcxrh",  
             "rsfmri_cor_ngd_dsa_scs_hplh",  
             "rsfmri_cor_ngd_dsa_scs_hprh",  
             "rsfmri_cor_ngd_dsa_scs_pllh",  
             "rsfmri_cor_ngd_dsa_scs_plrh",  
             "rsfmri_cor_ngd_dsa_scs_ptlh",  
             "rsfmri_cor_ngd_dsa_scs_ptrh",  
             "rsfmri_cor_ngd_dsa_scs_thplh",  
             "rsfmri_cor_ngd_dsa_scs_thprh",  
             "rsfmri_cor_ngd_dsa_scs_vtdclh",  
             "rsfmri_cor_ngd_dsa_scs_vtdcrh",  
             "rsfmri_cor_ngd_fopa_scs_aalh",  
             "rsfmri_cor_ngd_fopa_scs_aarh",  
             "rsfmri_cor_ngd_fopa_scs_aglh",  
             "rsfmri_cor_ngd_fopa_scs_agrh",  
             "rsfmri_cor_ngd_fopa_scs_bs",  
             "rsfmri_cor_ngd_fopa_scs_cdelh",  
             "rsfmri_cor_ngd_fopa_scs_cderh",  
             "rsfmri_cor_ngd_fopa_scs_crcxlh",  
             "rsfmri_cor_ngd_fopa_scs_crcxrh",  
             "rsfmri_cor_ngd_fopa_scs_hplh",  
             "rsfmri_cor_ngd_fopa_scs_hprh",  
             "rsfmri_cor_ngd_fopa_scs_pllh",  
             "rsfmri_cor_ngd_fopa_scs_plrh",  
             "rsfmri_cor_ngd_fopa_scs_ptlh",  
             "rsfmri_cor_ngd_fopa_scs_ptrh",  
             "rsfmri_cor_ngd_fopa_scs_thplh",  
             "rsfmri_cor_ngd_fopa_scs_thprh",  
             "rsfmri_cor_ngd_fopa_scs_vtdclh",  
             "rsfmri_cor_ngd_fopa_scs_vtdcrh",  
             "rsfmri_cor_ngd_rst_scs_aalh",  
             "rsfmri_cor_ngd_rst_scs_aarh",  
             "rsfmri_cor_ngd_rst_scs_aglh",  
             "rsfmri_cor_ngd_rst_scs_agrh",  
             "rsfmri_cor_ngd_rst_scs_bs",  
             "rsfmri_cor_ngd_rst_scs_cdelh",  
             "rsfmri_cor_ngd_rst_scs_cderh",  
             "rsfmri_cor_ngd_rst_scs_crcxlh",  
             "rsfmri_cor_ngd_rst_scs_crcxrh",  
             "rsfmri_cor_ngd_rst_scs_hplh",  
             "rsfmri_cor_ngd_rst_scs_hprh",  
             "rsfmri_cor_ngd_rst_scs_pllh",  
             "rsfmri_cor_ngd_rst_scs_plrh",  
             "rsfmri_cor_ngd_rst_scs_ptlh",  
             "rsfmri_cor_ngd_rst_scs_ptrh",  
             "rsfmri_cor_ngd_rst_scs_thplh",  
             "rsfmri_cor_ngd_rst_scs_thprh",  
             "rsfmri_cor_ngd_rst_scs_vtdclh",  
             "rsfmri_cor_ngd_rst_scs_vtdcrh",
             "rsfmri_cor_ngd_sa_scs_aalh",
             "rsfmri_cor_ngd_sa_scs_aarh",
             "rsfmri_cor_ngd_sa_scs_aglh",
             "rsfmri_cor_ngd_sa_scs_agrh",
             "rsfmri_cor_ngd_sa_scs_bs",
             "rsfmri_cor_ngd_sa_scs_cdelh",
             "rsfmri_cor_ngd_sa_scs_cderh",
             "rsfmri_cor_ngd_sa_scs_crcxlh",
             "rsfmri_cor_ngd_sa_scs_crcxrh",
             "rsfmri_cor_ngd_sa_scs_hplh",
             "rsfmri_cor_ngd_sa_scs_hprh",
             "rsfmri_cor_ngd_sa_scs_pllh",
             "rsfmri_cor_ngd_sa_scs_plrh",
             "rsfmri_cor_ngd_sa_scs_ptlh",
             "rsfmri_cor_ngd_sa_scs_ptrh",
             "rsfmri_cor_ngd_sa_scs_thplh",
             "rsfmri_cor_ngd_sa_scs_thprh",
             "rsfmri_cor_ngd_sa_scs_vtdclh",
             "rsfmri_cor_ngd_sa_scs_vtdcrh",
             "rsfmri_cor_ngd_smh_scs_aalh",
             "rsfmri_cor_ngd_smh_scs_aarh",
             "rsfmri_cor_ngd_smh_scs_aglh",
             "rsfmri_cor_ngd_smh_scs_agrh",
             "rsfmri_cor_ngd_smh_scs_bs",
             "rsfmri_cor_ngd_smh_scs_cdelh",
             "rsfmri_cor_ngd_smh_scs_cderh",
             "rsfmri_cor_ngd_smh_scs_crcxlh",
             "rsfmri_cor_ngd_smh_scs_crcxrh",
             "rsfmri_cor_ngd_smh_scs_hplh",
             "rsfmri_cor_ngd_smh_scs_hprh",
             "rsfmri_cor_ngd_smh_scs_pllh",
             "rsfmri_cor_ngd_smh_scs_plrh",
             "rsfmri_cor_ngd_smh_scs_ptlh",
             "rsfmri_cor_ngd_smh_scs_ptrh",
             "rsfmri_cor_ngd_smh_scs_thplh",
             "rsfmri_cor_ngd_smh_scs_thprh",
             "rsfmri_cor_ngd_smh_scs_vtdclh",
             "rsfmri_cor_ngd_smh_scs_vtdcrh",
             "rsfmri_cor_ngd_smm_scs_aalh",
             "rsfmri_cor_ngd_smm_scs_aarh",
             "rsfmri_cor_ngd_smm_scs_aglh",
             "rsfmri_cor_ngd_smm_scs_agrh",
             "rsfmri_cor_ngd_smm_scs_bs",
             "rsfmri_cor_ngd_smm_scs_cdelh",
             "rsfmri_cor_ngd_smm_scs_cderh",
             "rsfmri_cor_ngd_smm_scs_crcxlh",
             "rsfmri_cor_ngd_smm_scs_crcxrh",
             "rsfmri_cor_ngd_smm_scs_hplh",
             "rsfmri_cor_ngd_smm_scs_hprh",
             "rsfmri_cor_ngd_smm_scs_pllh",
             "rsfmri_cor_ngd_smm_scs_plrh",
             "rsfmri_cor_ngd_smm_scs_ptlh",
             "rsfmri_cor_ngd_smm_scs_ptrh",
             "rsfmri_cor_ngd_smm_scs_thplh",
             "rsfmri_cor_ngd_smm_scs_thprh",
             "rsfmri_cor_ngd_smm_scs_vtdclh",
             "rsfmri_cor_ngd_smm_scs_vtdcrh",
             "rsfmri_cor_ngd_vta_scs_aalh",
             "rsfmri_cor_ngd_vta_scs_aarh",
             "rsfmri_cor_ngd_vta_scs_aglh",
             "rsfmri_cor_ngd_vta_scs_agrh",
             "rsfmri_cor_ngd_vta_scs_bs",
             "rsfmri_cor_ngd_vta_scs_cdelh",
             "rsfmri_cor_ngd_vta_scs_cderh",
             "rsfmri_cor_ngd_vta_scs_crcxlh",
             "rsfmri_cor_ngd_vta_scs_crcxrh",
             "rsfmri_cor_ngd_vta_scs_hplh",
             "rsfmri_cor_ngd_vta_scs_hprh",
             "rsfmri_cor_ngd_vta_scs_pllh",
             "rsfmri_cor_ngd_vta_scs_plrh",
             "rsfmri_cor_ngd_vta_scs_ptlh",
             "rsfmri_cor_ngd_vta_scs_ptrh",
             "rsfmri_cor_ngd_vta_scs_thplh",
             "rsfmri_cor_ngd_vta_scs_thprh",
             "rsfmri_cor_ngd_vta_scs_vtdclh",
             "rsfmri_cor_ngd_vta_scs_vtdcrh",
             "rsfmri_cor_ngd_vs_scs_aalh",
             "rsfmri_cor_ngd_vs_scs_aarh",
             "rsfmri_cor_ngd_vs_scs_aglh",
             "rsfmri_cor_ngd_vs_scs_agrh",
             "rsfmri_cor_ngd_vs_scs_bs",
             "rsfmri_cor_ngd_vs_scs_cdelh",
             "rsfmri_cor_ngd_vs_scs_cderh",
             "rsfmri_cor_ngd_vs_scs_crcxlh",
             "rsfmri_cor_ngd_vs_scs_crcxrh",
             "rsfmri_cor_ngd_vs_scs_hplh",
             "rsfmri_cor_ngd_vs_scs_hprh",
             "rsfmri_cor_ngd_vs_scs_pllh",
             "rsfmri_cor_ngd_vs_scs_plrh",
             "rsfmri_cor_ngd_vs_scs_ptlh",
             "rsfmri_cor_ngd_vs_scs_ptrh",
             "rsfmri_cor_ngd_vs_scs_thplh",
             "rsfmri_cor_ngd_vs_scs_thprh",
             "rsfmri_cor_ngd_vs_scs_vtdclh",
             "rsfmri_cor_ngd_vs_scs_vtdcrh"
)

# Add _b to all region names
regions <- paste0(regions, "_b")

# Readable labels for network and subcortical region names, matching the supplementary tables
network_names <- c(
  au = "Auditory", cerc = "Cingulo-opercular", copa = "Cingulo-parietal",
  df = "Default mode", dsa = "Dorsal attention", fopa = "Frontoparietal",
  rst = "Retrosplenial-temporal", sa = "Salience", smh = "Somatomotor-hand",
  smm = "Somatomotor-mouth", vta = "Ventral attention", vs = "Visual"
)
subcortical_names <- c(
  aalh = "Left accumbens", aarh = "Right accumbens",
  aglh = "Left amygdala", agrh = "Right amygdala",
  bs = "Brainstem",
  cdelh = "Left caudate", cderh = "Right caudate",
  crcxlh = "Left cerebellar cortex", crcxrh = "Right cerebellar cortex",
  hplh = "Left hippocampus", hprh = "Right hippocampus",
  pllh = "Left pallidum", plrh = "Right pallidum",
  ptlh = "Left putamen", ptrh = "Right putamen",
  thplh = "Left thalamus", thprh = "Right thalamus",
  vtdclh = "Left ventral diencephalon", vtdcrh = "Right ventral diencephalon"
)
label_region <- function(region) {
  parts <- strsplit(sub("^rsfmri_cor_ngd_(.*)_b$", "\\1", region), "_scs_")[[1]]
  paste(network_names[parts[1]], subcortical_names[parts[2]], sep = " \u2013 ")
}

# Predictors of interest
predictors <- c("phasic_b", "tonic_b")

# Store results
# fdr_pvalue is added after all models have been run
results <- data.frame(
  region = character(),
  term = character(),
  b = numeric(),
  CI_low = numeric(),
  CI_high = numeric(),
  beta = numeric(),
  t_value = numeric(),
  p_value = numeric(),
  n_obs = integer(),
  singular = logical(),
  warning = character(),
  model_status = character(),
  stringsAsFactors = FALSE
)

# Loop through each region
for (region in regions) {
  
  # Store warnings generated during this model
  warning_messages <- character()
  
  tryCatch({
    
    # Fit model and capture warnings without stopping the loop
    lmer_result <- withCallingHandlers(
      
      lmer(
        as.formula(
          paste(
            region,
            "~ phasic_b +
             tonic_b +
             interview_age_b +
             FEMALE_b +
             demo_comb_income_v2_b +
             parent_education +
             mri_info_deviceserialnumber_b +
             (1|rel_family_id_b)"
          )
        ),
        data = abcd,
        control = lmerControl(
          optimizer = "bobyqa",
          optCtrl = list(maxfun = 100000)
        )
      ),
      
      warning = function(w) {
        
        warning_messages <<- c(
          warning_messages,
          conditionMessage(w)
        )
        
        invokeRestart("muffleWarning")
      }
    )
    
    # Model diagnostics
    n_obs <- nobs(lmer_result)
    
    singular_fit <- isSingular(
      lmer_result,
      tol = 1e-4
    )
    
    # Extract coefficient table
    coefs <- coef(summary(lmer_result))
    
    # Standardized coefficients
    std_mod <- parameters::standardize_parameters(
      lmer_result,
      method = "basic"
    )
    
    # Combine warnings generated by this model
    warning_text <- if (length(warning_messages) > 0) {
      paste(
        unique(warning_messages),
        collapse = " | "
      )
    } else {
      NA_character_
    }
    
    # Loop through both predictors of interest
    for (pred in predictors) {
      
      if (pred %in% rownames(coefs)) {
        
        # Unstandardized coefficient
        b <- coefs[
          pred,
          "Estimate"
        ]
        
        # t statistic
        t_val <- coefs[
          pred,
          "t value"
        ]
        
        # p value
        p_val <- coefs[
          pred,
          "Pr(>|t|)"
        ]
        
        # Standardized coefficient
        beta_values <- std_mod[
          std_mod$Parameter == pred,
          "Std_Coefficient"
        ]
        
        # Protect against missing standardized coefficient
        if (length(beta_values) == 1) {
          beta <- beta_values
        } else {
          beta <- NA_real_
        }
        
        # 95% Wald confidence interval for unstandardized b
        ci <- suppressMessages(
          confint(
            lmer_result,
            parm = pred,
            method = "Wald"
          )
        )
        
        CI_low <- ci[1]
        CI_high <- ci[2]
        
        # Store successful result
        results <- rbind(
          results,
          data.frame(
            region = region,
            term = pred,
            b = b,
            CI_low = CI_low,
            CI_high = CI_high,
            beta = beta,
            t_value = t_val,
            p_value = p_val,
            n_obs = n_obs,
            singular = singular_fit,
            warning = warning_text,
            model_status = "OK",
            stringsAsFactors = FALSE
          )
        )
        
      } else {
        
        # Predictor was not available in fitted model
        results <- rbind(
          results,
          data.frame(
            region = region,
            term = pred,
            b = NA_real_,
            CI_low = NA_real_,
            CI_high = NA_real_,
            beta = NA_real_,
            t_value = NA_real_,
            p_value = NA_real_,
            n_obs = n_obs,
            singular = singular_fit,
            warning = warning_text,
            model_status = "term_missing",
            stringsAsFactors = FALSE
          )
        )
      }
    }
    
  }, error = function(e) {
    
    # Combine any warnings generated before the error
    warning_text <- if (length(warning_messages) > 0) {
      paste(
        unique(warning_messages),
        collapse = " | "
      )
    } else {
      NA_character_
    }
    
    # If the model fails, create an NA row for BOTH predictors
    # and continue to the next region
    for (pred in predictors) {
      
      results <<- rbind(
        results,
        data.frame(
          region = region,
          term = pred,
          b = NA_real_,
          CI_low = NA_real_,
          CI_high = NA_real_,
          beta = NA_real_,
          t_value = NA_real_,
          p_value = NA_real_,
          n_obs = NA_integer_,
          singular = NA,
          warning = warning_text,
          model_status = paste0(
            "error: ",
            conditionMessage(e)
          ),
          stringsAsFactors = FALSE
        )
      )
    }
    
    message(
      "Model failed for ",
      region,
      ": ",
      conditionMessage(e)
    )
  })
}

# Add readable network labels next to the ABCD variable names
results$network <- vapply(results$region, label_region, character(1), USE.NAMES = FALSE)
results <- results[, c("region", "network", setdiff(names(results), c("region", "network")))]

# Apply FDR correction across all phasic and tonic tests
results$fdr_pvalue <- p.adjust(
  results$p_value,
  method = "fdr"
)

# Save results
write.csv(
  results,
  file.path(results_dir, "phasic_tonic_subcortical_primary_results.csv"),
  row.names = FALSE
)

# Save R and package version information
writeLines(
  capture.output(sessionInfo()),
  file.path(results_dir, "phasic_tonic_subcortical_primary_sessionInfo.txt")
)

# View results
options(max.print = 100000)
print(results)