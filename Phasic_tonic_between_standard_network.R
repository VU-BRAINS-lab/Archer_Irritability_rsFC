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
regions <- c(
  "rsfmri_c_ngd_ad_ngd_cgc",
  "rsfmri_c_ngd_ad_ngd_ca",  
  "rsfmri_c_ngd_ad_ngd_dt",  
  "rsfmri_c_ngd_ad_ngd_dla",  
  "rsfmri_c_ngd_ad_ngd_fo",  
  "rsfmri_c_ngd_ad_ngd_rspltp",  
  "rsfmri_c_ngd_ad_ngd_sa",  
  "rsfmri_c_ngd_ad_ngd_smh",  
  "rsfmri_c_ngd_ad_ngd_smm",  
  "rsfmri_c_ngd_ad_ngd_vta",  
  "rsfmri_c_ngd_ad_ngd_vs",  
  "rsfmri_c_ngd_cgc_ngd_dt",  
  "rsfmri_c_ngd_cgc_ngd_dla",  
  "rsfmri_c_ngd_cgc_ngd_fo",  
  "rsfmri_c_ngd_cgc_ngd_rspltp",  
  "rsfmri_c_ngd_cgc_ngd_sa",  
  "rsfmri_c_ngd_cgc_ngd_smh",  
  "rsfmri_c_ngd_cgc_ngd_smm",  
  "rsfmri_c_ngd_cgc_ngd_vta",  
  "rsfmri_c_ngd_cgc_ngd_vs",  
  "rsfmri_c_ngd_ca_ngd_cgc",  
  "rsfmri_c_ngd_ca_ngd_dt",  
  "rsfmri_c_ngd_ca_ngd_dla",  
  "rsfmri_c_ngd_ca_ngd_fo",  
  "rsfmri_c_ngd_ca_ngd_rspltp",  
  "rsfmri_c_ngd_ca_ngd_sa",  
  "rsfmri_c_ngd_ca_ngd_smh",  
  "rsfmri_c_ngd_ca_ngd_smm",  
  "rsfmri_c_ngd_ca_ngd_vta",  
  "rsfmri_c_ngd_ca_ngd_vs",  
  "rsfmri_c_ngd_dt_ngd_fo",  
  "rsfmri_c_ngd_dt_ngd_rspltp",  
  "rsfmri_c_ngd_dt_ngd_sa",  
  "rsfmri_c_ngd_dt_ngd_smh",  
  "rsfmri_c_ngd_dt_ngd_smm",  
  "rsfmri_c_ngd_dt_ngd_vta",  
  "rsfmri_c_ngd_dt_ngd_vs",  
  "rsfmri_c_ngd_dla_ngd_dt",  
  "rsfmri_c_ngd_dla_ngd_fo",  
  "rsfmri_c_ngd_dla_ngd_rspltp",  
  "rsfmri_c_ngd_dla_ngd_sa",  
  "rsfmri_c_ngd_dla_ngd_smh",  
  "rsfmri_c_ngd_dla_ngd_smm",  
  "rsfmri_c_ngd_dla_ngd_vta",  
  "rsfmri_c_ngd_dla_ngd_vs",  
  "rsfmri_c_ngd_fo_ngd_rspltp",  
  "rsfmri_c_ngd_fo_ngd_sa",  
  "rsfmri_c_ngd_fo_ngd_smh",  
  "rsfmri_c_ngd_fo_ngd_smm",  
  "rsfmri_c_ngd_fo_ngd_vta",  
  "rsfmri_c_ngd_fo_ngd_vs",  
  "rsfmri_c_ngd_rspltp_ngd_sa",  
  "rsfmri_c_ngd_rspltp_ngd_smh",  
  "rsfmri_c_ngd_rspltp_ngd_smm",  
  "rsfmri_c_ngd_rspltp_ngd_vta",  
  "rsfmri_c_ngd_rspltp_ngd_vs",  
  "rsfmri_c_ngd_sa_ngd_smh",  
  "rsfmri_c_ngd_sa_ngd_smm",  
  "rsfmri_c_ngd_sa_ngd_vta",  
  "rsfmri_c_ngd_sa_ngd_vs",  
  "rsfmri_c_ngd_smh_ngd_smm",  
  "rsfmri_c_ngd_smh_ngd_vta",  
  "rsfmri_c_ngd_smh_ngd_vs",  
  "rsfmri_c_ngd_smm_ngd_vta",  
  "rsfmri_c_ngd_smm_ngd_vs",  
  "rsfmri_c_ngd_vs_ngd_vta")

# Add _b to all region names
regions <- paste0(regions, "_b")

# Readable labels for the network names, matching the supplementary tables
network_names <- c(
  ad = "Auditory", cgc = "Cingulo-opercular", ca = "Cingulo-parietal",
  dt = "Default mode", dla = "Dorsal attention", fo = "Frontoparietal",
  rspltp = "Retrosplenial-temporal", sa = "Salience", smh = "Somatomotor-hand",
  smm = "Somatomotor-mouth", vta = "Ventral attention", vs = "Visual"
)
label_region <- function(region) {
  parts <- strsplit(sub("^rsfmri_c_ngd_(.*)_b$", "\\1", region), "_ngd_")[[1]]
  paste(unique(network_names[parts]), collapse = " \u2013 ")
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
  file.path(results_dir, "phasic_tonic_between_primary_results.csv"),
  row.names = FALSE
)

# Save R and package version information
writeLines(
  capture.output(sessionInfo()),
  file.path(results_dir, "phasic_tonic_between_primary_sessionInfo.txt")
)

# View results
options(max.print = 100000)
print(results)