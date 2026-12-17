
library(dplyr)
library(colorspace)
setwd("/u/project/xyang123/rainyliu/T1D_EMR_Meta/")

num_level <- 1
level <- c("ATC_class", "ATC_drug")[num_level]
level_drug_name <- c("Drug_class_name", "Drug_name")[num_level]

drug_classification <- c("T2D", "antihypertensive", "lipid_modifying")[3]
drug_reference <- read.csv(file = paste0("../T1D_EMR_fuzzy_search/", drug_classification, "/", drug_classification, "_drugs.csv"))

### Plot difference between two time points
OFV1 <- read.csv(paste0("../T1D_EMR_OneFlorida_V1/intermediate_data/paired_LMM_covariates_stringent_timeadjusted/", 
                        drug_classification, "_30day.period_365day.range_1measure_results_", level, ".csv"))
OFV1$Cohort <- "OF"
OFV1$Class <- "OF"

UCLA <- read.csv(paste0("../T1D_EMR_UCLA/intermediate_data/paired_LMM_covariates_stringent_timeadjusted/", 
                        drug_classification, "_30day.period_365day.range_1measure_results_", level, ".csv"))
UCLA$Cohort <- "UCLA"
UCLA$Class <- "UCLA"

if(drug_classification != "T2D"){
  UCSD <- read.csv(paste0("../T1D_EMR_UCSD/intermediate_data/paired_LMM_covariates_stringent_timeadjusted/", 
                          drug_classification, "_30day.period_365day.range_1measure_results_", level, ".csv"))
  UCSD$Cohort <- "UCSD"
  UCSD$Class <- "UCSD"
  
  combined <- rbind(OFV1, rbind(UCLA, UCSD))
  colnames(combined)[1] <- "level"
  colnames(combined)[2] <- "level_drug_name"
  
  meta_results <- combined %>%
    select(
      level, level_drug_name, Cohort, num_on_drug, p_value, estimate
    ) %>%
    mutate(
      z_score = qnorm(p_value) # One-sided p-value -> signed Z-score
    ) %>%
    group_by(level, level_drug_name) %>%
    summarise(
      # OFV1
      OF_estimate = ifelse(any(Cohort == "OF"), estimate[Cohort == "OF"][1], NA_real_),
      OF_num_on_drug = ifelse(any(Cohort == "OF"), num_on_drug[Cohort == "OF"][1], NA_real_),
      OF_p_value = ifelse(any(Cohort == "OF"), p_value[Cohort == "OF"][1], NA_real_),
      
      # UCLA
      UCLA_estimate = ifelse(any(Cohort == "UCLA"), estimate[Cohort == "UCLA"][1], NA_real_),
      UCLA_num_on_drug = ifelse(any(Cohort == "UCLA"), num_on_drug[Cohort == "UCLA"][1], NA_real_),
      UCLA_p_value = ifelse(any(Cohort == "UCLA"), p_value[Cohort == "UCLA"][1], NA_real_),
      
      # UCSD
      UCSD_estimate = ifelse(any(Cohort == "UCSD"), estimate[Cohort == "UCSD"][1], NA_real_),
      UCSD_num_on_drug = ifelse(any(Cohort == "UCSD"), num_on_drug[Cohort == "UCSD"][1], NA_real_),
      UCSD_p_value = ifelse(any(Cohort == "UCSD"), p_value[Cohort == "UCSD"][1], NA_real_),
      
      meta_p_value = {
        valid <- !is.na(p_value) & !is.na(num_on_drug) & !is.na(z_score)
        n_studies <- sum(valid)
        
        z <- z_score[valid]
        w <- sqrt(num_on_drug[valid])
        meta_z <- sum(w * z) / sqrt(sum(w^2)) # Sample-size-weighted Stouffer Z
        pnorm(meta_z) # Convert back to lower-tail one-sided p-value
      },
      .groups = "drop"
    ) %>%
    mutate(meta_fdr = p.adjust(meta_p_value, method = "bonferroni")) %>%
    arrange(meta_p_value)
  
} else {
  combined <- rbind(OFV1, UCLA)
  colnames(combined)[1] <- "level"
  colnames(combined)[2] <- "level_drug_name"
  
  meta_results <- combined %>%
    select(
      level, level_drug_name, Cohort, num_on_drug, p_value, estimate
    ) %>%
    mutate(
      z_score = qnorm(p_value) # One-sided p-value -> signed Z-score
    ) %>%
    group_by(level, level_drug_name) %>%
    summarise(
      # OFV1
      OF_estimate = ifelse(any(Cohort == "OF"), estimate[Cohort == "OF"][1], NA_real_),
      OF_num_on_drug = ifelse(any(Cohort == "OF"), num_on_drug[Cohort == "OF"][1], NA_real_),
      OF_p_value = ifelse(any(Cohort == "OF"), p_value[Cohort == "OF"][1], NA_real_),
      
      # UCLA
      UCLA_estimate = ifelse(any(Cohort == "UCLA"), estimate[Cohort == "UCLA"][1], NA_real_),
      UCLA_num_on_drug = ifelse(any(Cohort == "UCLA"), num_on_drug[Cohort == "UCLA"][1], NA_real_),
      UCLA_p_value = ifelse(any(Cohort == "UCLA"), p_value[Cohort == "UCLA"][1], NA_real_),

      meta_p_value = {
        valid <- !is.na(p_value) & !is.na(num_on_drug) & !is.na(z_score)
        n_studies <- sum(valid)
        
        z <- z_score[valid]
        w <- sqrt(num_on_drug[valid])
        meta_z <- sum(w * z) / sqrt(sum(w^2)) # Sample-size-weighted Stouffer Z
        pnorm(meta_z) # Convert back to lower-tail one-sided p-value
      },
      .groups = "drop"
    ) %>%
    mutate(meta_fdr = p.adjust(meta_p_value, method = "bonferroni")) %>%
    arrange(meta_p_value)
}

colnames(meta_results)[1] <- level
colnames(meta_results)[2] <- level_drug_name

write.csv(meta_results, paste0("./data_meta_p/paired_LMM_covariates_stringent_timeadjusted/", drug_classification,
                               "_30day.period_365day.range_1measure_results_", level, "_metap.csv"), row.names = FALSE)

          