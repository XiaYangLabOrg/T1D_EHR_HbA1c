
library(dplyr)
setwd("/u/project/xyang123/rainyliu/T1D_EMR_OneFlorida_V1/")

library(survival)
library(survminer)
library(grid)
library(ggplot2)
setwd("/u/project/xyang123/rainyliu/T1D_EMR_Meta/")

drug_classification <- c("T2D", "antihypertensive", "lipid_modifying")[1]
drug_selection <- 2
drug_reference <- read.csv(file = paste0("../T1D_EMR_fuzzy_search/", drug_classification, "/", drug_classification, "_drugs.csv"))
if(drug_classification == "T2D"){
  drug <- c("A10BJ05", "A10BK03", "A10BA02", "A10BH01", "A10BG03", "A10BB12")[drug_selection]
}
drug_name <- drug_reference[drug_reference$ATC_code == drug, "Drug_name", drop = TRUE][1]


summary <- data.frame(group = character(0), patient_id = character(0), time = numeric(0), status = numeric(0))
for(i in c(1)){
  cohort <- c("OneFlorida_V1", "UCLA", "UCSD")[i]
  cohort_name <- c("OF", "UCLA", "UCSD")[i]
  
  patients_only_insulin <- c()
  patients_drug_0_2 <- c()
  patients_drug_2_5 <- c()
  
  print(paste(cohort, drug_classification))
  DKA_diag_min <- read.csv(paste0("../T1D_EMR_", cohort, "/intermediate_data/processed_data_stringent/T1D_diagnosis_DKA_1st.csv"))
  T1D_diag_min <- read.csv(paste0("../T1D_EMR_", cohort, "/intermediate_data/processed_data_stringent/T1D_diagnosis_T1D_1st_halfyear_record.csv"))
  # T1D_diag_min <- read.csv(paste0("../T1D_EMR_", cohort, "/intermediate_data/processed_data_stringent/T1D_diagnosis_T1D_1st.csv"))
  
  drug_time_drug <- read.csv(paste0("../T1D_EMR_", cohort, "/intermediate_data/graph_additional_stringent/", drug_classification,
                                    "_30day.period_drug_time_ATC_drug.csv"))
  drug_time_drug <- subset(drug_time_drug, ATC_drug == drug)
  # drug_time_drug <- subset(drug_time_drug, grepl("^A10BK", ATC_drug))
  DKA_diag_min_drug <- subset(DKA_diag_min, patient_id %in% drug_time_drug$patient_id)
  T1D_diag_min_drug <- subset(T1D_diag_min, patient_id %in% drug_time_drug$patient_id)
  
  if(nrow(T1D_diag_min_drug) > 0){
    summary_drug <- data.frame(group = cohort_name, patient_id = unique(T1D_diag_min_drug$patient_id), time = NA, status = NA)
    for(patient in unique(T1D_diag_min_drug$patient_id)){
      start_date <- min(drug_time_drug[drug_time_drug$patient_id == patient, "start_date"], na.rm = TRUE)
      diag_date <- min(T1D_diag_min_drug[T1D_diag_min_drug$patient_id == patient, "diagnosis_date"], na.rm = TRUE)
      ## starting drug 0-2 years
      if(!is.infinite(diag_date) & start_date >= diag_date & start_date < diag_date + 365*2){
        if(!patient %in% DKA_diag_min_drug$patient_id){
          summary_drug[summary_drug$patient_id == patient, "group"] <- 
            paste0(summary_drug[summary_drug$patient_id == patient, "group"], " drug start +0-2 yrs")
          summary_drug[summary_drug$patient_id == patient, "time"] <- 5
          summary_drug[summary_drug$patient_id == patient, "status"] <- 0
          patients_drug_0_2 <- c(patients_drug_0_2, patient)
        } else {
          DKA_date <- min(DKA_diag_min_drug[DKA_diag_min_drug$patient_id == patient, "diagnosis_date"], na.rm = TRUE)
          if(DKA_date > diag_date + 365*5){
            summary_drug[summary_drug$patient_id == patient, "group"] <- 
              paste0(summary_drug[summary_drug$patient_id == patient, "group"], " drug start +0-2 yrs")
            summary_drug[summary_drug$patient_id == patient, "time"] <- 5
            summary_drug[summary_drug$patient_id == patient, "status"] <- 0
            patients_drug_0_2 <- c(patients_drug_0_2, patient)
          } else if(DKA_date > diag_date & DKA_date < diag_date + 365*5) {
            summary_drug[summary_drug$patient_id == patient, "group"] <- 
              paste0(summary_drug[summary_drug$patient_id == patient, "group"], " drug start +0-2 yrs")
            summary_drug[summary_drug$patient_id == patient, "time"] <- (DKA_date - diag_date)/(365)
            summary_drug[summary_drug$patient_id == patient, "status"] <- 1
            patients_drug_0_2 <- c(patients_drug_0_2, patient)
          }
        }
        ## starting drug 2-5 years
      } else if(!is.infinite(diag_date) & start_date >= diag_date + 365*2 & start_date < diag_date + 365*5){
        if(!patient %in% DKA_diag_min_drug$patient_id){
          summary_drug[summary_drug$patient_id == patient, "group"] <- 
            paste0(summary_drug[summary_drug$patient_id == patient, "group"], " drug start +2-5 yrs")
          summary_drug[summary_drug$patient_id == patient, "time"] <- 5
          summary_drug[summary_drug$patient_id == patient, "status"] <- 0
          patients_drug_2_5 <- c(patients_drug_2_5, patient)
        } else {
          DKA_date <- min(DKA_diag_min_drug[DKA_diag_min_drug$patient_id == patient, "diagnosis_date"], na.rm = TRUE)
          if(DKA_date > diag_date + 365*5){
            summary_drug[summary_drug$patient_id == patient, "group"] <- 
              paste0(summary_drug[summary_drug$patient_id == patient, "group"], " drug start +2-5 yrs")
            summary_drug[summary_drug$patient_id == patient, "time"] <- 5
            summary_drug[summary_drug$patient_id == patient, "status"] <- 0
            patients_drug_2_5 <- c(patients_drug_2_5, patient)
          } else if(DKA_date > diag_date & DKA_date < diag_date + 365*5) {
            summary_drug[summary_drug$patient_id == patient, "group"] <- 
              paste0(summary_drug[summary_drug$patient_id == patient, "group"], " drug start +2-5 yrs")
            summary_drug[summary_drug$patient_id == patient, "time"] <- (DKA_date - diag_date)/(365)
            summary_drug[summary_drug$patient_id == patient, "status"] <- 1
            patients_drug_2_5 <- c(patients_drug_2_5, patient)
          }
        }
      }
    }
    summary <- rbind(summary, summary_drug)
    rm(summary_drug)
  }
  
  print(paste(cohort, "insulin"))
  drug_time_insulin <- read.csv(paste0("../T1D_EMR_", cohort, 
                                       "/intermediate_data/graph_additional_stringent/insulin_xT2D_30day.period_drug_time_ATC_drug.csv"))
  DKA_diag_min_insulin <- subset(DKA_diag_min, patient_id %in% drug_time_insulin$patient_id)
  T1D_diag_min_insulin <- subset(T1D_diag_min, patient_id %in% drug_time_insulin$patient_id)
  
  if (nrow(T1D_diag_min_insulin) > 0) {
    summary_drug <- data.frame(
      group = paste0(cohort_name, " only insulin"),
      patient_id = unique(T1D_diag_min_insulin$patient_id),
      time = NA,
      status = NA
    )
    for (patient in unique(T1D_diag_min_insulin$patient_id)) {
      start_date <- min(drug_time_insulin[drug_time_insulin$patient_id == patient,"start_date"], na.rm = TRUE)
      diag_date <- min(T1D_diag_min_insulin[T1D_diag_min_insulin$patient_id == patient,"diagnosis_date"], na.rm = TRUE)
      if (!patient %in% DKA_diag_min_insulin$patient_id) {
        summary_drug[summary_drug$patient_id == patient, "time"] <- 5
        summary_drug[summary_drug$patient_id == patient, "status"] <- 0
        patients_only_insulin <- c(patients_only_insulin, patient)
      } else {
        DKA_date <- min(DKA_diag_min_insulin[DKA_diag_min_insulin$patient_id == patient, "diagnosis_date"], na.rm = TRUE)
        if(DKA_date > diag_date + 365*5){
          summary_drug[summary_drug$patient_id == patient, "time"] <- 5
          summary_drug[summary_drug$patient_id == patient, "status"] <- 0
          patients_only_insulin <- c(patients_only_insulin, patient)
        } else if(DKA_date > diag_date & DKA_date < diag_date + 365*5) {
          summary_drug[summary_drug$patient_id == patient, "time"] <- (DKA_date - diag_date)/(365)
          summary_drug[summary_drug$patient_id == patient, "status"] <- 1
          patients_only_insulin <- c(patients_only_insulin, patient)
        }
      }
    }
    summary <- rbind(summary, summary_drug)
  }
  saveRDS(patients_drug_2_5, paste0("../T1D_EMR_", cohort, "/intermediate_data/graph_additional_stringent/survival_curve_patient/", drug, "_", drug_name, "_patients_drug_2_5.RDS"))
  saveRDS(patients_drug_0_2, paste0("../T1D_EMR_", cohort, "/intermediate_data/graph_additional_stringent/survival_curve_patient/", drug, "_", drug_name, "_patients_drug_0_2.RDS"))
  saveRDS(patients_only_insulin, paste0("../T1D_EMR_", cohort, "/intermediate_data/graph_additional_stringent/survival_curve_patient/", drug, "_", drug_name, "_patients_insulin.RDS"))
  # saveRDS(patients_drug_2_5, paste0("../T1D_EMR_", cohort, "/intermediate_data/graph_additional_stringent/survival_curve_patient/A10BKxx_SGLT2_patients_drug_2_5.RDS"))
  # saveRDS(patients_drug_0_2, paste0("../T1D_EMR_", cohort, "/intermediate_data/graph_additional_stringent/survival_curve_patient/A10BKxx_SGLT2_patients_drug_0_2.RDS"))
  # saveRDS(patients_only_insulin, paste0("../T1D_EMR_", cohort, "/intermediate_data/graph_additional_stringent/survival_curve_patient/A10BKxx_SGLT2_patients_insulin.RDS"))
}
summary <- subset(summary, !is.na(time))

group_n <- table(summary$group)
summary <- subset(summary, group %in% names(group_n[group_n >= 20]))
summary$group <- paste0(
  summary$group,
  " (n=", group_n[summary$group], ")"
)


drug_classification <- "T2D"
drug_selection <- 1
if(drug_classification == "T2D"){
  drug <- c("A10BJ05", "A10BK03", "A10BA02", "A10BH01", "A10BG03", "A10BB12")[drug_selection]
}
drug_reference <- read.csv(file = paste0("../T1D_EMR_fuzzy_search/", drug_classification, "/", drug_classification, "_drugs.csv"))
drug_name <- drug_reference[drug_reference$ATC_code == drug, "Drug_name", drop = TRUE][1]

DKA_diag_min <- read.csv(paste0("./intermediate_data/processed_data_stringent/T1D_diagnosis_DKA_1st.csv"))
T1D_medication_T2D <- read.csv("./intermediate_data/processed_data_stringent/T1D_medication_T2D.csv")

for(time in c("0_2", "2_5")){
  corrected <- c()
  patients_drug <- readRDS(paste0("./intermediate_data/graph_additional_stringent/survival_curve_patient_all/", 
                                  drug, "_", drug_name, "_patients_drug_", time, ".RDS"))
  for(patient in patients_drug){
    DKA_diag_temp <- DKA_diag_min[DKA_diag_min$patient_id == patient, "diagnosis_date"]
    T1D_medication_temp <- subset(T1D_medication_T2D, patient_id == patient & ATC_drug == drug)
    if(length(DKA_diag_temp) != 0){
      if (min(T1D_medication_temp$start_date, na.rm = TRUE) < DKA_diag_temp){
        corrected <- c(corrected, patient)
      }
    } else {
      corrected <- c(corrected, patient)
    }
  }
  saveRDS(corrected, paste0("./intermediate_data/graph_additional_stringent/survival_curve_patient/", 
                            drug, "_", drug_name, "_patients_drug_", time, ".RDS"))
  print(length(corrected))
}

# 
# library(dplyr)
# setwd("/u/project/xyang123/rainyliu/T1D_EMR_OneFlorida_V1/")
# 
# drug_classification <- "T2D"
# drug_selection <- 1
# if(drug_classification == "T2D"){
#   drug <- c("A10BJ05", "A10BK03", "A10BA02", "A10BH01", "A10BG03", "A10BB12")[drug_selection]
# }
# drug_reference <- read.csv(file = paste0("../T1D_EMR_fuzzy_search/", drug_classification, "/", drug_classification, "_drugs.csv"))
# drug_name <- drug_reference[drug_reference$ATC_code == drug, "Drug_name", drop = TRUE][1]
# 
# summary <- as.data.frame(matrix(nrow = 3, ncol = 2))
# colnames(summary) <- c("drug_2_5", "drug_0_2")
# rownames(summary) <- c("sex", "age", "baseline_HbA1c")
# 
# T1D_demo <- read.csv("./intermediate_data/processed_data_stringent/T1D_demo.csv")
# T1D_demo$age <- 2023 - T1D_demo$birth_year
# T1D_demo <- subset(T1D_demo, sex %in% c("F", "M") & age != 123)
# 
# T1D_demo$age_group <- cut(
#   T1D_demo$age,
#   breaks = c(-Inf, 30, 40, 50, 65, Inf),
#   labels = c("18-29", "30-39", "40-49", "50-64", ">64"),
#   right = FALSE
# )
# T1D_demo$age_group <- as.character(T1D_demo$age_group)
# 
# patients_drug_2_5 <- readRDS(paste0("./intermediate_data/graph_additional_stringent/survival_curve_patient/", 
#                                     drug, "_", drug_name, "_patients_drug_2_5.RDS"))
# patients_drug_0_2 <- readRDS(paste0("./intermediate_data/graph_additional_stringent/survival_curve_patient/", 
#                                     drug, "_", drug_name, "_patients_drug_0_2.RDS"))
# # patients_only_insulin <- readRDS(paste0("./intermediate_data/graph_additional_stringent/survival_curve_patient/", 
# #                                         drug, "_", drug_name, "_patients_insulin.RDS"))
# 
# patients_only_insulin <- read.csv(paste0("./intermediate_data/graph_additional_stringent/survival_curve_patient/",
#                                          drug, "_", drug_name, "_balanced_insulin_subset.csv"))
# patients_only_insulin <- unique(patients_only_insulin$patient_id)
# 
# patients_drug_2_5 <- subset(T1D_demo, patient_id %in% patients_drug_2_5)
# patients_drug_0_2 <- subset(T1D_demo, patient_id %in% patients_drug_0_2)
# patients_only_insulin <- subset(T1D_demo, patient_id %in% patients_only_insulin)
# 
# ## test for sex
# test <- chisq.test(table(c(rep("drug", nrow(patients_drug_2_5)), rep("insulin", nrow(patients_only_insulin))), 
#                          c(patients_drug_2_5$sex, patients_only_insulin$sex)),
#                    simulate.p.value = FALSE)
# summary[1, 1] <- test$p.value
# 
# test <- chisq.test(table(c(rep("drug", nrow(patients_drug_0_2)), rep("insulin", nrow(patients_only_insulin))), 
#                          c(patients_drug_0_2$sex, patients_only_insulin$sex)),
#                    simulate.p.value = FALSE)
# summary[1, 2] <- test$p.value
# 
# ## test for age
# # test <- chisq.test(table(c(rep("drug", nrow(patients_drug_2_5)), rep("insulin", nrow(patients_only_insulin))),
# #                          c(patients_drug_2_5$age_group, patients_only_insulin$age_group)),
# #                    simulate.p.value = FALSE)
# # summary[2, 1] <- test$p.value
# 
# test <- t.test(patients_drug_2_5$age, patients_only_insulin$age)
# summary[2, 1] <- test$p.value
# 
# # test <- chisq.test(table(c(rep("drug", nrow(patients_drug_0_2)), rep("insulin", nrow(patients_only_insulin))),
# #                          c(patients_drug_0_2$age_group, patients_only_insulin$age_group)),
# #                    simulate.p.value = FALSE)
# # summary[2, 2] <- test$p.value
# 
# test <- t.test(patients_drug_0_2$age, patients_only_insulin$age)
# summary[2, 2] <- test$p.value
# 
# ## test for baseline HbA1c
# T1D_hba1c <- read.csv("./intermediate_data/processed_data_stringent/T1D_lab_hba1c_percent.csv")
# T1D_hba1c <- T1D_hba1c %>%
#   group_by(patient_id) %>%
#   slice_min(pmin(specimen_taken_time, result_time), n = 1, with_ties = FALSE, na_rm = TRUE) %>%
#   ungroup()
# patients_drug_2_5 <- readRDS(paste0("./intermediate_data/graph_additional_stringent/survival_curve_patient/", 
#                                     drug, "_", drug_name, "_patients_drug_2_5.RDS"))
# patients_drug_0_2 <- readRDS(paste0("./intermediate_data/graph_additional_stringent/survival_curve_patient/", 
#                                     drug, "_", drug_name, "_patients_drug_0_2.RDS"))
# patients_only_insulin <- readRDS(paste0("./intermediate_data/graph_additional_stringent/survival_curve_patient/", 
#                                         drug, "_", drug_name, "_patients_insulin.RDS"))
# 
# patients_drug_2_5 <- subset(T1D_hba1c, patient_id %in% patients_drug_2_5)
# patients_drug_0_2 <- subset(T1D_hba1c, patient_id %in% patients_drug_0_2)
# patients_only_insulin <- subset(T1D_hba1c, patient_id %in% patients_only_insulin)
# 
# test <- t.test(patients_drug_2_5$result, patients_only_insulin$result)
# summary[3, 1] <- test$p.value
# 
# test <- t.test(patients_drug_0_2$result, patients_only_insulin$result)
# summary[3, 2] <- test$p.value
# 
# write.csv(summary, paste0("./intermediate_data/graph_additional_stringent/survival_curve_patient/",
#                           drug, "_", drug_name, "_summary.csv"))
# 
