
library(dplyr)
library(data.table)
setwd("/u/project/xyang123/rainyliu/T1D_EMR_UCSD/")

## used in raincloud plot
T1D_lab_hba1c_percent <- read.csv("./intermediate_data/processed_data_stringent/T1D_lab_hba1c_percent.csv")
T1D_lab_hba1c_percent <- T1D_lab_hba1c_percent[!is.na(T1D_lab_hba1c_percent$specimen_taken_time),]
T1D_lab_hba1c_percent$specimen_taken_time <- as.numeric(T1D_lab_hba1c_percent$specimen_taken_time)
T1D_lab_hba1c_percent <- subset(T1D_lab_hba1c_percent, !is.na(specimen_taken_time) & result > 5)

results <- T1D_lab_hba1c_percent %>%
  group_by(patient_id) %>%
  filter(n() >= 3) %>%
  summarise(
    TIME = (max(specimen_taken_time) - min(specimen_taken_time)) / 365,
    n_measurements = n(),
    slope = coef(lm(result ~ specimen_taken_time))[2],
    DIFF_timeadjusted = slope * 365,
    .groups = "drop"
  ) %>%
  filter(!is.na(slope))
write.csv(results, "./intermediate_data/graph_additional_stringent/T1D_lab_hba1c_percent_difference_slope.csv", row.names = FALSE)

patients_cardiometabolic <- rbind(read.csv("./intermediate_data/paired_LMM_covariates_stringent_timeadjusted/T2D_30day.period_365day.range_1measure_drug_time_summary_ATC_drug.csv"),
                                  read.csv("./intermediate_data/paired_LMM_covariates_stringent_timeadjusted/lipid_modifying_30day.period_365day.range_1measure_drug_time_summary_ATC_drug.csv"),
                                  read.csv("./intermediate_data/paired_LMM_covariates_stringent_timeadjusted/antihypertensive_30day.period_365day.range_1measure_drug_time_summary_ATC_drug.csv"))
results <- subset(results, ! patient_id %in% patients_cardiometabolic$patient_id)
write.csv(results, "./intermediate_data/graph_additional_stringent/T1D_lab_hba1c_percent_difference_slope_xcardiometabolic.csv", row.names = FALSE)


# results <- T1D_lab_hba1c_percent %>%
#   group_by(patient_id) %>%
#   filter(n() > 1) %>%
#   mutate(
#     start = min(specimen_taken_time),
#     end   = max(specimen_taken_time),
#     mid   = start + (end - start)/2
#   ) %>%
#   summarise(
#     TIME = (first(end) - first(start))/365,
#     BEFORE = mean(result[specimen_taken_time < mid], na.rm = TRUE),
#     AFTER  = mean(result[specimen_taken_time > mid], na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   filter(!is.na(BEFORE), !is.na(AFTER)) %>%
#   mutate(DIFF = AFTER - BEFORE) %>%
#   mutate(DIFF_timeadjusted = DIFF/ TIME)
# 
# write.csv(results, "./intermediate_data/graph_additional_stringent/T1D_lab_hba1c_percent_difference.csv", row.names = FALSE)
# 
# results <- read.csv("./intermediate_data/graph_additional_stringent/T1D_lab_hba1c_percent_difference.csv")
# patients_cardiometabolic <- rbind(read.csv("./intermediate_data/paired_LMM_covariates_stringent_timeadjusted/T2D_30day.period_365day.range_1measure_drug_time_summary_ATC_drug.csv"),
#                                   read.csv("./intermediate_data/paired_LMM_covariates_stringent_timeadjusted/lipid_modifying_30day.period_365day.range_1measure_drug_time_summary_ATC_drug.csv"),
#                                   read.csv("./intermediate_data/paired_LMM_covariates_stringent_timeadjusted/antihypertensive_30day.period_365day.range_1measure_drug_time_summary_ATC_drug.csv"))
# results_filtered <- subset(results, !patient_id %in% patients_cardiometabolic$patient_id)
# 
# write.csv(results_filtered, "./intermediate_data/graph_additional_stringent/T1D_lab_hba1c_percent_difference_xcardiometabolic.csv", row.names = FALSE)

