
############ used in the virtual machine #######################################

library(dplyr)
setwd("U:/MBlencowe")
encounters <- read.csv("F:Inbound/CTSI/DKaufman_22_22-000371/Encounter_Diagnoses.csv")
saving_dir <- "U:/MBlencowe/ucla/T1D_all/"

T1D <- encounters[grep("^(250.0[13]|E10)", encounters$ICD_CODE), , drop = FALSE]
write.csv(T1D, paste0(saving_dir, "T1D_encounters"))

T1D_patients <- unique(T1D$IP_PATIENT_ID)

saveRDS(T1D_patients, paste0("T1D.RDS"))


### subset from labs
# labs <- read.csv("F:Inbound/CTSI/DKaufman_22_22-000371/Labs.csv")

labaa <- read.csv("F:Inbound/CTSI/DKaufman_22_22-000371/labs_splitaa")
colnames(labaa)
labaa <- subset(labaa, IP_PATIENT_ID %in% T1D_patients)

labab <- read.csv("F:Inbound/CTSI/DKaufman_22_22-000371/labs_splitab", header=FALSE)
colnames(labab) <- colnames(labaa)
labab <- subset(labab, IP_PATIENT_ID %in% T1D_patients)

labac <- read.csv("F:Inbound/CTSI/DKaufman_22_22-000371/labs_splitac", header=FALSE)
colnames(labac) <- colnames(labaa)
labac <- subset(labac, IP_PATIENT_ID %in% T1D_patients)

T1D_lab <- rbind(labaa, labab, labac)
write.csv(T1D_lab, paste0(saving_dir, "T1D_labs.csv"))


## Subsetting medication file
medication <- read.csv("F:Inbound/CTSI/DKaufman_22_22-000371/Medications.csv")

T1D_medication <- medication[medication$IP_PATIENT_ID %in% T1D_patients,]
write.csv(T1D_medication, paste0(saving_dir, "T1D_medication.csv"))


## subsetting demo
demo <- read.csv('F:Inbound/CTSI/DKaufman_22_22-000371/Patient_Demographics.csv')
T1D_demo <- demo[demo$IP_PATIENT_ID %in% T1D_patients,]
write.csv(T1D_demo, paste0(saving_dir, "T1D_demo.csv"))
