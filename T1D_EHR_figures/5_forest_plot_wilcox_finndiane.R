
library(tibble)
library(forestploter)
library(dplyr)
library(stringr)
library(Cairo)
library(grid)
setwd("/u/project/xyang123/rainyliu/T1D_EMR_Meta/")

finn <- read.delim("../T1D_EMR_FinnDiane/analysis2_medianCases_5yearsBeforeAfter_all_March2026.txt")

drugs <- rbind(read.csv("../T1D_EMR_fuzzy_search/T2D/T2D_drugs.csv"),
               read.csv("../T1D_EMR_fuzzy_search/antihypertensive/antihypertensive_drugs.csv"),
               read.csv("../T1D_EMR_fuzzy_search/lipid_modifying/lipid_modifying_drugs.csv"))
drugs$Drug_name <- NULL
drugs <- unique(drugs)
finn <- merge(x = drugs, y = finn, by.x = "ATC_code", by.y = "ATC", all = FALSE)

write.csv(finn, "../T1D_EMR_FinnDiane/finndiane_results.csv", row.names = FALSE)

