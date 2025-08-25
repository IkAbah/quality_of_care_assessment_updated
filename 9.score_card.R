# EVALUATE THE FACILITY BASED ON ITS PERFORMANCE ACROSS THE ASSESSED SERVICE AREAS
# CALCULATE THE SCORE FOR EACH FACILITY
# Explanation: The score represents each facility’s performance as a percentage of the total possible score. 
# a. Merge all the tables
score_card <- 
  reduce(
    list(
      hts_documentation_score,
      tpt_score,
      ahd_score,
      tx_new_vl_score,
      tx_curr_vl_score,
      drug_pickup_score
      ),
    left_join, 
    by = c("ip_name", "state", "l_g_a", "facility_name", "datim_id")
    )

# Calculate the total number of areas assessed for all the facilities
score_card <- score_card %>%
  mutate(
    total_areas_assessed = rowSums(select(., contains("number_of_areas_assessed")), na.rm = TRUE),
    total_available_points = rowSums(select(., contains("total_available_points")), na.rm = TRUE),
    total_score = rowSums(select(., contains("total_score")), na.rm = TRUE),
    percentage_score = round(100 * total_score / total_available_points, digits = 2),
    quality_of_care_score = 
      case_when(
        percentage_score == 0 ~ 0,
        percentage_score < 5 ~ 0.5,
        percentage_score < 10 ~ 1,
        percentage_score < 15 ~ 1.5,
        percentage_score < 20 ~ 2,
        percentage_score < 25 ~ 2.5,
        percentage_score < 30 ~ 3,
        percentage_score < 35 ~ 3.5,
        percentage_score < 40 ~ 4,
        percentage_score < 45 ~ 4.5,
        percentage_score < 50 ~ 5,
        percentage_score < 55 ~ 5.5,
        percentage_score < 60 ~ 6,
        percentage_score < 65 ~ 6.5,
        percentage_score < 70 ~ 7,
        percentage_score < 75 ~ 7.5,
        percentage_score < 80 ~ 8,
        percentage_score < 85 ~ 8.5,
        percentage_score < 90 ~ 9,
        percentage_score < 95 ~ 9.5,
        percentage_score >= 95 ~ 10,
        TRUE ~ NA_real_
        )
    )

# f. Export the score of the assessment areas in an Excel document
write.xlsx(score_card, "quality_of_care_assessment_29-07-2025.xlsx", sheetName = "Scorecard")

# Include other areas assessed
# i. Load the existing workbook
wb <- loadWorkbook("quality_of_care_assessment_29-07-2025.xlsx")
# ii. Create new worksheet names
addWorksheet(wb, "hts_documentation")
addWorksheet(wb, "tpt")
addWorksheet(wb, "ahd_cascade")
addWorksheet(wb, "genexpert_tat")
addWorksheet(wb, "tx_new_and_vl")
addWorksheet(wb, "vl_tat")
addWorksheet(wb, "tx_curr_and_vl")
addWorksheet(wb, "drug_refill-ARVs")
addWorksheet(wb, "drug_refill-TPT")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "hts_documentation", x = hts_documentation_TA)
writeData(wb, sheet = "tpt", x = tpt_TA)
writeData(wb, sheet = "ahd_cascade", x = ahd_TA)
writeData(wb, sheet = "genexpert_tat", x = geneexpert_tat_agg)
writeData(wb, sheet = "tx_new_and_vl", x = tx_new_vl_TA)
writeData(wb, sheet = "vl_tat", x = vl_tat_agg)
writeData(wb, sheet = "tx_curr_and_vl", x = tx_curr_vl_TA)
writeData(wb, sheet = "drug_refill-ARVs", x = tx_curr_refill_agg)
writeData(wb, sheet = "drug_refill-TPT", x = tpt_dispensed_agg)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "quality_of_care_assessment_29-07-2025.xlsx", overwrite = TRUE)
