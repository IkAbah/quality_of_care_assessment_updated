# Profile the ARV refill history of the tx_curr
# 1. Modify the pharmacy report
pharm_report_mod_new <- pharm_report_mod %>%
  # Select the relevant columns
  select(state,
         lga,
         facility,
         dsdmodel,
         person_uuid40,
         ndr_patient_identifier,
         hospital_number,
         datim_id,
         visit_date,
         regimen_line,
         ods_hiv_regimen_description,
         regimen_type_id,
         refill_period,
         regimen_categrory,
         next_appointment,
         archived,
         mmd_type
         )

# Save this in an rds format
saveRDS(pharm_report_mod_new, "pharm_report_new.rds")

# 2. Get the Pharmacy records between Jan 2024 to Mar 2025
pharm_report_2024 <- pharm_report_new %>%
  filter(between(as.Date(visit_date), as.Date("2024-01-01"), as.Date(max_lastpickupdate))
         # archived == 0
         ) %>%
  # Rename some variables
  rename(l_g_a = lga,
         facility_name = facility,
         regimen = ods_hiv_regimen_description,
         patient_id = person_uuid40
         )


# 3. Merge the pharmacy records with the tx_curr 
# Step 1:
tx_curr_mod <- tx_curr %>%
  # Rename some columns
  rename(facility_name = facilityname,
         patient_id = uniquepersonuuid,
         ndr_patient_identifier = ndrpatientidentifier
         )

# Step 2:
tx_curr_refill <- left_join(tx_curr_mod, 
                            pharm_report_2024, 
                            # by = c("state", "facility_name", "datim_id", "patient_id", "ndr_patient_identifier"),
                            by = "patient_id"
                            ) %>%
  # Exclude irrelevant columns
  select(-c(state.y, facility_name.y, datim_id.y, ndr_patient_identifier.y))

# Remove ".x" from column names
names(tx_curr_refill) <- gsub("\\.x$", "", names(tx_curr_refill))


# 4. Rank the ARV refills
# Step 1: Assign initial rank and select relevant variables
tx_curr_refill_new <- tx_curr_refill %>%
  filter(regimen_categrory == "ARV") %>%
  arrange(ndr_patient_identifier, visit_date) %>% # Ensure ascending order
  group_by(ndr_patient_identifier) %>%
  mutate(rank = rank(visit_date)) %>%
  ungroup() %>%
  select(ip_name,
         state,
         lga,
         facility_name,
         datim_id,
         patient_id,
         ndr_patient_identifier,
         target_group_new,
         gender,
         dateofbirth,
         age,
         age_group,
         age_at_art_start,
         age_group_at_art_start,
         careentry,
         category,
         artstartdate,
         dateofenrollment,
         visit_date,
         regimen_line,
         regimen,
         refill_period,
         mmd_type,
         next_appointment,
         regimen_categrory,
         rank
         ) %>%
  # Handle missing next appointment dates
  mutate(next_appointment_new = 
           case_when(
             # a. If the next appointment date is blank
             is.na(next_appointment) | next_appointment == "" ~ as.Date(visit_date) + refill_period,
             # b. If the next appointment date is a future date
             next_appointment > max_lastpickupdate ~ as.Date(visit_date) + refill_period,
             # c. Others
             TRUE ~ as.Date(next_appointment)
             )
         )

# Step 2: Create unique identifiers for each tied value
tx_curr_refill_new <- tx_curr_refill_new %>%
  group_by(patient_id, visit_date, regimen) %>%
  mutate(row_id = row_number()) %>%
  ungroup()

# Step 3: Remove one instance of tied values
tx_curr_refill_new <- tx_curr_refill_new %>%
  group_by(patient_id, visit_date, regimen) %>%
  filter(row_id == min(row_id)) %>%
  ungroup() %>%
  select(-row_id)
  
         
# Categorise the refills
tx_curr_refill_cat <- tx_curr_refill_new %>%
  # Categorise the refills
  mutate(
    # Calculate the time to ARV refill
    time_to_refill = 
      ifelse(rank > 1,
             time_length(
               difftime(
                 as.Date(visit_date, format = "%Y-%m-%d"),
                 as.Date(lag(next_appointment_new), format = "%Y-%m-%d")),
               "days"),
             NA_real_
             ),
    # Categorise the refills
    refill_category = 
      case_when(
        # a. First drug pickup: This refers to the ARV dispensed at the date of ARV initiation
        rank == 1 ~ "first_pickup",
        # b. Same day refill: Clients adhered to their scheduled appointment date
        rank > 1 & (visit_date == lag(next_appointment_new)) ~ "same_day_refill",
        # c.Pre-appointment refill: Clients received medication refills prior to their scheduled appointment dates.
        rank > 1 & (visit_date < lag(next_appointment_new)) ~ "pre_appointment_refill",
        # d. Late refill: Clients received their medication refills within 7 days after their scheduled appointment dates.
        rank > 1 &
          (visit_date > lag(next_appointment_new)) &
          (between(time_to_refill, 1, 7)) ~ "late_refill",
        # e. Missed Appointment: Clients received medication refills more than 7 days after their scheduled appointment dates, 
        # prior to being classified as lost to follow-up (IIT), in accordance with MER guidelines.
        rank > 1 & 
          (visit_date > lag(next_appointment_new)) &
          (between(time_to_refill, 8, 28)) ~ "missed_appointment",
        # f. Return to Care: 
        # Clients previously classified as Interruption in Treatment (IIT) were successfully tracked and re-engaged, 
        # and subsequently provided with ARV refills.
        rank > 1 & 
          (visit_date > lag(next_appointment_new)) &
          (time_to_refill >= 29) ~ "return_to_care",
        
        TRUE ~ NA
        )
  )

# Facility Summary
# 1. Profile the drug refills by facility excluding the first pickup by the client
tx_curr_refill_agg <- tx_curr_refill_cat   %>%
  filter(refill_category != "first_pickup") %>%
  group_by(ip_name, state, lga, facility_name, datim_id, refill_category) %>%
  summarise(count = n()) %>%
  ungroup() %>%
  pivot_wider(names_from = refill_category, values_from = count, values_fill = 0) %>%
  mutate(total_refill = missed_appointment + late_refill + pre_appointment_refill + return_to_care + same_day_refill,
         drug_pickup_adherence_rate = 
           case_when(
             # a. No data
             (pre_appointment_refill + same_day_refill + late_refill) == 0 ~ 0,
             # b. There is reported data
             (pre_appointment_refill + same_day_refill + late_refill) >= 1 ~ round((100 * (pre_appointment_refill + same_day_refill + late_refill) / total_refill), digits = 2),
             # c. Others
             TRUE ~ NA_real_
             ),
         drug_pickup_adherence_score = 
           case_when(
             drug_pickup_adherence_rate == 0 ~ 0,
             drug_pickup_adherence_rate < 5 ~ 0.5,
             drug_pickup_adherence_rate < 10 ~ 1,
             drug_pickup_adherence_rate < 15 ~ 1.5,
             drug_pickup_adherence_rate < 20 ~ 2,
             drug_pickup_adherence_rate < 25 ~ 2.5,
             drug_pickup_adherence_rate < 30 ~ 3,
             drug_pickup_adherence_rate < 35 ~ 3.5,
             drug_pickup_adherence_rate < 40 ~ 4,
             drug_pickup_adherence_rate < 45 ~ 4.5,
             drug_pickup_adherence_rate < 50 ~ 5,
             drug_pickup_adherence_rate < 55 ~ 5.5,
             drug_pickup_adherence_rate < 60 ~ 6,
             drug_pickup_adherence_rate < 65 ~ 6.5,
             drug_pickup_adherence_rate < 70 ~ 7,
             drug_pickup_adherence_rate < 75 ~ 7.5,
             drug_pickup_adherence_rate < 80 ~ 8,
             drug_pickup_adherence_rate < 85 ~ 8.5,
             drug_pickup_adherence_rate < 90 ~ 9,
             drug_pickup_adherence_rate < 95 ~ 9.5,
             drug_pickup_adherence_rate >= 95 ~ 10,
             TRUE ~ NA_real_
             )
         ) %>%
  # Rename some variables
  rename(l_g_a = lga)


# 2. Do the same analysis by the client category, that is, TX_NEW and ART-experienced
tx_curr_refill_agg_new <- tx_curr_refill_cat %>%
  filter(refill_category != "first_pickup") %>%
  group_by(ip_name, state, lga, facility_name, datim_id, category, refill_category) %>%
  summarise(count = n()) %>%
  ungroup() %>%
  pivot_wider(names_from = refill_category, values_from = count, values_fill = 0) %>%
  mutate(total_refill = missed_appointment + late_refill + pre_appointment_refill + return_to_care + same_day_refill,
         drug_pickup_adherence_rate = 
           case_when(
             # a. No data
             (pre_appointment_refill + same_day_refill + late_refill) == 0 ~ 0,
             # b. There is reported data
             (pre_appointment_refill + same_day_refill + late_refill) >= 1 ~ round((100 * (pre_appointment_refill + same_day_refill + late_refill) / total_refill), digits = 2),
             # c. Others
             TRUE ~ NA_real_
             ),
         drug_pickup_adherence_score = 
           case_when(
             drug_pickup_adherence_rate == 0 ~ 0,
             drug_pickup_adherence_rate < 5 ~ 0.5,
             drug_pickup_adherence_rate < 10 ~ 1,
             drug_pickup_adherence_rate < 15 ~ 1.5,
             drug_pickup_adherence_rate < 20 ~ 2,
             drug_pickup_adherence_rate < 25 ~ 2.5,
             drug_pickup_adherence_rate < 30 ~ 3,
             drug_pickup_adherence_rate < 35 ~ 3.5,
             drug_pickup_adherence_rate < 40 ~ 4,
             drug_pickup_adherence_rate < 45 ~ 4.5,
             drug_pickup_adherence_rate < 50 ~ 5,
             drug_pickup_adherence_rate < 55 ~ 5.5,
             drug_pickup_adherence_rate < 60 ~ 6,
             drug_pickup_adherence_rate < 65 ~ 6.5,
             drug_pickup_adherence_rate < 70 ~ 7,
             drug_pickup_adherence_rate < 75 ~ 7.5,
             drug_pickup_adherence_rate < 80 ~ 8,
             drug_pickup_adherence_rate < 85 ~ 8.5,
             drug_pickup_adherence_rate < 90 ~ 9,
             drug_pickup_adherence_rate < 95 ~ 9.5,
             drug_pickup_adherence_rate >= 95 ~ 10,
             TRUE ~ NA_real_
             )
         ) %>%
  # Rename some variables
  rename(l_g_a = lga)

# Export this data in Excel
write.xlsx(tx_curr_refill_agg, "drug_refill_profiling_08-08-2025.xlsx", sheetName = "facility_summary")

# Client-level assessment
tx_curr_refill_client_agg <- tx_curr_refill_cat %>%
  filter(refill_category != "first_pickup") %>%
  group_by(ip_name, state, lga, facility_name, datim_id, ndr_patient_identifier, category, refill_category) %>%
  summarise(count = n()) %>%
  ungroup() %>%
  pivot_wider(names_from = refill_category, values_from = count, values_fill = 0) %>%
  mutate(total_refill = missed_appointment + late_refill + pre_appointment_refill + return_to_care + same_day_refill)

# Include the client-level assessment to the same workbook
# i. Load the existing workbook
wb <- loadWorkbook("drug_refill_profiling_08-08-2025.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "client_summary")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "client_summary", x = tx_curr_refill_client_agg)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "drug_refill_profiling_08-08-2025.xlsx", overwrite = TRUE)


# REVIEW TPT DISPENSING
# Objective:
# To determine whether there is sufficient evidence that clients received the full course of Tuberculosis 
# Preventive Therapy (TPT) regimen.
# Approach:
# This will be assessed by reviewing pharmacy records and documentation to aggregate the total quantity of 
# TPT drugs dispensed to each client throughout their treatment period.

pharm_tpt_report <- pharm_report_new %>%
  filter(ods_hiv_regimen_description %in% c("Isoniazid-(INH) 300mg",
                                            "Isoniazid and Rifampicin-(3HR)",
                                            "Rifampicin/Isoniazid 150/75mg",
                                            "Isoniazid and Rifapentine-(3HP)",
                                            "Isoniazid-(INH) 100mg",
                                            "Isoniazid 100mg",
                                            "Isoniazid(300mg)/Pyridoxine(25mg)/Cotrimoxazole(960mg)",
                                            "Cotrimoxazole/Isoniazid/Pyridoxine Fixed Dose (CTX/INH/B6 FDC)-(QTIP)",
                                            "Isoniazid 300mg",
                                            "Rifampicin/Isoniazid 60/30mg",
                                            "Isoniazid/Rifampentine(3HP)",
                                            "Isoniazid/Rifampicin(3HR)"
                                            )
         # archived == 0
         ) %>%
  # Rename some variables
  rename(regimen = ods_hiv_regimen_description)

# Aggregate the total quantity of drugs for TPT dispensed for all the clients
# a. Rank all the visit to the facility
# i. Step 1: Assign initial rank
pharm_tpt_report_rank <- pharm_tpt_report %>%
  arrange(person_uuid40, visit_date) %>% # Ensure ascending order
  group_by(person_uuid40) %>%
  mutate(rank = rank(visit_date, ties.method = "first")) %>%
  ungroup() %>%
  # Rename some variables
  rename(patient_id = person_uuid40)

# ii. Step 2: Create unique identifiers for each tied value
pharm_tpt_report_rank <- pharm_tpt_report_rank %>%
  group_by(patient_id, regimen, visit_date) %>%
  mutate(row_id = row_number()) %>%
  ungroup()

# iii. Remove one instance of tied values
pharm_tpt_report_rank <- pharm_tpt_report_rank %>%
  group_by(patient_id, regimen, visit_date) %>%
  mutate(row_id == min(row_id)) %>%
  ungroup() %>%
  select(-row_id)


# b. Aggregate the total quantity of drugs dispensed
pharm_tpt_ptx_agg <- pharm_tpt_report_rank %>%
  group_by(patient_id) %>%
  summarise(quantity_dispensed = sum(refill_period, na.rm = TRUE)) %>%
  ungroup()

# Filter the active clients that completed a course of TPT
tx_curr_tpt_completed <- tx_curr %>%
  filter(!(is.na(dateofiptstart) | dateofiptstart == "") &
           !(is.na(iptcompletiondate) | iptcompletiondate == "") & 
           ((iptcompletionstatus %in% c("Treatment Completed", "Treatment completed", "TPT COMPLETED", "TPT Completed")) | (iptcompletionstatus == ""))
         ) %>%
  # Select the relevant variables
  select(ip_name,
         state,
         lga,
         facilityname,
         datim_id,
         uniquepersonuuid,
         ndrpatientidentifier,
         target_group_new,
         gender,
         dateofbirth,
         age,
         age_group,
         age_at_art_start,
         age_group_at_art_start,
         careentry,
         dateofenrollment,
         artstartdate,
         dateofenrollment,
         regimenlineatstart,
         regimenatstart,
         dateofstartofcurrentartregimen,
         currentregimenline,
         currentartregimen,
         regimen_type_at_start,
         current_regimen_type,
         currentstatus,
         currentstatusdate,
         dateofiptstart,
         ipttype,
         iptcompletiondate,
         iptcompletionstatus,
         category
         ) %>%
  # Rename some variables
  rename(facility_name = facilityname,
         patient_id = uniquepersonuuid,
         ndr_patient_identifier = ndrpatientidentifier,
         l_g_a = lga
         )

# Merge this with the pharmacy data 
tx_curr_tpt_completed_new <- left_join(tx_curr_tpt_completed, pharm_tpt_ptx_agg, by = "patient_id") %>%
  # Map the tpt types
  mutate(tpt_type_new = case_when(ipttype %in% c("Isoniazid-(INH) 300mg", "Isoniazid (INH)", "Isoniazid 300mg", "Isoniazid 100mg", "Isoniazid-(INH) 100mg") ~ "INH",
                                  ipttype %in% c("Isoniazid and Rifampicin-(3HR)", "Isoniazid/Rifampicin(3HR)") ~ "3HR",
                                  ipttype == "Isoniazid and Rifapentine-(3HP)" ~ "3HP",
                                  ipttype %in% c("Isoniazid(300mg)/Pyridoxine(25mg)/Cotrimoxazole(960mg)", "Cotrimoxazole/Isoniazid/Pyridoxine Fixed Dose (CTX/INH/B6 FDC)-(QTIP)", "Cotrimoxazole/Isoniazid/Pyridoxine (960/300/25mg)") ~ "QTIP",
                                  TRUE ~ ipttype
                                  ),
         # Assess the quantity of the regimen dispensed
         tpt_assessment = 
           case_when(
             # a. If NA
             is.na(quantity_dispensed) | quantity_dispensed == "" ~ "no_drugs_dispensed",
             
             # b. The Full course
             # i. INH and QTIP
             tpt_type_new %in% c("INH", "QTIP")  & quantity_dispensed == as.numeric(168) ~ "full_course",
             # ii. 3HR
             tpt_type_new == "3HR" & quantity_dispensed == as.numeric(84) ~ "full_course",
             # iii. 3HP
             tpt_type_new == "3HP" & quantity_dispensed == as.numeric(36) ~ "full_course",
             
             # c. Insufficient quantity
             # i. INH
             tpt_type_new %in% c("INH", "QTIP")  & quantity_dispensed < as.numeric(168) ~ "insufficient",
             # ii. 3HR
             tpt_type_new == "3HR" & quantity_dispensed < as.numeric(84) ~ "insufficient",
             # iii. 3HP
             tpt_type_new == "3HP" & quantity_dispensed < as.numeric(36) ~ "insufficient",
             
             # d. Excess
             # i. INH
             tpt_type_new %in% c("INH", "QTIP")  & quantity_dispensed > as.numeric(168) ~ "excess",
             # ii. 3HR
             tpt_type_new == "3HR" & quantity_dispensed > as.numeric(84) ~ "excess",
             # iii. 3HP
             tpt_type_new == "3HP" & quantity_dispensed > as.numeric(36) ~ "excess",
             
             # e. Others
             TRUE ~ "unknown"
             )
         )

# Focus on those clients who started and completed tpt between 2024 and 2025 
tx_curr_tpt_completed_extract <- tx_curr_tpt_completed_new %>%
  filter(between(as.Date(dateofiptstart), as.Date("2024-01-01"), as.Date(max_lastpickupdate)),
         between(as.Date(iptcompletiondate), as.Date("2024-01-01"), as.Date(max_lastpickupdate)),
         dateofiptstart < iptcompletiondate
         )

tpt_dispensed_agg <- tx_curr_tpt_completed_new %>%
  filter(between(as.Date(dateofiptstart), as.Date("2024-01-01"), as.Date(max_lastpickupdate)),
         between(as.Date(iptcompletiondate), as.Date("2024-01-01"), as.Date(max_lastpickupdate)),
         dateofiptstart < iptcompletiondate
         ) %>%
  group_by(ip_name, state, l_g_a, facility_name, datim_id) %>%
  summarise(total_assessed = n(),
            insufficient_drugs_dispensed = sum(tpt_assessment == "insufficient", na.rm = TRUE),
            full_course = sum(tpt_assessment == "full_course", na.rm = TRUE),
            excess = sum(tpt_assessment == "excess", na.rm = TRUE),
            no_drugs_dispensed = sum(tpt_assessment == "no_drugs_dispensed", na.rm = TRUE)
            ) %>%
  ungroup() %>%
  mutate(percent_full_course = 
           case_when(
             # a. No data
             full_course == 0 ~ 0, 
             # b. There is reported data
             full_course >= 1 ~ round(100 * full_course / total_assessed, digits = 2),
             # c. Others
             TRUE ~ NA_real_
             ),
         tpt_dispensing_assessment_score = 
           case_when(
             percent_full_course == 0 ~ 0,
             percent_full_course < 5 ~ 0.5,
             percent_full_course < 10 ~ 1,
             percent_full_course < 15 ~ 1.5,
             percent_full_course < 20 ~ 2,
             percent_full_course < 25 ~ 2.5,
             percent_full_course < 30 ~ 3,
             percent_full_course < 35 ~ 3.5,
             percent_full_course < 40 ~ 4,
             percent_full_course < 45 ~ 4.5,
             percent_full_course < 50 ~ 5,
             percent_full_course < 55 ~ 5.5,
             percent_full_course < 60 ~ 6,
             percent_full_course < 65 ~ 6.5,
             percent_full_course < 70 ~ 7,
             percent_full_course < 75 ~ 7.5,
             percent_full_course < 80 ~ 8,
             percent_full_course < 85 ~ 8.5,
             percent_full_course < 90 ~ 9,
             percent_full_course < 95 ~ 9.5,
             percent_full_course >= 95 ~ 10,
             TRUE ~ NA_real_
             )
         )



# SCORE THIS THEMTIC AREA
drug_pickup_TA <- reduce(list(tx_curr_agg, tx_curr_refill_agg, tpt_dispensed_agg), left_join, by = c("ip_name", "state", "l_g_a", "facility_name", "datim_id")) %>%
  # Count the total number of areas assessed
  mutate(number_of_areas_assessed = rowSums(!is.na(across(ends_with("_score")))),
         # Calculate the total available scores
         total_available_points = number_of_areas_assessed * 10,
         # Calculate the total score by the facility
         total_score = rowSums(across(ends_with("_score")), na.rm = TRUE),
         # Calculate the percentage score
         percentage_drug_pickup_TA_score = round(100 * total_score / total_available_points, digits = 2)
         ) %>%
  # Exclude the irrelevant columns
  select(-c(art_experienced, tx_new, tx_curr)) %>%
  # Relocate some columns
  relocate(total_refill, .before = late_refill)

drug_pickup_score <- drug_pickup_TA %>%
  select(ip_name, state, l_g_a, facility_name, datim_id, number_of_areas_assessed, total_available_points, total_score)

# Add the prefix 'tx_new_vl_'
drug_pickup_score <- drug_pickup_score %>%
  rename_with(.cols = number_of_areas_assessed:total_score, .fn = ~ paste0("drug_pickup_", .x))
  

# EXPORT THE DATA IN EXCEL
# 1. Aggregate data
write.xlsx(tx_curr_refill_agg, "medication_refill_profiling_08-08-2025.xlsx", sheetName = "ART")

# Include more sheets
# i. Load the existing workbook
wb <- loadWorkbook("medication_refill_profiling_08-08-2025.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "TPT")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "TPT", x = tpt_dispensed_agg)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "medication_refill_profiling_08-08-2025.xlsx", overwrite = TRUE)


# 2. Line list
write.xlsx(tx_curr_refill_cat, "linelist_for_drugpickup_analysis.xlsx", sheetName = "ART")

# Include more sheets
# i. Load the existing workbook
wb <- loadWorkbook("linelist_for_drugpickup_analysis.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "TPT")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "TPT", x = tx_curr_tpt_completed_2024)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "linelist_for_drugpickup_analysis.xlsx", overwrite = TRUE)
