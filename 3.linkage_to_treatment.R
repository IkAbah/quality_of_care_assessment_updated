# How many clients identified through HTS (HTS Report) were linked to treatment (RADET)?

# Summarize the HTS_TST_POS
# a. By Facility
hts_tst_pos_agg <- hts_tst_pos %>%
  group_by(im, state, facility, lga, datim_id) %>%
  summarise(hts_tst_pos = n_distinct(patientid[hts_tst_pos == "yes"])) %>%
  ungroup()

# b. By Facility and Period
hts_tst_pos_agg_new <- hts_tst_pos %>%
  group_by(im, state, facility, lga, datim_id, Index, period_id, period_definition) %>%
  summarise(hts_tst_pos = n_distinct(patientid[hts_tst_pos == "yes"])) %>%
  ungroup()

# Include the summarized data to the previous workbook
# i. Load the existing workbook
wb <- loadWorkbook("hts_tst_pos_08-08-2025.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "summary")
addWorksheet(wb, "hts_period")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "summary", x = hts_tst_pos_agg)
writeData(wb, sheet = "hts_period", x = hts_tst_pos_agg_new)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "hts_tst_pos_08-08-2025.xlsx", overwrite = TRUE)


# LINKAGE TO TREATMENT (HTS to ART)
# a. Merge the hts_tst_pos and tx_new tables
hts_tst_pos_art <- left_join(hts_tst_pos, radet_mod, by = c("patientid" = "uniquepersonuuid")) %>%  
  # select the relevant columns
  select(im,
         state.x,
         lga.x,
         facility,
         datim_id.x,
         clientcode,
         patientid,
         sex,
         age.x,
         dateofbirth.x,
         age_group.x,
         age_new,
         age_group_new,
         eligible_for_recency_test,
         target_group_new.x,
         maritalstatus,
         education,
         occupation,
         datevisit,
         indexclient,
         prepoffered,
         prepaccepted,
         previouslytested,
         testingsetting,
         counselingtype,
         pregnancystatus.x,
         breastfeeding,
         indextype,
         modality,
         syphilistestresult,
         hepatitisbtestresult,
         hepatitisctestresult,
         cd4type,
         cd4testresult,
         finalhivtestresult,
         dateofhivtesting,
         entrypoint,
         enrollmentsetting,
         artstartdate,
         regimenatstart,
         dateofregistration,
         dateofenrollment,
         careentry,
         regimenlineatstart,
         currentstatus,
         currentstatusdate,
         pid_status,
         hts_tst_pos,
         hts_period,
         art_period,
         Index,
         period_id,
         period_definition
         ) %>%
  # Identify the HTS_TST_POS that have been initiated on ART
  mutate(
    initiated_on_art = case_when(
      # Without patient id
      pid_status == "no" ~ "blank_patientid",
      # With patient id but no art start date
      pid_status == "yes" & (is.na(artstartdate) | artstartdate == "") ~ "no",
      # With patient id and art start date
      (pid_status == "yes" & !(is.na(artstartdate) | artstartdate == "")) ~ "yes",
      # Others
      TRUE ~ ""
      )
    )

# Remove ".x" from column names
names(hts_tst_pos_art) <- gsub("\\.x$", "", names(hts_tst_pos_art))

# Export this data in Excel
write.xlsx(hts_tst_pos_art, "linkage_to_art_08-08-2025.xlsx", sheetName = "line_list")

# b. Summarize the data by Facility
hts_tst_pos_art_agg <- hts_tst_pos_art %>%
  group_by(im, state, lga, facility, datim_id) %>%
  summarise(hts_tst_pos = n_distinct(patientid[hts_tst_pos == "yes"]),
            linked_to_art = n_distinct(patientid[initiated_on_art == "yes"]),
            gap = n_distinct(patientid[initiated_on_art == "no"])
            ) %>%
  ungroup() %>%
  # Calculate the linkage rate with weights
  mutate(linkage_rate = 
           case_when(
             # a. Where linked to ART = 0,
             linked_to_art == 0 ~ 0,
             # b. Where linked to ART > 1
             linked_to_art >= 1 ~ round(100 * linked_to_art / hts_tst_pos, digits  = 2),
             # c. Others
             TRUE ~ NA
             ),
         linkage_rate_score = 
           case_when(
             linkage_rate == 0 ~ 0,
             linkage_rate < 5 ~ 0.5,
             linkage_rate < 10 ~ 1,
             linkage_rate < 15 ~ 1.5,
             linkage_rate < 20 ~ 2,
             linkage_rate < 25 ~ 2.5,
             linkage_rate < 30 ~ 3,
             linkage_rate < 35 ~ 3.5,
             linkage_rate < 40 ~ 4,
             linkage_rate < 45 ~ 4.5,
             linkage_rate < 50 ~ 5,
             linkage_rate < 55 ~ 5.5,
             linkage_rate < 60 ~ 6,
             linkage_rate < 65 ~ 6.5,
             linkage_rate < 70 ~ 7,
             linkage_rate < 75 ~ 7.5,
             linkage_rate < 80 ~ 8,
             linkage_rate < 85 ~ 8.5,
             linkage_rate < 90 ~ 9,
             linkage_rate < 95 ~ 9.5,
             linkage_rate >= 95 ~ 10,
             TRUE ~ NA
             )
         )

# c. Summarize by Facility and Period
hts_tst_pos_art_agg_new <- hts_tst_pos_art %>%
  group_by(im, state, lga, facility, datim_id, Index, period_id, period_definition) %>%
  summarise(hts_tst_pos = n_distinct(patientid[hts_tst_pos == "yes"]),
            linked_to_art = n_distinct(patientid[initiated_on_art == "yes"]),
            gap = n_distinct(patientid[initiated_on_art == "no"])
            ) %>%
  ungroup() %>%
  # Calculate the linkage rate with weights
  mutate(linkage_rate = 
           case_when(
             # a. Where linked to ART = 0,
             linked_to_art == 0 ~ 0,
             # b. Where linked to ART > 1
             linked_to_art >= 1 ~ round(100 * linked_to_art / hts_tst_pos, digits  = 2),
             # c. Others
             TRUE ~ NA
             ),
         linkage_rate_score = 
           case_when(
             linkage_rate == 0 ~ 0,
             linkage_rate < 5 ~ 0.5,
             linkage_rate < 10 ~ 1,
             linkage_rate < 15 ~ 1.5,
             linkage_rate < 20 ~ 2,
             linkage_rate < 25 ~ 2.5,
             linkage_rate < 30 ~ 3,
             linkage_rate < 35 ~ 3.5,
             linkage_rate < 40 ~ 4,
             linkage_rate < 45 ~ 4.5,
             linkage_rate < 50 ~ 5,
             linkage_rate < 55 ~ 5.5,
             linkage_rate < 60 ~ 6,
             linkage_rate < 65 ~ 6.5,
             linkage_rate < 70 ~ 7,
             linkage_rate < 75 ~ 7.5,
             linkage_rate < 80 ~ 8,
             linkage_rate < 85 ~ 8.5,
             linkage_rate < 90 ~ 9,
             linkage_rate < 95 ~ 9.5,
             linkage_rate >= 95 ~ 10,
             TRUE ~ NA_real_
             )
         )

# Include the summarized data to the same workbook
# i. Load the existing workbook
wb <- loadWorkbook("linkage_to_art_08-08-2025.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "summary")
addWorksheet(wb, "hts_period")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "summary", x = hts_tst_pos_art_agg)
writeData(wb, sheet = "hts_period", x = hts_tst_pos_art_agg_new)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "linkage_to_art_08-08-2025.xlsx", overwrite = TRUE)


# ASSESS THE DOCUMENTATION OF HTS FOR THE TX_NEW
tx_new_hts_doc <- left_join(tx_new, hts_report_mod, by = c("uniquepersonuuid" = "patientid")) %>%
  # select the relevant columns
  select(ip_name,
         state.x,
         lga.x,
         facilityname,
         datim_id.x,
         uniquepersonuuid,
         ndrpatientidentifier,
         target_group_new.x,
         gender,
         dateofbirth.x,
         age.x,
         age_group.x,
         age_at_art_start,
         age_group_at_art_start,
         careentry,
         dateofregistration,
         dateofenrollment,
         artstartdate,
         enrollmentsetting,
         lastpickupdate,
         monthsofarvrefill,
         regimenlineatstart,
         regimenatstart,
         dateofstartofcurrentartregimen,
         currentregimenline,
         currentartregimen,
         regimen_type_at_start,
         current_regimen_type,
         currentstatus,
         dateofcurrentartstatus,
         clientverificationoutcome,
         previousstatus,
         previousstatusdate,
         dateoftbscreened,
         tbscreeningtype,
         tbstatus,
         tbstatusoutcome,
         dateoftbsamplecollection,
         tbdiagnostictesttype,
         tbdiagnostictesttype,
         tbdiagnosticresult,
         tbtreatmentstartdate,
         tbcompletiondate,
         tbtreatmentoutcome,
         dateofiptstart,
         ipttype,
         iptcompletiondate,
         iptcompletionstatus,
         art_period,
         dateofhivtesting,
         finalhivtestresult,
         art_period,
         Index, 
         period_id, 
         period_definition
         ) %>%
  # Identify the clients with HTS documentation
  mutate(hts_documented = ifelse(is.na(dateofhivtesting), "no", "yes"),
         # Include the IP name for Calabar Municipal OSS
         ip_name = ifelse(facilityname == "Calabar Municipal  OSS", "CARE 1", ip_name)
         )

# Remove ".x" from column names
names(tx_new_hts_doc) <- gsub("\\.x$", "", names(tx_new_hts_doc))

# Export this line list in Excel
write.xlsx(tx_new_hts_doc, "hts_documentation_08-08-2025.xlsx", sheetName = "line_list")

# Summarize the data 
# By Facility
tx_new_hts_doc_agg <- tx_new_hts_doc %>%
  group_by(ip_name, state, lga, facilityname, datim_id) %>%
  summarise(tx_new = n_distinct(uniquepersonuuid, na.rm = TRUE),
            hts_documented = n_distinct(uniquepersonuuid[hts_documented == "yes"])
            ) %>%
  ungroup() %>%
  # Calculate the documentation rate and include weights
  mutate(documentation_rate = 
           case_when(
             # a. HTS documented = 0
             hts_documented == 0 ~ 0, 
             # b. HTS documented >= 1
             hts_documented >= 1 ~ round(100 * hts_documented / tx_new, digits  = 2),
             # c. Others
             TRUE ~ NA
             ),
         documentation_rate_score = 
           case_when(
             documentation_rate == 0 ~ 0,
             documentation_rate < 5 ~ 0.5,
             documentation_rate < 10 ~ 1,
             documentation_rate < 15 ~ 1.5,
             documentation_rate < 20 ~ 2,
             documentation_rate < 25 ~ 2.5,
             documentation_rate < 30 ~ 3,
             documentation_rate < 35 ~ 3.5,
             documentation_rate < 40 ~ 4,
             documentation_rate < 45 ~ 4.5,
             documentation_rate < 50 ~ 5,
             documentation_rate < 55 ~ 5.5,
             documentation_rate < 60 ~ 6,
             documentation_rate < 65 ~ 6.5,
             documentation_rate < 70 ~ 7,
             documentation_rate < 75 ~ 7.5,
             documentation_rate < 80 ~ 8,
             documentation_rate < 85 ~ 8.5,
             documentation_rate < 90 ~ 9,
             documentation_rate < 95 ~ 9.5,
             documentation_rate >= 95 ~ 10,
             TRUE ~ NA_real_
             )
         )


# By ART Period
tx_new_hts_doc_agg_new <- tx_new_hts_doc %>%
  group_by(ip_name, state, lga, facilityname, datim_id, Index, period_id, period_definition) %>%
  summarise(tx_new = n_distinct(uniquepersonuuid, na.rm = TRUE),
            hts_documented = n_distinct(uniquepersonuuid[hts_documented == "yes"])
            ) %>%
  ungroup() %>%
  # Calculate the linkage rate and weight the performance
  mutate(documentation_rate = 
           case_when(
             # a. HTS documented = 0
             hts_documented == 0 ~ 0, 
             # b. HTS documented >= 1
             hts_documented >= 1 ~ round(100 * hts_documented / tx_new, digits  = 2),
             # c. Others
             TRUE ~ NA
             ),
         documentation_rate_score = 
           case_when(
             documentation_rate == 0 ~ 0,
             documentation_rate < 5 ~ 0.5,
             documentation_rate < 10 ~ 1,
             documentation_rate < 15 ~ 1.5,
             documentation_rate < 20 ~ 2,
             documentation_rate < 25 ~ 2.5,
             documentation_rate < 30 ~ 3,
             documentation_rate < 35 ~ 3.5,
             documentation_rate < 40 ~ 4,
             documentation_rate < 45 ~ 4.5,
             documentation_rate < 50 ~ 5,
             documentation_rate < 55 ~ 5.5,
             documentation_rate < 60 ~ 6,
             documentation_rate < 65 ~ 6.5,
             documentation_rate < 70 ~ 7,
             documentation_rate < 75 ~ 7.5,
             documentation_rate < 80 ~ 8,
             documentation_rate < 85 ~ 8.5,
             documentation_rate < 90 ~ 9,
             documentation_rate < 95 ~ 9.5,
             documentation_rate >= 95 ~ 10,
             TRUE ~ NA
             )
         )

# Include the summarized data to the same workbook
# i. Load the existing workbook
wb <- loadWorkbook("hts_documentation_08-08-2025.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "summary")
addWorksheet(wb, "art_period")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "summary", x = tx_new_hts_doc_agg)
writeData(wb, sheet = "art_period", x = tx_new_hts_doc_agg_new)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "hts_documentation_08-08-2025.xlsx", overwrite = TRUE)

# HTS DOCUMENTATION SCORE
hts_documentation <- reduce(list(radet_fac_list,
                                 hts_tst_pos_art_agg,
                                 tx_new_hts_doc_agg
                                 ),
                            left_join,
                            by = "datim_id"
                            ) %>%
  # Exclude the irrelevant columns
  select(-c(count, im, state.y, lga.y, facility, ip_name.y, state, lga, facilityname.y)) 

# Remove ".x" from column names
names(hts_documentation) <- gsub("\\.x$", "", names(hts_documentation))         
    

hts_documentation_TA <- hts_documentation %>%
  # Count the total number of areas assessed
  mutate(number_of_areas_assessed = rowSums(!is.na(across(ends_with("_score")))),
         # Calculate the total available scores
         total_available_points = number_of_areas_assessed * 10,
         # Calculate the total score by the facility
         total_score = rowSums(across(ends_with("_score")), na.rm = TRUE),
         # Calculate the percentage score
         percentage_score = round(100 * total_score / total_available_points, digits = 2)
         )

hts_documentation_score <- hts_documentation_TA %>%
  select(ip_name, state, lga, facilityname, datim_id, number_of_areas_assessed, total_available_points, total_score) %>%
  # Rename some columns
  rename(l_g_a = lga,
         facility_name = facilityname)

# Add the prefix 'hts_doc_'
hts_documentation_score <- hts_documentation_score %>%
  rename_with(.cols = number_of_areas_assessed:total_score, .fn = ~ paste0("hts_doc_", .x))

