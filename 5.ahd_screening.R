# CD4 UPTAKE FOR TX_NEW
# Exclude archived results from the analysis
cd4_result_mod_new <- cd4_result_mod %>%
  filter(archived == 0)

tx_new_cd4 <- left_join(tx_new, cd4_result_mod_new, by = c("uniquepersonuuid" = "patient_id")) %>%
  # Exclude the irrelevant columns
  select(-c(ndr_patient_identifier, datim_id.y, state.y, lga.y, ip_name.y, facility_id, facility_name, lab_order_id))

# Remove ".x" from some variable names
names(tx_new_cd4) <- gsub("\\.x$", "", names(tx_new_cd4))

tx_new_cd4 <- tx_new_cd4 %>%
  # Sort the data using the ndr_patient_identifier
  arrange(ndrpatientidentifier) %>%
  mutate(date_sample_collected = ifelse(date_sample_collected == "", laboratory_order_date, date_sample_collected),
         duration_days_before_sample_collection = time_length(difftime(as.Date(date_sample_collected), as.Date(artstartdate)), "days"),
         result_status = ifelse(between(duration_days_before_sample_collection, -30, 30), "valid", "invalid"),
         less_than_5_years = ifelse(age_at_art_start < 5, "yes", "no"),
         eligible_for_cd4 = ifelse(age_at_art_start >= 5, "yes", "no")
         ) %>%
  # Select the relevant columns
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
         dateofregistration,
         dateofenrollment,
         artstartdate,
         enrollmentsetting,
         test,
         laboratory_order_date,
         indication,
         date_sample_collected,
         result,
         date_result_reported,
         result_mod,
         ahd,
         duration_days_before_sample_collection,
         result_status, 
         art_period,
         Index, 
         period_id,
         period_definition
         )

# Exclude the duplicate tests and results
# Step 1: Assign initial rank
tx_new_cd4 <- tx_new_cd4 %>%
  arrange(ndrpatientidentifier, date_sample_collected) %>% # Ensure ascending order
  group_by(ndrpatientidentifier) %>%
  mutate(date_sample_collected = as.Date(date_sample_collected),
         rank = rank(date_sample_collected, ties.method = "first")
         ) %>%
  ungroup()

# Step 2: Create Unique Identifiers for each tied value
tx_new_cd4 <- tx_new_cd4 %>%
  group_by(uniquepersonuuid, date_sample_collected, result_mod, date_result_reported) %>%
  mutate(row_id = row_number()) %>%
  ungroup()

# Step 3: Remove one instance of tied values
tx_new_cd4 <- tx_new_cd4 %>%
  group_by(uniquepersonuuid, date_sample_collected, result_mod, date_result_reported) %>%
  filter(row_id == min(row_id)) %>% # Keeps only one instance of a tie
  ungroup() %>%
  select(-row_id)

# Step 4: Rank again
tx_new_cd4 <- tx_new_cd4 %>%
  arrange(ndrpatientidentifier, date_sample_collected) %>% # Ensure ascending order
  group_by(ndrpatientidentifier) %>%
  mutate(rank = rank(date_sample_collected, ties.method = "first")) %>%
  ungroup() %>%
  # Introduce new columns
  mutate(eligible_for_cd4_test = ifelse(age_at_art_start >= 5, "yes", "no"),
         eligible_with_cd4_test_done = ifelse(eligible_for_cd4_test == "yes" & (result_status == "valid") & (result_mod %in% c(">=200", "<200")), "yes", "no"),
         tx_new_with_cd4_less_than_200 = ifelse(eligible_with_cd4_test_done == "yes" & result_mod == "<200", "yes", "no"),
         diagnosed_with_ahd = case_when(age_at_art_start < 5 ~ "yes",
                                        tx_new_with_cd4_less_than_200 == "yes" ~ "yes",
                                        TRUE ~ "no"
                                        )
         )

# Export this line list in Excel
write.xlsx(tx_new_cd4, "cd4_test_uptake_08-08-2025.xlsx", sheetName = "line_list")


# Summarize the findings
# a. By Facility
tx_new_cd4_agg <- tx_new_cd4 %>%
  group_by(ip_name, state, lga, facilityname, datim_id) %>%
  summarise(tx_new = n_distinct(ndrpatientidentifier),
            tx_new_less_than_5 = n_distinct(ndrpatientidentifier[age_at_art_start < 5 & !is.na(age_at_art_start)]),
            eligible_for_cd4_test = n_distinct(ndrpatientidentifier[eligible_for_cd4_test == "yes"]),
            eligible_with_cd4_test_done = n_distinct(ndrpatientidentifier[eligible_with_cd4_test_done == "yes"]),
            tx_new_with_cd4_less_than_200 = n_distinct(ndrpatientidentifier[tx_new_with_cd4_less_than_200 == "yes"]),
            diagnosed_with_ahd = n_distinct(ndrpatientidentifier[diagnosed_with_ahd == "yes"])
            ) %>%
  ungroup() %>%
  # Calculate the cd4 uptake and include the weighted scores
  mutate(
    cd4_uptake = 
      case_when(
        # a. No client with CD4 test done
        eligible_with_cd4_test_done == 0 ~ 0,
        # b. CD4 was conducted for some clients
        eligible_with_cd4_test_done >= 1 ~ round(100 * eligible_with_cd4_test_done / eligible_for_cd4_test, digits = 1),
        # Others
        TRUE ~ NA
        ),
    cd4_uptake_score = 
      case_when(
        cd4_uptake == 0 ~ 0,
        cd4_uptake < 5 ~ 0.5,
        cd4_uptake < 10 ~ 1,
        cd4_uptake < 15 ~ 1.5,
        cd4_uptake < 20 ~ 2,
        cd4_uptake < 25 ~ 2.5,
        cd4_uptake < 30 ~ 3,
        cd4_uptake < 35 ~ 3.5,
        cd4_uptake < 40 ~ 4,
        cd4_uptake < 45 ~ 4.5,
        cd4_uptake < 50 ~ 5,
        cd4_uptake < 55 ~ 5.5,
        cd4_uptake < 60 ~ 6,
        cd4_uptake < 65 ~ 6.5,
        cd4_uptake < 70 ~ 7,
        cd4_uptake < 75 ~ 7.5,
        cd4_uptake < 80 ~ 8,
        cd4_uptake < 85 ~ 8.5,
        cd4_uptake < 90 ~ 9,
        cd4_uptake < 95 ~ 9.5,
        cd4_uptake >= 95 ~ 10,
        TRUE ~ NA
        )
    ) %>%
  relocate(c(cd4_uptake, cd4_uptake_score), .after = eligible_with_cd4_test_done) %>%
  # Rename some variables
  rename(l_g_a = lga,
         facility_name = facilityname
         )

# b. Facility and ART period
tx_new_cd4_agg_new <- tx_new_cd4 %>%
  group_by(state, lga, facilityname, datim_id, Index, period_id, period_definition) %>%
  summarise(tx_new = n_distinct(ndrpatientidentifier),
            tx_new_less_than_5 = n_distinct(ndrpatientidentifier[age_at_art_start < 5]),
            eligible_for_cd4_test = n_distinct(ndrpatientidentifier[eligible_for_cd4_test == "yes"]),
            eligible_with_cd4_test_done = n_distinct(ndrpatientidentifier[eligible_with_cd4_test_done == "yes"]),
            tx_new_with_cd4_less_than_200 = n_distinct(ndrpatientidentifier[tx_new_with_cd4_less_than_200 == "yes"]),
            diagnosed_with_ahd = n_distinct(ndrpatientidentifier[diagnosed_with_ahd == "yes"])
            ) %>%
  ungroup() %>%
  # Calculate the cd4 uptake and include the weighted scores
  mutate(
    cd4_uptake = 
      case_when(
        # a. No client with CD4 test done
        eligible_with_cd4_test_done == 0 ~ 0,
        # b. CD4 was conducted for some clients
        eligible_with_cd4_test_done >= 1 ~ round(100 * eligible_with_cd4_test_done / eligible_for_cd4_test, digits = 1),
        # c. Others
        TRUE ~ NA
        ),
    cd4_uptake_score = 
      case_when(
        cd4_uptake == 0 ~ 0,
        cd4_uptake < 5 ~ 0.5,
        cd4_uptake < 10 ~ 1,
        cd4_uptake < 15 ~ 1.5,
        cd4_uptake < 20 ~ 2,
        cd4_uptake < 25 ~ 2.5,
        cd4_uptake < 30 ~ 3,
        cd4_uptake < 35 ~ 3.5,
        cd4_uptake < 40 ~ 4,
        cd4_uptake < 45 ~ 4.5,
        cd4_uptake < 50 ~ 5,
        cd4_uptake < 55 ~ 5.5,
        cd4_uptake < 60 ~ 6,
        cd4_uptake < 65 ~ 6.5,
        cd4_uptake < 70 ~ 7,
        cd4_uptake < 75 ~ 7.5,
        cd4_uptake < 80 ~ 8,
        cd4_uptake < 85 ~ 8.5,
        cd4_uptake < 90 ~ 9,
        cd4_uptake < 95 ~ 9.5,
        cd4_uptake >= 95 ~ 10,
        TRUE ~ NA_real_
        )
    ) %>%
  relocate(c(cd4_uptake, cd4_uptake_score), .after = eligible_with_cd4_test_done) %>%
  # Rename some variables
  rename(l_g_a = lga,
         facility_name = facilityname)

# Include the summarized data to the same workbook
# i. Load the existing workbook
wb <- loadWorkbook("cd4_test_uptake_08-08-2025.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "summary")
addWorksheet(wb, "period")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "summary", x = tx_new_cd4_agg)
writeData(wb, sheet = "period", x = tx_new_cd4_agg_new)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "cd4_test_uptake_08-08-2025.xlsx", overwrite = TRUE)


# OI SCREENING FOR AHD CLIENTS
# INTRODUCTION:
# This assessment domain evaluates the implementation and coverage of Tuberculosis (TB) and Cryptococcal Antigen (CrAg) 
# diagnostic testing among individuals identified with Advanced HIV Disease (AHD), as determined by CD4 cell count testing.
# The focus is on quantifying the uptake of TB and CrAg diagnostics as part of the AHD care package to facilitate early detection and management of opportunistic infections.

# Get the line list of the clients with AHD (cd4 < 200 and children less than 5 years)
tx_new_ahd <- tx_new_cd4 %>%
  filter(diagnosed_with_ahd == "yes") %>%
  # Exclude irrelevant columns
  select(-c(indication, rank)) %>%
  # Rename some variables
  rename(facility_name = facilityname,
         patient_id = uniquepersonuuid,
         ndr_patient_identifier = ndrpatientidentifier)

# Summarize the data
# a. By Facility
tx_new_ahd_agg <- tx_new_ahd %>%
  group_by(ip_name, state, lga, facility_name, datim_id) %>%
  summarise(diagnosed_with_ahd = n_distinct(ndr_patient_identifier[diagnosed_with_ahd == "yes"])) %>%
  ungroup()

# b. By Period
tx_new_ahd_agg_new <- tx_new_ahd %>%
  group_by(ip_name, state, lga, facility_name, datim_id, Index, period_id, period_definition) %>%
  summarise(diagnosed_with_ahd = n_distinct(ndr_patient_identifier[diagnosed_with_ahd == "yes"])) %>%
  ungroup()

# TB DIAGNOSTICS AND TREATMENT
# This domain centers on three critical components of TB care: 
# i. Uptake of TB Diagnostic Services
# ii. Initiation of Anti-TB Treatment (Anti-Koch’s Therapy)
# iii. Monitoring and Completion of TB Treatment

# a. Exclude the archived results from the tb test report
tb_test_result_mod_new <- tb_test_result_mod %>%
  filter(archived == 0)

# b Identify the valid TB test results for the clients, that is, tests carried out within 30 days of ART initiation
tx_new_tb_diag <- left_join(tx_new_ahd, tb_test_result_mod_new, by = c("facility_name", "datim_id", "patient_id", "ndr_patient_identifier")) %>%
  # Sort the data using the ndr_patient_identifier
  arrange(ndr_patient_identifier) %>%
  mutate(date_sample_collected.y = ifelse(date_sample_collected.y == "", laboratory_order_date.y, date_sample_collected.y),
         duration_days_before_sample_collection = time_length(difftime(as.Date(date_sample_collected.y), as.Date(artstartdate)), "days"),
         result_status = ifelse(between(duration_days_before_sample_collection, -30, 30), "valid", "invalid")
         ) %>%
  # Exclude irrelevant variables
  select(-c(ip_name.y, state.y, archived, lga.y, facility_id, viral_load_indication, lab_order_id, indication)) %>%
  # Exclude the invalid results and those results that cannot be mapped
  filter(result_status != "invalid") %>%
  mutate(code = paste(test.y, result.y, sep = "_"))

# c. Map the results and the TB diagnostic methods accurately
tx_new_tb_diag <- left_join(tx_new_tb_diag, tb_result_map_doc, by = "code") 

# d.  Exclude the results that cannot be mapped
tx_new_tb_diag_new <- tx_new_tb_diag %>%
  filter(comments != "Cannot be mapped" | is.na(comments),
         !is.na(new_result) | new_result != "") %>%
  mutate(new_result = ifelse(status == "valid", result, new_result),
         # Re-map the TB diagnostic test types
         test_new = case_when(test.y %in% c("TB-LAM", "LF-LAM", "TB LF LAM") ~ "TB-LAM",
                              test.y %in% c("AFB smear microscopy", "Sputum Smear") ~ "Sputum Smear Microscopy",
                              TRUE ~ test.y
                              ),
         # Interpret the diagnostic test results to identify clients who have been diagnosed with tuberculosis (TB)
         tb_diagnosed = case_when(new_result %in% c("Positive", 
                                                    "Suggestive of TB", 
                                                    "MTB detected RIF resistance not detected", 
                                                    "MTB detetcted RR not detected", 
                                                    "MTB detected RR detected", 
                                                    "MTB trace  RR indeterminate",
                                                    "MTB detected") ~ "yes",
                                  new_result %in% c("Negative",
                                                    "Not suggestive of TB",
                                                    "MTB not detected") ~ "no",
                                  TRUE ~ "unknown"
                                  )
         )

# e. Rank the test results for clients with multiple tests
# Step 1: Assign initial rank
tx_new_tb_diag_new <- tx_new_tb_diag_new %>%
    arrange(ndr_patient_identifier, date_sample_collected.y) %>% # Ensure ascending order
  group_by(ndr_patient_identifier) %>%
  mutate(date_sample_collected.y = as.Date(date_sample_collected.y),
         rank = rank(date_sample_collected.y, ties.method = "first")
         ) %>%
  ungroup()

# Step 2: Create Unique Identifiers for each tied value
tx_new_tb_diag_new <- tx_new_tb_diag_new %>%
  group_by(patient_id, date_sample_collected.y, new_result, date_result_reported.y) %>%
  mutate(row_id = row_number()) %>%
  ungroup()

# Step 3: Remove one instance of tied values
tx_new_tb_diag_new <- tx_new_tb_diag_new %>%
  group_by(patient_id, date_sample_collected.y, new_result, date_result_reported.y) %>%
  filter(row_id == min(row_id)) %>% # Keeps only one instance of a tie
  ungroup() %>%
  select(-row_id)

# Step 4: Rank the results again
tx_new_tb_diag_new <- tx_new_tb_diag_new %>%
  arrange(ndr_patient_identifier, date_sample_collected.y) %>% # Ensure ascending order
  group_by(ndr_patient_identifier) %>%
  mutate(rank = rank(date_sample_collected.y, ties.method = "first")) %>%
  # Rename some variables
  rename(state = state.x,
         l_g_a = lga.x)


# f. How many clients diagnosed with TB were initiated on Anti-Koch's therapy
tx_new_extract <- tx_new %>%
  # Select only the relevant columns
  select(ip_name,
         state,
         lga,
         facilityname,
         datim_id,
         uniquepersonuuid,
         ndrpatientidentifier,
         tbtreatmentstartdate,
         tbtreatmenttype,
         tbcompletiondate,
         tbtreatmentoutcome
         # art_period,
         # Index,
         # period_id,
         # period_definition
         ) %>%
  # Rename some variables
  rename(l_g_a = lga,
         facility_name = facilityname,
         patient_id = uniquepersonuuid,
         ndr_patient_identifier = ndrpatientidentifier
         )

# Join the tx_new_extract and tx_new_tb_diag_new tables
tx_new_tb_diag_new <- left_join(tx_new_tb_diag_new, 
                                tx_new_extract, 
                                by = c("state", 
                                       "l_g_a", 
                                       "facility_name", 
                                       "datim_id", 
                                       "patient_id", 
                                       "ndr_patient_identifier"
                                       )
                                )


# Identify the clients diagnosed with TB and initiated on Anti-Koch's therapy
tx_new_tb_diag_new_mod <- tx_new_tb_diag_new %>%
  mutate(
    # Identify clients who were tested for tb
    tested_for_tb = ifelse((!(is.na(test_new) | test_new == "")) & 
                             !(is.na(new_result) | new_result == "") &
                             (date_sample_collected.y >= date_result_reported.x) &
                             (date_result_reported.y >= date_sample_collected.y),
                           "yes", "no"),
    # Identify clients who were tested for tb and diagnosed with TB
    diagnosed_with_tb = ifelse(tested_for_tb == "yes" & 
                                 tb_diagnosed == "yes", 
                               "yes", "no"
                               ),
    # Identify clients who underwent TB diagnostic evaluation using the GeneXpert test
    tested_with_gene_xpert = ifelse(tested_for_tb == "yes" & 
                                      test_new == "Gene Xpert", 
                                    "yes", "no"
                                    ),
    # Identify the clients that were diagnosed with TB and initiated on Anti-Koch's treatment
    tb_treatment_initiated = ifelse((tested_for_tb == "yes") & 
                                      (diagnosed_with_tb == "yes") & 
                                      !(is.na(tbtreatmentstartdate) | tbtreatmentstartdate == "") &
                                      (tbtreatmentstartdate >= date_result_reported.y),
                                    "yes", "no"
                                    ),
    # Identify the clients that were tested with GeneXpert Test before initiation of TB Treatment
    tb_treatment_initiated_with_gene_xpert = ifelse((tb_treatment_initiated == "yes") & 
                                                      (tested_with_gene_xpert == "yes"),
                                                    "yes", "no"
                                                    ),
    # Calculate how long it took for the initiation of treatment after a diagnosis of TB was made
    time_to_initiation_of_treatment_in_days = 
      ifelse(tb_treatment_initiated == "yes",
             time_length(difftime(as.Date(tbtreatmentstartdate), 
                                  as.Date(date_result_reported.y)),
                         "days"),
             NA_real_
             ),
    # Identify the clients that completed TB treatment
    tb_treatment_success = 
      ifelse(
        (tb_treatment_initiated == "yes" & 
           (tbtreatmentoutcome %in% c("Treatment completed", "Treatment success", "Cured")) &
           !(tbcompletiondate == "" | is.na(tbcompletiondate)) &   
           (tbcompletiondate > tbtreatmentstartdate) &
           tbcompletiondate <= max_lastpickupdate # This excludes future dates
         ), "yes", "no"
        ),
    # Identify clients with a TB treatment outcome
    tb_treatment_outcome = 
      ifelse(
        (tb_treatment_initiated == "yes") &
          (tbtreatmentoutcome %in% c("Treatment completed", 
                                     "Cured", 
                                     "Treatment success", 
                                     "Treatment failed", 
                                     "Not evaluated", 
                                     "Lost to follow-up",
                                     "Died")) &
          !(tbcompletiondate == "" | is.na(tbcompletiondate)) &
          (tbcompletiondate > tbtreatmentstartdate) &
          (tbcompletiondate <= max_lastpickupdate), # This excludes future dates
        "yes", "no"
        ),
    # Flag clients with TB treatment completion dates that are in the future
    future_tb_completion_date = 
      ifelse(
        (tb_treatment_initiated == "yes" &
           (tbtreatmentoutcome %in% c("Treatment completed", 
                                      "Cured", 
                                      "Treatment success", 
                                      "Treatment failed", 
                                      "Not evaluated", 
                                      "Lost to follow-up",
                                      "Died")) &
           !(tbcompletiondate == "" | is.na(tbcompletiondate)) &
           (tbcompletiondate > max_lastpickupdate)), 
        "yes", "no"
        ),
    # Calculate the duration on TB treatment for those clients that initiated Anti-Koch's treatment
    duration_of_tb_treatment_in_days = 
      ifelse(
        tb_treatment_success == "yes",
        time_length(
          difftime(
            as.Date(tbcompletiondate),
            as.Date(tbtreatmentstartdate)),
          "days"),
        NA_real_
        )
    )

# Export this line list in Excel
write.xlsx(tx_new_tb_diag_new_mod, "ahd_tb_diagnosis_and_treatment_08-08-2025.xlsx", sheetName = "line_list")


# Summarize your findings
# a. Facility
tx_new_tb_diag_agg <- tx_new_tb_diag_new_mod %>%
  group_by(ip_name.x, state, l_g_a, facility_name, datim_id) %>%
  summarise(tested_for_tb = n_distinct(ndr_patient_identifier[tested_for_tb == "yes" & !is.na(ndr_patient_identifier)]),
            tb_diagnosed = n_distinct(ndr_patient_identifier[diagnosed_with_tb == "yes" & !is.na(ndr_patient_identifier)]),
            tb_treatment_initiated = n_distinct(ndr_patient_identifier[tb_treatment_initiated == "yes" & !is.na(ndr_patient_identifier)]),
            tb_treatment_initiated_with_gene_xpert = n_distinct(ndr_patient_identifier[tb_treatment_initiated_with_gene_xpert == "yes"]),
            tb_treatment_outcomes = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & !is.na(ndr_patient_identifier)]),
            tb_treatment_success = n_distinct(ndr_patient_identifier[tb_treatment_success == "yes" & !is.na(ndr_patient_identifier)]),
            tb_treatment_failed = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & tbtreatmentoutcome == "Treatment failed"]),
            `tb_treatment_outcome: died` = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & tbtreatmentoutcome == "Died"]),
            `tb_treatment_outcome: LTFU` = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & tbtreatmentoutcome == "Lost to follow-up"]),
            `tb_treatment_outcome: cured` = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & tbtreatmentoutcome == "Cured"]),
            `tb_treatment_outcome: not_evaluated` = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & tbtreatmentoutcome == "Not evaluated"]),
            # Time to treatment initiation
            min_time_to_treatment_initiation = min(time_to_initiation_of_treatment_in_days, na.rm = TRUE),
            q1_time_to_treatment_initiation = quantile(time_to_initiation_of_treatment_in_days, 0.25, na.rm = TRUE),
            mean_time_to_treatment_initiation = mean(time_to_initiation_of_treatment_in_days, na.rm = TRUE),
            median_time_to_treatment_initiation = median(time_to_initiation_of_treatment_in_days, na.rm = TRUE),
            q3_time_to_treatment_initiation = quantile(time_to_initiation_of_treatment_in_days, 0.75, na.rm = TRUE),
            max_time_to_treatment_initiation = max(time_to_initiation_of_treatment_in_days, na.rm = TRUE),
            # Duration of TB treatment
            min_duration_of_tb_treatment = min(duration_of_tb_treatment_in_days, na.rm = TRUE),
            q1_duration_of_tb_treatment = quantile(duration_of_tb_treatment_in_days, 0.25, na.rm = TRUE),
            mean_duration_of_tb_treatment = mean(duration_of_tb_treatment_in_days, na.rm = TRUE),
            median_duration_of_tb_treatment = median(duration_of_tb_treatment_in_days, na.rm = TRUE),
            q3_duration_of_tb_treatment = quantile(duration_of_tb_treatment_in_days, 0.75, na.rm = TRUE),
            max_duration_of_tb_treatment = max(duration_of_tb_treatment_in_days, na.rm = TRUE)
            ) %>%
  ungroup() %>%
  # Calculate the tb_treatment_initiation_rate, tb_treatment_completion_rate and their weights 
  mutate(
    tb_treatment_initiation_rate = 
      case_when(
        # Case 1: No client initiated on TB treatment
        tb_treatment_initiated == 0 ~ 0,
        # Case 2: Where there are clients diagnosed with TB and initiated on TB treatment
        tb_treatment_initiated >= 1 ~ round(100 * tb_treatment_initiated / tb_diagnosed, digits = 1),
        # Case 3: Others
        TRUE ~ NA
        ),
    tb_treatment_initiation_rate_score = 
      case_when(
        tb_treatment_initiation_rate == 0 ~ 0,
        tb_treatment_initiation_rate < 5 ~ 0.5,
        tb_treatment_initiation_rate < 10 ~ 1,
        tb_treatment_initiation_rate < 15 ~ 1.5,
        tb_treatment_initiation_rate < 20 ~ 2,
        tb_treatment_initiation_rate < 25 ~ 2.5,
        tb_treatment_initiation_rate < 30 ~ 3,
        tb_treatment_initiation_rate < 35 ~ 3.5,
        tb_treatment_initiation_rate < 40 ~ 4,
        tb_treatment_initiation_rate < 45 ~ 4.5,
        tb_treatment_initiation_rate < 50 ~ 5,
        tb_treatment_initiation_rate < 55 ~ 5.5,
        tb_treatment_initiation_rate < 60 ~ 6,
        tb_treatment_initiation_rate < 65 ~ 6.5,
        tb_treatment_initiation_rate < 70 ~ 7,
        tb_treatment_initiation_rate < 75 ~ 7.5,
        tb_treatment_initiation_rate < 80 ~ 8,
        tb_treatment_initiation_rate < 85 ~ 8.5,
        tb_treatment_initiation_rate < 90 ~ 9,
        tb_treatment_initiation_rate < 95 ~ 9.5,
        tb_treatment_initiation_rate >= 95 ~ 10,
        TRUE ~ NA
        ),
    genexpert_test_coverage_among_tb_treated_clients = 
      case_when(
        # a. No client received Genexpert test
        tb_treatment_initiated_with_gene_xpert == 0 ~ 0,
        # b. There are clients who received GeneXpert Test for TB
        tb_treatment_initiated_with_gene_xpert >= 1 ~ round(100 * tb_treatment_initiated_with_gene_xpert / tb_treatment_initiated, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    genexpert_test_coverage_among_tb_treated_clients_score = 
      case_when(
        genexpert_test_coverage_among_tb_treated_clients == 0 ~ 0,
        genexpert_test_coverage_among_tb_treated_clients < 5 ~ 0.5,
        genexpert_test_coverage_among_tb_treated_clients < 10 ~ 1,
        genexpert_test_coverage_among_tb_treated_clients < 15 ~ 1.5,
        genexpert_test_coverage_among_tb_treated_clients < 20 ~ 2,
        genexpert_test_coverage_among_tb_treated_clients < 25 ~ 2.5,
        genexpert_test_coverage_among_tb_treated_clients < 30 ~ 3,
        genexpert_test_coverage_among_tb_treated_clients < 35 ~ 3.5,
        genexpert_test_coverage_among_tb_treated_clients < 40 ~ 4,
        genexpert_test_coverage_among_tb_treated_clients < 45 ~ 4.5,
        genexpert_test_coverage_among_tb_treated_clients < 50 ~ 5,
        genexpert_test_coverage_among_tb_treated_clients < 55 ~ 5.5,
        genexpert_test_coverage_among_tb_treated_clients < 60 ~ 6,
        genexpert_test_coverage_among_tb_treated_clients < 65 ~ 6.5,
        genexpert_test_coverage_among_tb_treated_clients < 70 ~ 7,
        genexpert_test_coverage_among_tb_treated_clients < 75 ~ 7.5,
        genexpert_test_coverage_among_tb_treated_clients < 80 ~ 8,
        genexpert_test_coverage_among_tb_treated_clients < 85 ~ 8.5,
        genexpert_test_coverage_among_tb_treated_clients < 90 ~ 9,
        genexpert_test_coverage_among_tb_treated_clients < 95 ~ 9.5,
        genexpert_test_coverage_among_tb_treated_clients >= 95 ~ 10,
        TRUE ~ NA
        ),
    tb_treatment_success_rate = 
      case_when(
        # a. TB treatment success = 0
        tb_treatment_success == 0 ~ 0,
        # b. TB treatment success >= 1
        tb_treatment_success >= 1 ~ round(100 * tb_treatment_success / tb_treatment_outcomes, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    tb_treatment_success_rate_score = 
      case_when(
        tb_treatment_success_rate == 0 ~ 0,
        tb_treatment_success_rate < 5 ~ 0.5,
        tb_treatment_success_rate < 10 ~ 1,
        tb_treatment_success_rate < 15 ~ 1.5,
        tb_treatment_success_rate < 20 ~ 2,
        tb_treatment_success_rate < 25 ~ 2.5,
        tb_treatment_success_rate < 30 ~ 3,
        tb_treatment_success_rate < 35 ~ 3.5,
        tb_treatment_success_rate < 40 ~ 4,
        tb_treatment_success_rate < 45 ~ 4.5,
        tb_treatment_success_rate < 50 ~ 5,
        tb_treatment_success_rate < 55 ~ 5.5,
        tb_treatment_success_rate < 60 ~ 6,
        tb_treatment_success_rate < 65 ~ 6.5,
        tb_treatment_success_rate < 70 ~ 7,
        tb_treatment_success_rate < 75 ~ 7.5,
        tb_treatment_success_rate < 80 ~ 8,
        tb_treatment_success_rate < 85 ~ 8.5,
        tb_treatment_success_rate < 90 ~ 9,
        tb_treatment_success_rate < 95 ~ 9.5,
        tb_treatment_success_rate >= 95 ~ 10,
        TRUE ~ NA
        ),
    tb_treatment_cure_rate = 
      case_when(
        # a. TB treatment outcome: cured = 0
        `tb_treatment_outcome: cured` == 0 ~ 0,
        # b. There are facilities with recorded TB treatment successes among the reported TB treatment outcomes
        `tb_treatment_outcome: cured` >= 1 ~ round(100 * `tb_treatment_outcome: cured` / tb_treatment_outcomes, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    tb_treatment_cure_rate_score = 
      case_when(
        tb_treatment_cure_rate == 0 ~ 0,
        tb_treatment_cure_rate < 5 ~ 0.5,
        tb_treatment_cure_rate < 10 ~ 1,
        tb_treatment_cure_rate < 15 ~ 1.5,
        tb_treatment_cure_rate < 20 ~ 2,
        tb_treatment_cure_rate < 25 ~ 2.5,
        tb_treatment_cure_rate < 30 ~ 3,
        tb_treatment_cure_rate < 35 ~ 3.5,
        tb_treatment_cure_rate < 40 ~ 4,
        tb_treatment_cure_rate < 45 ~ 4.5,
        tb_treatment_cure_rate < 50 ~ 5,
        tb_treatment_cure_rate < 55 ~ 5.5,
        tb_treatment_cure_rate < 60 ~ 6,
        tb_treatment_cure_rate < 65 ~ 6.5,
        tb_treatment_cure_rate < 70 ~ 7,
        tb_treatment_cure_rate < 75 ~ 7.5,
        tb_treatment_cure_rate < 80 ~ 8,
        tb_treatment_cure_rate < 85 ~ 8.5,
        tb_treatment_cure_rate < 90 ~ 9,
        tb_treatment_cure_rate < 95 ~ 9.5,
        tb_treatment_cure_rate >= 95 ~ 10,
        TRUE ~ NA
        ),
    tb_treatment_failure_rate = 
      case_when(
        # a. tb_treatment_outcome: cured = 0
        tb_treatment_failed == 0 ~ 0,
        # b. There are facilities with recorded TB treatment successes among the reported tb treatment outcomes
        tb_treatment_failed >= 1 ~ round(100 * tb_treatment_failed / tb_treatment_outcomes, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    tb_treatment_failure_rate_score = 
      case_when(
        tb_treatment_failure_rate < 5 ~ 10,
        tb_treatment_failure_rate < 10 ~ 9.5,
        tb_treatment_failure_rate < 15 ~ 9,
        tb_treatment_failure_rate < 20 ~ 8.5,
        tb_treatment_failure_rate < 25 ~ 8,
        tb_treatment_failure_rate < 30 ~ 7.5,
        tb_treatment_failure_rate < 35 ~ 7,
        tb_treatment_failure_rate < 40 ~ 6.5,
        tb_treatment_failure_rate < 45 ~ 6,
        tb_treatment_failure_rate < 50 ~ 5.5,
        tb_treatment_failure_rate < 55 ~ 5.0,
        tb_treatment_failure_rate < 60 ~ 4.5,
        tb_treatment_failure_rate < 65 ~ 4,
        tb_treatment_failure_rate < 70 ~ 3.5,
        tb_treatment_failure_rate < 75 ~ 3,
        tb_treatment_failure_rate < 80 ~ 2.5,
        tb_treatment_failure_rate < 85 ~ 2,
        tb_treatment_failure_rate < 90 ~ 1.5,
        tb_treatment_failure_rate < 95 ~ 1,
        tb_treatment_failure_rate >= 95 ~ 0.5,
        TRUE ~ NA
        ),
    death_rate = 
      case_when(
        # a. tb_treatment_outcome: cured = 0
        `tb_treatment_outcome: died` == 0 ~ 0,
        # b. There are facilities with recorded tb treatment successes among the reported tb treatment outcomes
        `tb_treatment_outcome: died` >= 1 ~ round(100 * `tb_treatment_outcome: died` / tb_treatment_outcomes, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    death_rate_score = 
      case_when(
        death_rate < 5 ~ 10,
        death_rate < 10 ~ 9.5,
        death_rate < 15 ~ 9,
        death_rate < 20 ~ 8.5,
        death_rate < 25 ~ 8,
        death_rate < 30 ~ 7.5,
        death_rate < 35 ~ 7,
        death_rate < 40 ~ 6.5,
        death_rate < 45 ~ 6,
        death_rate < 50 ~ 5.5,
        death_rate < 55 ~ 5,
        death_rate < 60 ~ 4.5,
        death_rate < 65 ~ 4,
        death_rate < 70 ~ 3.5,
        death_rate < 75 ~ 3,
        death_rate < 80 ~ 2.5,
        death_rate < 85 ~ 2,
        death_rate < 90 ~ 1.5,
        death_rate < 95 ~ 1,
        death_rate >= 95 ~ 0.5,
        TRUE ~ NA
        ),
    ltfu_rate = 
      case_when(
        # a. tb_treatment_outcome: cured = 0
        `tb_treatment_outcome: LTFU` == 0 ~ 0,
        # b. There are facilities with recorded tb treatment successes among the reported tb treatment outcomes
        `tb_treatment_outcome: LTFU` >= 1 ~ round(100 * `tb_treatment_outcome: LTFU` / tb_treatment_outcomes, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    ltfu_rate_score = 
      case_when(
        ltfu_rate < 5 ~ 10,
        ltfu_rate < 10 ~ 9.5,
        ltfu_rate < 15 ~ 9,
        ltfu_rate < 20 ~ 8.5,
        ltfu_rate < 25 ~ 8,
        ltfu_rate < 30 ~ 7.5,
        ltfu_rate < 35 ~ 7,
        ltfu_rate < 40 ~ 6.5,
        ltfu_rate < 45 ~ 6,
        ltfu_rate < 50 ~ 5.5,
        ltfu_rate < 55 ~ 5,
        ltfu_rate < 60 ~ 4.5,
        ltfu_rate < 65 ~ 4,
        ltfu_rate < 70 ~ 3.5,
        ltfu_rate < 75 ~ 3,
        ltfu_rate < 80 ~ 2.5,
        ltfu_rate < 85 ~ 2,
        ltfu_rate < 90 ~ 1.5,
        ltfu_rate < 95 ~ 1,
        ltfu_rate >= 95 ~ 0.5,
        TRUE ~ NA
        )
    ) %>%
  # Rename some variables
  rename(ip_name = ip_name.x)

# b. Facility and Period
tx_new_tb_diag_agg_new <- tx_new_tb_diag_new_mod %>%
  group_by(state, l_g_a, facility_name, datim_id, Index, period_id, period_definition) %>%
  summarise(tested_for_tb = n_distinct(ndr_patient_identifier[tested_for_tb == "yes" & !is.na(ndr_patient_identifier)]),
            tb_diagnosed = n_distinct(ndr_patient_identifier[diagnosed_with_tb == "yes" & !is.na(ndr_patient_identifier)]),
            tb_treatment_initiated = n_distinct(ndr_patient_identifier[tb_treatment_initiated == "yes" & !is.na(ndr_patient_identifier)]),
            tb_treatment_initiated_with_gene_xpert = n_distinct(ndr_patient_identifier[tb_treatment_initiated_with_gene_xpert == "yes"]),
            tb_treatment_outcomes = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & !is.na(ndr_patient_identifier)]),
            tb_treatment_success = n_distinct(ndr_patient_identifier[tb_treatment_success == "yes" & !is.na(ndr_patient_identifier)]),
            tb_treatment_failed = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & tbtreatmentoutcome == "Treatment failed"]),
            `tb_treatment_outcome: died` = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & tbtreatmentoutcome == "Died"]),
            `tb_treatment_outcome: LTFU` = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & tbtreatmentoutcome == "Lost to follow-up"]),
            `tb_treatment_outcome: cured` = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & tbtreatmentoutcome == "Cured"]),
            `tb_treatment_outcome: not_evaluated` = n_distinct(ndr_patient_identifier[tb_treatment_outcome == "yes" & tbtreatmentoutcome == "Not evaluated"]),
            # Time to treatment initiation
            min_time_to_treatment_initiation = min(time_to_initiation_of_treatment_in_days, na.rm = TRUE),
            q1_time_to_treatment_initiation = quantile(time_to_initiation_of_treatment_in_days, 0.25, na.rm = TRUE),
            mean_time_to_treatment_initiation = mean(time_to_initiation_of_treatment_in_days, na.rm = TRUE),
            median_time_to_treatment_initiation = median(time_to_initiation_of_treatment_in_days, na.rm = TRUE),
            q3_time_to_treatment_initiation = quantile(time_to_initiation_of_treatment_in_days, 0.75, na.rm = TRUE),
            max_time_to_treatment_initiation = max(time_to_initiation_of_treatment_in_days, na.rm = TRUE),
            # Duration of TB treatment
            min_duration_of_tb_treatment = min(duration_of_tb_treatment_in_days, na.rm = TRUE),
            q1_duration_of_tb_treatment = quantile(duration_of_tb_treatment_in_days, 0.25, na.rm = TRUE),
            mean_duration_of_tb_treatment = mean(duration_of_tb_treatment_in_days, na.rm = TRUE),
            median_duration_of_tb_treatment = median(duration_of_tb_treatment_in_days, na.rm = TRUE),
            q3_duration_of_tb_treatment = quantile(duration_of_tb_treatment_in_days, 0.75, na.rm = TRUE),
            max_duration_of_tb_treatment = max(duration_of_tb_treatment_in_days, na.rm = TRUE)
            ) %>%
  ungroup() %>%
  # Calculate the tb_treatment_initiation_rate, tb_treatment_completion_rate and their weights 
  mutate(
    tb_treatment_initiation_rate = 
      case_when(
        # Case 1: No client initiated on TB treatment
        tb_treatment_initiated == 0 ~ 0,
        # Case 2: Where there are clients diagnosed with TB and initiated on TB treatment
        tb_treatment_initiated >= 1 ~ round(100 * tb_treatment_initiated / tb_diagnosed, digits = 1),
        # Case 3: Others
        TRUE ~ NA
        ),
    tb_treatment_initiation_rate_score = 
      case_when(
        tb_treatment_initiation_rate == 0 ~ 0,
        tb_treatment_initiation_rate < 5 ~ 0.5,
        tb_treatment_initiation_rate < 10 ~ 1,
        tb_treatment_initiation_rate < 15 ~ 1.5,
        tb_treatment_initiation_rate < 20 ~ 2,
        tb_treatment_initiation_rate < 25 ~ 2.5,
        tb_treatment_initiation_rate < 30 ~ 3,
        tb_treatment_initiation_rate < 35 ~ 3.5,
        tb_treatment_initiation_rate < 40 ~ 4,
        tb_treatment_initiation_rate < 45 ~ 4.5,
        tb_treatment_initiation_rate < 50 ~ 5,
        tb_treatment_initiation_rate < 55 ~ 5.5,
        tb_treatment_initiation_rate < 60 ~ 6,
        tb_treatment_initiation_rate < 65 ~ 6.5,
        tb_treatment_initiation_rate < 70 ~ 7,
        tb_treatment_initiation_rate < 75 ~ 7.5,
        tb_treatment_initiation_rate < 80 ~ 8,
        tb_treatment_initiation_rate < 85 ~ 8.5,
        tb_treatment_initiation_rate < 90 ~ 9,
        tb_treatment_initiation_rate < 95 ~ 9.5,
        tb_treatment_initiation_rate >= 95 ~ 10,
        TRUE ~ NA
        ),
    genexpert_test_coverage_among_tb_treated_clients = 
      case_when(
        # a. No client received Genexpert test
        tb_treatment_initiated_with_gene_xpert == 0 ~ 0,
        # b. There are clients who received GeneXpert Test for TB
        tb_treatment_initiated_with_gene_xpert >= 1 ~ round(100 * tb_treatment_initiated_with_gene_xpert / tb_treatment_initiated, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    genexpert_test_coverage_among_tb_treated_clients_score = 
      case_when(
        genexpert_test_coverage_among_tb_treated_clients == 0 ~ 0,
        genexpert_test_coverage_among_tb_treated_clients < 5 ~ 0.5,
        genexpert_test_coverage_among_tb_treated_clients < 10 ~ 1,
        genexpert_test_coverage_among_tb_treated_clients < 15 ~ 1.5,
        genexpert_test_coverage_among_tb_treated_clients < 20 ~ 2,
        genexpert_test_coverage_among_tb_treated_clients < 25 ~ 2.5,
        genexpert_test_coverage_among_tb_treated_clients < 30 ~ 3,
        genexpert_test_coverage_among_tb_treated_clients < 35 ~ 3.5,
        genexpert_test_coverage_among_tb_treated_clients < 40 ~ 4,
        genexpert_test_coverage_among_tb_treated_clients < 45 ~ 4.5,
        genexpert_test_coverage_among_tb_treated_clients < 50 ~ 5,
        genexpert_test_coverage_among_tb_treated_clients < 55 ~ 5.5,
        genexpert_test_coverage_among_tb_treated_clients < 60 ~ 6,
        genexpert_test_coverage_among_tb_treated_clients < 65 ~ 6.5,
        genexpert_test_coverage_among_tb_treated_clients < 70 ~ 7,
        genexpert_test_coverage_among_tb_treated_clients < 75 ~ 7.5,
        genexpert_test_coverage_among_tb_treated_clients < 80 ~ 8,
        genexpert_test_coverage_among_tb_treated_clients < 85 ~ 8.5,
        genexpert_test_coverage_among_tb_treated_clients < 90 ~ 9,
        genexpert_test_coverage_among_tb_treated_clients < 95 ~ 9.5,
        genexpert_test_coverage_among_tb_treated_clients >= 95 ~ 10,
        TRUE ~ NA
        ),
    tb_treatment_success_rate = 
      case_when(
        # a. TB treatment success = 0
        tb_treatment_success == 0 ~ 0,
        # b. TB treatment success >= 1
        tb_treatment_success >= 1 ~ round(100 * tb_treatment_success / tb_treatment_outcomes, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    tb_treatment_success_rate_score = 
      case_when(
        tb_treatment_success_rate == 0 ~ 0,
        tb_treatment_success_rate < 5 ~ 0.5,
        tb_treatment_success_rate < 10 ~ 1,
        tb_treatment_success_rate < 15 ~ 1.5,
        tb_treatment_success_rate < 20 ~ 2,
        tb_treatment_success_rate < 25 ~ 2.5,
        tb_treatment_success_rate < 30 ~ 3,
        tb_treatment_success_rate < 35 ~ 3.5,
        tb_treatment_success_rate < 40 ~ 4,
        tb_treatment_success_rate < 45 ~ 4.5,
        tb_treatment_success_rate < 50 ~ 5,
        tb_treatment_success_rate < 55 ~ 5.5,
        tb_treatment_success_rate < 60 ~ 6,
        tb_treatment_success_rate < 65 ~ 6.5,
        tb_treatment_success_rate < 70 ~ 7,
        tb_treatment_success_rate < 75 ~ 7.5,
        tb_treatment_success_rate < 80 ~ 8,
        tb_treatment_success_rate < 85 ~ 8.5,
        tb_treatment_success_rate < 90 ~ 9,
        tb_treatment_success_rate < 95 ~ 9.5,
        tb_treatment_success_rate >= 95 ~ 10,
        TRUE ~ NA
        ),
    tb_treatment_cure_rate = 
      case_when(
        # a. TB treatment outcome: cured = 0
        `tb_treatment_outcome: cured` == 0 ~ 0,
        # b. There are facilities with recorded TB treatment successes among the reported TB treatment outcomes
        `tb_treatment_outcome: cured` >= 1 ~ round(100 * `tb_treatment_outcome: cured` / tb_treatment_outcomes, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    tb_treatment_cure_rate_score = 
      case_when(
        tb_treatment_cure_rate == 0 ~ 0,
        tb_treatment_cure_rate < 5 ~ 0.5,
        tb_treatment_cure_rate < 10 ~ 1,
        tb_treatment_cure_rate < 15 ~ 1.5,
        tb_treatment_cure_rate < 20 ~ 2,
        tb_treatment_cure_rate < 25 ~ 2.5,
        tb_treatment_cure_rate < 30 ~ 3,
        tb_treatment_cure_rate < 35 ~ 3.5,
        tb_treatment_cure_rate < 40 ~ 4,
        tb_treatment_cure_rate < 45 ~ 4.5,
        tb_treatment_cure_rate < 50 ~ 5,
        tb_treatment_cure_rate < 55 ~ 5.5,
        tb_treatment_cure_rate < 60 ~ 6,
        tb_treatment_cure_rate < 65 ~ 6.5,
        tb_treatment_cure_rate < 70 ~ 7,
        tb_treatment_cure_rate < 75 ~ 7.5,
        tb_treatment_cure_rate < 80 ~ 8,
        tb_treatment_cure_rate < 85 ~ 8.5,
        tb_treatment_cure_rate < 90 ~ 9,
        tb_treatment_cure_rate < 95 ~ 9.5,
        tb_treatment_cure_rate >= 95 ~ 10,
        TRUE ~ NA
        ),
    tb_treatment_failure_rate = 
      case_when(
        # a. tb_treatment_outcome: cured = 0
        tb_treatment_failed == 0 ~ 0,
        # b. There are facilities with recorded TB treatment successes among the reported tb treatment outcomes
        tb_treatment_failed >= 1 ~ round(100 * tb_treatment_failed / tb_treatment_outcomes, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    tb_treatment_failure_rate_score = 
      case_when(
        tb_treatment_failure_rate < 5 ~ 10,
        tb_treatment_failure_rate < 10 ~ 9.5,
        tb_treatment_failure_rate < 15 ~ 9,
        tb_treatment_failure_rate < 20 ~ 8.5,
        tb_treatment_failure_rate < 25 ~ 8,
        tb_treatment_failure_rate < 30 ~ 7.5,
        tb_treatment_failure_rate < 35 ~ 7,
        tb_treatment_failure_rate < 40 ~ 6.5,
        tb_treatment_failure_rate < 45 ~ 6,
        tb_treatment_failure_rate < 50 ~ 5.5,
        tb_treatment_failure_rate < 55 ~ 5.0,
        tb_treatment_failure_rate < 60 ~ 4.5,
        tb_treatment_failure_rate < 65 ~ 4,
        tb_treatment_failure_rate < 70 ~ 3.5,
        tb_treatment_failure_rate < 75 ~ 3,
        tb_treatment_failure_rate < 80 ~ 2.5,
        tb_treatment_failure_rate < 85 ~ 2,
        tb_treatment_failure_rate < 90 ~ 1.5,
        tb_treatment_failure_rate < 95 ~ 1,
        tb_treatment_failure_rate >= 95 ~ 0.5,
        TRUE ~ NA
        ),
    death_rate = 
      case_when(
        # a. tb_treatment_outcome: cured = 0
        `tb_treatment_outcome: died` == 0 ~ 0,
        # b. There are facilities with recorded tb treatment successes among the reported tb treatment outcomes
        `tb_treatment_outcome: died` >= 1 ~ round(100 * `tb_treatment_outcome: died` / tb_treatment_outcomes, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    death_rate_score = 
      case_when(
        death_rate < 5 ~ 10,
        death_rate < 10 ~ 9.5,
        death_rate < 15 ~ 9,
        death_rate < 20 ~ 8.5,
        death_rate < 25 ~ 8,
        death_rate < 30 ~ 7.5,
        death_rate < 35 ~ 7,
        death_rate < 40 ~ 6.5,
        death_rate < 45 ~ 6,
        death_rate < 50 ~ 5.5,
        death_rate < 55 ~ 5,
        death_rate < 60 ~ 4.5,
        death_rate < 65 ~ 4,
        death_rate < 70 ~ 3.5,
        death_rate < 75 ~ 3,
        death_rate < 80 ~ 2.5,
        death_rate < 85 ~ 2,
        death_rate < 90 ~ 1.5,
        death_rate < 95 ~ 1,
        death_rate >= 95 ~ 0.5,
        TRUE ~ NA
        ),
    ltfu_rate = 
      case_when(
        # a. tb_treatment_outcome: cured = 0
        `tb_treatment_outcome: LTFU` == 0 ~ 0,
        # b. There are facilities with recorded tb treatment successes among the reported tb treatment outcomes
        `tb_treatment_outcome: LTFU` >= 1 ~ round(100 * `tb_treatment_outcome: LTFU` / tb_treatment_outcomes, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    ltfu_rate_score = 
      case_when(
        ltfu_rate < 5 ~ 10,
        ltfu_rate < 10 ~ 9.5,
        ltfu_rate < 15 ~ 9,
        ltfu_rate < 20 ~ 8.5,
        ltfu_rate < 25 ~ 8,
        ltfu_rate < 30 ~ 7.5,
        ltfu_rate < 35 ~ 7,
        ltfu_rate < 40 ~ 6.5,
        ltfu_rate < 45 ~ 6,
        ltfu_rate < 50 ~ 5.5,
        ltfu_rate < 55 ~ 5,
        ltfu_rate < 60 ~ 4.5,
        ltfu_rate < 65 ~ 4,
        ltfu_rate < 70 ~ 3.5,
        ltfu_rate < 75 ~ 3,
        ltfu_rate < 80 ~ 2.5,
        ltfu_rate < 85 ~ 2,
        ltfu_rate < 90 ~ 1.5,
        ltfu_rate < 95 ~ 1,
        ltfu_rate >= 95 ~ 0.5,
        TRUE ~ NA
        )
    )


# TURN AROUND TIME (TAT) FOR THE RECEIPT OF GENEXPERT TEST RESULTS
genexpert_test_results <- tb_test_result_mod_new %>%
  filter(test == "Gene Xpert") %>%
  mutate(code = paste(test, result, sep = "_"))

# Map the results and the TB diagnostic methods accurately
genexpert_test_results_mod <- left_join(genexpert_test_results, tb_result_map_doc, by = "code") %>%
  filter((comments != "Cannot be mapped" | is.na(comments)),
         !is.na(new_result) | new_result != ""
         ) %>%
  mutate(new_result = ifelse(status == "valid", result, new_result),
         tat_days = time_length(difftime(as.Date(date_result_reported), as.Date(date_sample_collected)), "days"),
         test_period = format(as.Date(date_sample_collected), "%b-%Y")
         ) %>%
  # Exclude negative tat values
  filter(tat_days >= 0)

# Statistical analysis of the TAT
geneexpert_tat_agg <- genexpert_test_results_mod  %>%
  group_by(ip_name, state, lga, facility_name, datim_id, test_period) %>%
  summarise(number_of_tests = n(),
            min_tat_days = min(tat_days, na.rm = TRUE),
            q1_tat_days = round(quantile(tat_days, 0.25, na.rm = TRUE), digits = 0),
            mean_tat_days = round(mean(tat_days, na.rm = TRUE), digits = 0),
            median_tat_days = round(median(tat_days, na.rm = TRUE), digits = 0),
            q3_tat_days = round(quantile(tat_days, 0.75, na.rm = TRUE), digits = 0),
            max_tat_days = max(tat_days, na.rm = TRUE)
            ) %>%
  ungroup() %>%
  # Include the interquartile range
  mutate(iqr_tat = paste(q1_tat_days, q3_tat_days, sep = " - "),
         iqr_tat = paste0(iqr_tat, " days"),
         # Assess the tat
         tat_assessment = 
           case_when(
             median_tat_days <= 1 ~ "Excellent",
             median_tat_days <= 3 ~ "Good",
             median_tat_days <= 5 ~ "Fair",
             median_tat_days <= 7 ~ "Bad",
             median_tat_days > 7 ~ "Very bad",
             TRUE ~ NA
             ),
         tat_score = 
           case_when(
             tat_assessment == "Excellent" ~ 10,
             tat_assessment == "Good" ~ 8,
             tat_assessment == "Fair" ~ 4,
             tat_assessment == "Bad" ~ 2,
             tat_assessment == "Very bad" ~ 0,
             TRUE ~ NA
             )
         ) %>%
  # Rename some columns
  rename(l_g_a = lga)


# Include the summarized data to the same workbook
# i. Load the existing workbook
wb <- loadWorkbook("ahd_tb_diagnosis_and_treatment_08-08-2025.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "summary")
addWorksheet(wb, "genexpert_tat")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "summary", x = tx_new_tb_diag_agg)
writeData(wb, sheet = "genexpert_tat", x = geneexpert_tat_agg)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "ahd_tb_diagnosis_and_treatment_08-08-2025.xlsx", overwrite = TRUE)


# CrAg TEST UPTAKE
# Exclude the archived crAg test results
crAg_result_mod_new <- crAg_result_mod %>%
  filter(archived == 0)

# Get the results for those clients diagnosed with AHD 
crAg_diag <- left_join(tx_new_ahd, crAg_result_mod_new, by = "patient_id") %>%
  # Sort the data using the ndr_patient_identifier
  arrange(ndr_patient_identifier.x) %>%
  mutate(date_sample_collected.y = ifelse(date_sample_collected.y == "", laboratory_order_date.y, date_sample_collected.y),
         duration_days_before_sample_collection = time_length(difftime(as.Date(date_sample_collected.y), as.Date(artstartdate)), "days"),
         crAg_result_status = ifelse(between(duration_days_before_sample_collection, -30, 30), "valid", "invalid"),
         eligible_for_crAg = ifelse(age_at_art_start >= 10 & !is.na(age_at_art_start), "yes", "no"),
         new_result = ifelse(new_result %in% c("-", "_", "NEGAIVE", "NGATIVE"), "negative", new_result),
         crAg_tested = ifelse(eligible_for_crAg == "yes" &
                                !(test.y == "" | is.na(test.y)) &
                                # (!is.na(new_result)) & 
                                (new_result %in% c("negative", "positive")) &
                                (date_sample_collected.y >= date_result_reported.x) &
                                (date_result_reported.y >= date_sample_collected.y),
                              "yes", "no"
                              ),
         cryp_diagnosed = ifelse(crAg_tested == "yes" & new_result == "positive", "yes", "no")
         ) %>%
  # Exclude irrelevant variables
  select(-c(facility_name.y, state.y, lga.y, datim_id.y, ndr_patient_identifier.y, indication, archived, viral_load_indication, facility_id, lab_order_id)) %>%
  # Exclude the invalid results. # Validity is defined as those tests that were carried out within 30 days of ART initiation and with values that are either "positive" or "negative"
  filter(crAg_result_status != "invalid",
         new_result %in% c("negative", "positive")
         ) 

# Remove ".x" from column names
names(crAg_diag) <- gsub("\\.x$", "", names(crAg_diag))

# c. Rank the test results for clients with multiple tests
# Step 1: Assign initial rank
crAg_diag_new <- crAg_diag %>%
  arrange(ndr_patient_identifier, date_sample_collected.y) %>%
  group_by(ndr_patient_identifier) %>%
  mutate(date_sample_collected.y = as.Date(date_sample_collected.y),
         rank = rank(date_sample_collected.y, ties.method = "first")
         ) %>%
  ungroup()

# Step 2: Create Unique Identifiers for each tied value
crAg_diag_new <- crAg_diag_new %>%
  group_by(patient_id, date_sample_collected.y, new_result, date_result_reported.y) %>%
  mutate(row_id = row_number()) %>%
  ungroup()

# Step 3: Remove one instance of tied values
crAg_diag_new <- crAg_diag_new %>%
  group_by(patient_id, date_sample_collected.y, new_result, date_result_reported.y) %>%
  filter(row_id == min(row_id)) %>% # Keeps only one instance of a tie
  ungroup() %>%
  select(-row_id)


# Export this data in Excel
write.xlsx(crAg_diag_new, "ahd_crAg_test_uptake_08-08-2025.xlsx", sheetName = "line_list")

# Summarise your findings
# 1. By Facility
# a. Eligible for CrAg
eligible_for_crAg_test <- tx_new_ahd %>%
  filter(diagnosed_with_ahd == "yes",
         age_at_art_start >= 10
         ) %>%
  group_by(ip_name, state, lga, facility_name, datim_id) %>%
  summarise(eligible_for_crAg_test = n_distinct(ndr_patient_identifier)) %>%
  ungroup()
  
# b. Get the clients tested for crAg
crAg_tested <- crAg_diag_new %>%
  group_by(ip_name, state, lga, facility_name, datim_id) %>%
  summarise(crAg_tested = n_distinct(ndr_patient_identifier[crAg_tested == "yes"]),
            cryp_diagnosed = n_distinct(ndr_patient_identifier[cryp_diagnosed == "yes"])
            ) %>%
  ungroup() 

# c. Merge both tables to calculate the crAg test uptake
# Step 1: Execute the join
crAg_diag_agg <- left_join(eligible_for_crAg_test, crAg_tested, by = c("ip_name", "state", "lga", "facility_name", "datim_id")) %>%
  mutate(crAg_tested = ifelse(is.na(crAg_tested), 0, crAg_tested),
         cryp_diagnosed = ifelse(is.na(cryp_diagnosed) & !is.na(crAg_tested), 0, cryp_diagnosed)
         )

# Step 2: Calculate the proportions
crAg_diag_agg <- crAg_diag_agg %>%
  mutate(
    crAg_test_uptake = 
      case_when(
        # a. When no client was tested for CrAg
        crAg_tested == 0 ~ 0,
        # b.. When there are clients tested for CrAg
        crAg_tested >= 1 ~ round(100 * crAg_tested / eligible_for_crAg_test, digits = 1),
        # c. Others
        TRUE ~ NA
        ),
    crAg_test_uptake_score = 
      case_when(
        crAg_test_uptake == 0 ~ 0,
        crAg_test_uptake < 5 ~ 0.5,
        crAg_test_uptake < 10 ~ 1,
        crAg_test_uptake < 15 ~ 1.5,
        crAg_test_uptake < 20 ~ 2,
        crAg_test_uptake < 25 ~ 2.5,
        crAg_test_uptake < 30 ~ 3,
        crAg_test_uptake < 35 ~ 3.5,
        crAg_test_uptake < 40 ~ 4,
        crAg_test_uptake < 45 ~ 4.5,
        crAg_test_uptake < 50 ~ 5,
        crAg_test_uptake < 55 ~ 5.5,
        crAg_test_uptake < 60 ~ 6,
        crAg_test_uptake < 65 ~ 6.5,
        crAg_test_uptake < 70 ~ 7,
        crAg_test_uptake < 75 ~ 7.5,
        crAg_test_uptake < 80 ~ 8,
        crAg_test_uptake < 85 ~ 8.5,
        crAg_test_uptake < 90 ~ 9,
        crAg_test_uptake < 95 ~ 9.5,
        crAg_test_uptake >= 95 ~ 10,
        TRUE ~ NA
        )
    ) %>%
  # Rename some variables
  rename(l_g_a = lga)

# 2. By Facility and Period
# a. Eligible for CrAg
eligible_for_crAg_test_new <- tx_new_ahd %>%
  filter(diagnosed_with_ahd == "yes",
         age_at_art_start >= 10
         ) %>%
  group_by(state, lga, facility_name, datim_id, Index, period_id, period_definition) %>%
  summarise(eligible_for_crAg_test = n_distinct(ndr_patient_identifier)) %>%
  ungroup()

# b. Get the clients tested for crAg
crAg_tested_new <- crAg_diag_new %>%
  group_by(state, lga, facility_name, datim_id, Index, period_id, period_definition) %>%
  summarise(crAg_tested = n_distinct(ndr_patient_identifier[crAg_tested == "yes"]),
            cryp_diagnosed = n_distinct(ndr_patient_identifier[cryp_diagnosed == "yes"])
            ) %>%
  ungroup() 

# c. Merge both tables to calculate the crAg test uptake
# Step 1: Execute the join
crAg_diag_agg_new <- left_join(eligible_for_crAg_test_new, crAg_tested_new, by = c("state", "lga", "facility_name", "datim_id", "Index", "period_id", "period_definition")) %>%
  mutate(crAg_tested = ifelse(is.na(crAg_tested), 0, crAg_tested),
         cryp_diagnosed = ifelse(is.na(cryp_diagnosed) & !is.na(crAg_tested), 0, cryp_diagnosed)
         )

# Step 2: Calculate the proportions
crAg_diag_agg_new <- crAg_diag_agg_new %>%
  mutate(
    crAg_test_uptake = 
      case_when(
        # a. When no client was tested for CrAg
        crAg_tested == 0 ~ 0,
        # b.. When there are clients tested for CrAg
        crAg_tested >= 1 ~ round(100 * crAg_tested / eligible_for_crAg_test, digits = 1),
        # c. Others
        TRUE ~ NA
      ),
    crAg_test_uptake_score = 
      case_when(
        crAg_test_uptake == 0 ~ 0,
        crAg_test_uptake < 5 ~ 0.5,
        crAg_test_uptake < 10 ~ 1,
        crAg_test_uptake < 15 ~ 1.5,
        crAg_test_uptake < 20 ~ 2,
        crAg_test_uptake < 25 ~ 2.5,
        crAg_test_uptake < 30 ~ 3,
        crAg_test_uptake < 35 ~ 3.5,
        crAg_test_uptake < 40 ~ 4,
        crAg_test_uptake < 45 ~ 4.5,
        crAg_test_uptake < 50 ~ 5,
        crAg_test_uptake < 55 ~ 5.5,
        crAg_test_uptake < 60 ~ 6,
        crAg_test_uptake < 65 ~ 6.5,
        crAg_test_uptake < 70 ~ 7,
        crAg_test_uptake < 75 ~ 7.5,
        crAg_test_uptake < 80 ~ 8,
        crAg_test_uptake < 85 ~ 8.5,
        crAg_test_uptake < 90 ~ 9,
        crAg_test_uptake < 95 ~ 9.5,
        crAg_test_uptake >= 95 ~ 10,
        TRUE ~ NA
        )
    ) %>%
  # Rename some variables
  rename(l_g_a = lga)

# Include the summarized data to the same workbook
# i. Load the existing workbook
wb <- loadWorkbook("ahd_crAg_test_uptake_08-08-2025.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "summary")
addWorksheet(wb, "period")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "summary", x = crAg_diag_agg)
writeData(wb, sheet = "summary", x = crAg_diag_agg_new)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "ahd_crAg_test_uptake_08-08-2025.xlsx", overwrite = TRUE)


# Aggregate all your findings to determine the gaps in ahd implementation
# First Scenario: Just for the facility without the art period
ahd_cascade_agg <- reduce(list(tx_new_cd4_agg, tx_new_tb_diag_agg, crAg_diag_agg, geneexpert_tat_agg), left_join, by = c("ip_name", "state", "l_g_a", "facility_name", "datim_id"))

# Calculate the cd4_uptake, tb_test_uptake, tb_treatment_initiation_rate, and crAg_test_uptake
ahd_cascade_agg <- ahd_cascade_agg %>%
  mutate(tb_test_uptake = 
           case_when(
             # a. No client was tested for TB
             tested_for_tb == 0 ~ 0,
             # b. There are clients tested for TB
             tested_for_tb >= 1 ~ round(100 * tested_for_tb / diagnosed_with_ahd, digits = 1),
             # c. Others
             TRUE ~ NA
             ),
         tb_test_uptake_score = 
           case_when(
             tb_test_uptake == 0 ~ 0,
             tb_test_uptake < 5 ~ 0.5,
             tb_test_uptake < 10 ~ 1,
             tb_test_uptake < 15 ~ 1.5,
             tb_test_uptake < 20 ~ 2,
             tb_test_uptake < 25 ~ 2.5,
             tb_test_uptake < 30 ~ 3,
             tb_test_uptake < 35 ~ 3.5,
             tb_test_uptake < 40 ~ 4,
             tb_test_uptake < 45 ~ 4.5,
             tb_test_uptake < 50 ~ 5,
             tb_test_uptake < 55 ~ 5.5,
             tb_test_uptake < 60 ~ 6,
             tb_test_uptake < 65 ~ 6.5,
             tb_test_uptake < 70 ~ 7,
             tb_test_uptake < 75 ~ 7.5,
             tb_test_uptake < 80 ~ 8,
             tb_test_uptake < 85 ~ 8.5,
             tb_test_uptake < 90 ~ 9,
             tb_test_uptake < 95 ~ 9.5,
             tb_test_uptake >= 95 ~ 10,
             TRUE ~ NA
             )
         ) %>%
  relocate(c(tb_test_uptake, tb_test_uptake_score), .after = tested_for_tb) %>%
  relocate(c(crAg_test_uptake, crAg_test_uptake_score), .after = crAg_tested) 


# Second Scenario: Include the ART initiation period
ahd_cascade_agg_new <- reduce(list(tx_new_cd4_agg_new, tx_new_tb_diag_agg_new, crAg_diag_agg_new), left_join, by = c("state", "l_g_a", "facility_name", "datim_id", "Index", "period_id", "period_definition"))

# Calculate the cd4_uptake, tb_test_uptake, tb_treatment_initiation_rate, and crAg_test_uptake
ahd_cascade_agg_new <- ahd_cascade_agg_new %>%
  mutate(tb_test_uptake = 
           case_when(
             # a. No client was tested for TB
             tested_for_tb == 0 ~ 0,
             # b. There are clients tested for TB
             tested_for_tb >= 1 ~ round(100 * tested_for_tb / diagnosed_with_ahd, digits = 1),
             # c. Others
             TRUE ~ NA
             ),
         tb_test_uptake_score = 
           case_when(
             tb_test_uptake == 0 ~ 0,
             tb_test_uptake < 5 ~ 0.5,
             tb_test_uptake < 10 ~ 1,
             tb_test_uptake < 15 ~ 1.5,
             tb_test_uptake < 20 ~ 2,
             tb_test_uptake < 25 ~ 2.5,
             tb_test_uptake < 30 ~ 3,
             tb_test_uptake < 35 ~ 3.5,
             tb_test_uptake < 40 ~ 4,
             tb_test_uptake < 45 ~ 4.5,
             tb_test_uptake < 50 ~ 5,
             tb_test_uptake < 55 ~ 5.5,
             tb_test_uptake < 60 ~ 6,
             tb_test_uptake < 65 ~ 6.5,
             tb_test_uptake < 70 ~ 7,
             tb_test_uptake < 75 ~ 7.5,
             tb_test_uptake < 80 ~ 8,
             tb_test_uptake < 85 ~ 8.5,
             tb_test_uptake < 90 ~ 9,
             tb_test_uptake < 95 ~ 9.5,
             tb_test_uptake >= 95 ~ 10,
             TRUE ~ NA
             )
         ) %>%
  relocate(c(tb_test_uptake, tb_test_uptake_score), .after = tested_for_tb) %>%
  relocate(c(crAg_test_uptake, crAg_test_uptake_score), .after = crAg_tested)

# Include the ip_name
ahd_cascade_agg_new <- left_join(radet_fac_list, ahd_cascade_agg_new, by = c("facilityname" = "facility_name")) %>%
  # Exclude some variables
  select(-c(state.y, datim_id.y, count))

# Remove ".x" from column names
names(ahd_cascade_agg_new) <- gsub("\\.x$", "", names(ahd_cascade_agg_new))

# Export this data in Excel
write.xlsx(ahd_cascade_agg_new, "ahd_implementation_report_08-08-2025.xlsx", sheetName = "summary")

# AHD score
ahd_TA <- ahd_cascade_agg %>%
  # Count the total number of areas assessed
  mutate(number_of_areas_assessed = rowSums(!is.na(across(ends_with("_score")))),
         # Calculate the total available scores
         total_available_points = number_of_areas_assessed * 10,
         # Calculate the total score by the facility
         total_score = rowSums(across(ends_with("_score")), na.rm = TRUE),
         # Calculate the percentage score
         percentage_tpt_TA_score = round(100 * total_score / total_available_points, digits = 2)
         )

ahd_score <- ahd_TA %>%
  select(ip_name, state, l_g_a, facility_name, datim_id, number_of_areas_assessed, total_available_points, total_score)

# Add the prefix 'ahd_'
ahd_score <- ahd_score %>%
  rename_with(.cols = number_of_areas_assessed:total_score, .fn = ~ paste0("ahd_", .x))
