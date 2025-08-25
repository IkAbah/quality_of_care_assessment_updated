# REVIEW THE VIRAL LOAD RESULTS BETWEEN JAN 2024 to Jun 2025
# Parameters of interest: viral load TAT, viral load uptake, viral load suppression rate, percentage undetectable viral load

# GENERAL TAT ASSESSMENT - JAN 2024 to SEP 2025
vl_tat <- viral_load_result_mod_new %>%
  arrange(ndrpatientidentifier) %>%
  mutate(date_sample_collected = ifelse(date_sample_collected == "", laboratory_order_date, date_sample_collected)) %>%
  # Filter the viral load results whose samples were collected between Jan 2024 to September 2025
  filter(between(as.Date(date_sample_collected), as.Date("2024-01-01"), max_lastpickupdate)
         & !is.na(result_mod)
         & !is.na(date_result_reported)
         & tat_days >= 0
         ) %>%
  # Rename some variables
  rename(ndr_patient_identifier = ndrpatientidentifier,
         patient_id = uniquepersonuuid,
         facility_name = facilityname,
         l_g_a = lga)

# Step 1: Assign initial rank
vl_tat <- vl_tat %>%
  arrange(ndr_patient_identifier, date_sample_collected) %>% # Ensure ascending order
  group_by(ndr_patient_identifier) %>%
  mutate(date_sample_collected = as.Date(date_sample_collected),
         rank = rank(date_sample_collected, ties.method = "first")
         ) %>%
  ungroup()

# Step 2: Create Unique Identifiers for each tied value
vl_tat <- vl_tat %>%
  group_by(patient_id, date_sample_collected, result_mod, date_result_reported) %>%
  mutate(row_id = row_number()) %>%
  ungroup()

# Step 3: Remove one instance of tied values
vl_tat <- vl_tat %>%
  group_by(patient_id, date_sample_collected, result_mod, date_result_reported) %>%
  filter(row_id == min(row_id)) %>% # Keeps only one instance of a tie
  ungroup() %>%
  select(-row_id)


# Aggregate the tat for each facility
vl_tat_agg <- vl_tat %>%
  # Exclude the negative tat values
  filter(tat_days >= 0) %>%
  group_by(ip_name, state, l_g_a, facility_name, datim_id) %>%
  summarise(total_vl = n(),
            average_tat_gp = round(mean(tat_days, na.rm = TRUE), digits = 1),
            min_tat_gp = min(tat_days, na.rm = TRUE),
            max_tat_gp = max(tat_days, na.rm = TRUE),
            q1_tat_gp = quantile(tat_days, 0.25, na.rm = TRUE),
            median_tat_gp = median(tat_days, na.rm = TRUE),
            q3_tat_gp = quantile(tat_days, 0.75, na.rm = TRUE)
            ) %>%
  ungroup() %>%
  # Input the scores for the tat
  mutate(iqr_tat_gp = paste(q1_tat_gp, q3_tat_gp, sep = " - "),
         tat_gp_score = 
           case_when(
             median_tat_gp <= 14 ~ 10,
             median_tat_gp <= 30 ~ 9,
             median_tat_gp <= 60 ~ 8,
             median_tat_gp <= 90 ~ 7,
             median_tat_gp <= 120 ~ 6,
             median_tat_gp <= 150 ~ 5,
             median_tat_gp <= 180 ~ 4,
             median_tat_gp <= 210 ~ 3,
             median_tat_gp <= 240 ~ 2,
             median_tat_gp > 240 ~ 1,
             TRUE ~ 0
             )
         )

# # Include the facility assessment to the same workbook
# # i. Load the existing workbook
# wb <- loadWorkbook("viral_load_monitoring_report.xlsx")
# # ii. Create a new worksheet name
# addWorksheet(wb, "general_facility_assessment")
# # iii. Write the data frame to the new sheet
# writeData(wb, sheet = "general_facility_assessment", x = vl_tat_agg)
# # iv. Save the changes to the Workbook
# saveWorkbook(wb, "viral_load_monitoring_report.xlsx", overwrite = TRUE)


# VIRAL LOAD UPTAKE, VIRAL LOAD SUPPRESSION RATE, PERCENTAGE UNDETECTABLE VIRAL LOAD
# Join the tx_curr and viral load result table to get the viral load result for the tx_curr
tx_curr_vl <- left_join(tx_curr, 
                        viral_load_result_mod_new, 
                        by = c("ip_name", "facilityname","datim_id", "uniquepersonuuid", "ndrpatientidentifier")
                        )  %>%
  arrange(ndrpatientidentifier) %>%
  mutate(date_sample_collected = ifelse(date_sample_collected == "", laboratory_order_date, date_sample_collected))

# Get the most recent viral load result for the clients
tx_curr_vl_recent <- tx_curr_vl %>%
  group_by(ndrpatientidentifier) %>%
  slice_max(order_by = date_sample_collected, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(
    # Calculate the duration on ART
    duration_on_art = 
      time_length(
        difftime(
          as.Date(max_lastpickupdate),
          as.Date(artstartdate)),
        "days"
        ),
    
    # Updated method to determine eligibility using 180 days
    eligible_for_viral_load = ifelse(duration_on_art >= 180, "yes", "no"),
        
    # Identify the valid viral load tests carried out between 
    valid_viral_load = ifelse(eligible_for_viral_load == "yes" & 
                                between(
                                  as.Date(date_sample_collected), 
                                  as.Date(max_lastpickupdate) - 365,
                                  as.Date(max_lastpickupdate)
                                  ) & 
                                interpretation %in% c("undetectable", "low-level viraemia", "unsuppressed"),
                              "yes", "no"
                              ),
    
    # Review the viral load interpretation
    vl_category = ifelse(eligible_for_viral_load == "yes" & valid_viral_load == "yes", interpretation, NA)
    ) %>%
  # Exclude irrelevant variables
  select(-c(state.y, lga.y)) %>%
  # Rename some variables
  rename(facility_name = facilityname,
         patient_id = uniquepersonuuid,
         ndr_patient_identifier = ndrpatientidentifier
         )

# Remove ".x" from variable names
names(tx_curr_vl_recent) <- gsub("\\.x$", "", names(tx_curr_vl_recent))

# Export this data in Excel
write.xlsx(tx_curr_vl_recent, "viral_load_performance_08-08-2025.xlsx", sheetName = "line_list")


# SUMMARISE THE DATA BY FACILITY
tx_curr_vl_agg <- tx_curr_vl_recent %>%
  group_by(ip_name, state, lga, facility_name, datim_id) %>%
  summarise(tx_curr = n(),
            tx_curr_eligible_for_viral_load = sum(eligible_for_viral_load == "yes", na.rm = TRUE),
            tx_curr_eligible_with_viral_load = sum(valid_viral_load == "yes", na.rm = TRUE),
            undetectable_vl = sum(vl_category == "undetectable", na.rm = TRUE),
            low_level_viraemia = sum(vl_category == "low-level viraemia", na.rm = TRUE),
            unsuppressed_vl = sum(vl_category == "unsuppressed", na.rm = TRUE)
            ) %>%
  ungroup() %>%
  mutate(
    # Calculate the viral load uptake and include weights
    tx_curr_vl_uptake = 
      case_when(
        # a. No eligible client
        tx_curr_eligible_with_viral_load == 0 ~ 0, 
        # b. At least one client is eligible for viral load test
        tx_curr_eligible_with_viral_load >=  1 ~ round(100 * tx_curr_eligible_with_viral_load / tx_curr_eligible_for_viral_load, digits = 2),
        # c. Others
        TRUE ~ NA_real_
        ),
    tx_curr_vl_uptake_score = 
      case_when(
        tx_curr_vl_uptake == 0 ~ 0,
        tx_curr_vl_uptake < 5 ~ 0.5,
        tx_curr_vl_uptake < 10 ~ 1,
        tx_curr_vl_uptake < 15 ~ 1.5,
        tx_curr_vl_uptake < 20 ~ 2,
        tx_curr_vl_uptake < 25 ~ 2.5,
        tx_curr_vl_uptake < 30 ~ 3,
        tx_curr_vl_uptake < 35 ~ 3.5,
        tx_curr_vl_uptake < 40 ~ 4,
        tx_curr_vl_uptake < 45 ~ 4.5,
        tx_curr_vl_uptake < 50 ~ 5,
        tx_curr_vl_uptake < 55 ~ 5.5,
        tx_curr_vl_uptake < 60 ~ 6,
        tx_curr_vl_uptake < 65 ~ 6.5,
        tx_curr_vl_uptake < 70 ~ 7,
        tx_curr_vl_uptake < 75 ~ 7.5,
        tx_curr_vl_uptake < 80 ~ 8,
        tx_curr_vl_uptake < 85 ~ 8.5,
        tx_curr_vl_uptake < 90 ~ 9,
        tx_curr_vl_uptake < 95 ~ 9.5,
        tx_curr_vl_uptake >= 95 ~ 10,
        TRUE ~ NA_real_
        ),
    # Calculate the suppression rate and include weights
    total_suppressed = undetectable_vl + low_level_viraemia,
    suppression_rate = 
      case_when(
        # a. No suppressed client
        total_suppressed == 0 ~ 0,
        # b. There are suppressed clients
        total_suppressed >= 1 ~ round(100 * total_suppressed / tx_curr_eligible_with_viral_load, digits = 2),
        # c. Others
        TRUE ~ NA_real_
        ),
    suppression_rate_score = 
      case_when(
        suppression_rate == 0 ~ 0,
        suppression_rate < 5 ~ 0.5,
        suppression_rate < 10 ~ 1,
        suppression_rate < 15 ~ 1.5,
        suppression_rate < 20 ~ 2,
        suppression_rate < 25 ~ 2.5,
        suppression_rate < 30 ~ 3,
        suppression_rate < 35 ~ 3.5,
        suppression_rate < 40 ~ 4,
        suppression_rate < 45 ~ 4.5,
        suppression_rate < 50 ~ 5,
        suppression_rate < 55 ~ 5.5,
        suppression_rate < 60 ~ 6,
        suppression_rate < 65 ~ 6.5,
        suppression_rate < 70 ~ 7,
        suppression_rate < 75 ~ 7.5,
        suppression_rate < 80 ~ 8,
        suppression_rate < 85 ~ 8.5,
        suppression_rate < 90 ~ 9,
        suppression_rate < 95 ~ 9.5,
        suppression_rate >= 95 ~ 10,
        TRUE ~ NA_real_
        ),
    # Calculate the percentage undetectable and include weights
    # Rationale: You get extra points for ensuring more clients have undetectable viral load levels
    percent_undetectable = 
      case_when(
        # a. No reported case
        undetectable_vl == 0 ~ 0,
        # b. At least one reported case
        undetectable_vl >= 1 ~ round(100 * undetectable_vl / (undetectable_vl + low_level_viraemia) , digits = 2),
        # c. Others
        TRUE ~ NA_real_
        ),
    percent_undetectable_score = 
      case_when(
        percent_undetectable == 0 ~ 0,
        percent_undetectable < 5 ~ 0.5,
        percent_undetectable < 10 ~ 1,
        percent_undetectable < 15 ~ 1.5,
        percent_undetectable < 20 ~ 2,
        percent_undetectable < 25 ~ 2.5,
        percent_undetectable < 30 ~ 3,
        percent_undetectable < 35 ~ 3.5,
        percent_undetectable < 40 ~ 4,
        percent_undetectable < 45 ~ 4.5,
        percent_undetectable < 50 ~ 5,
        percent_undetectable < 55 ~ 5.5,
        percent_undetectable < 60 ~ 6,
        percent_undetectable < 65 ~ 6.5,
        percent_undetectable < 70 ~ 7,
        percent_undetectable < 75 ~ 7.5,
        percent_undetectable < 80 ~ 8,
        percent_undetectable < 85 ~ 8.5,
        percent_undetectable < 90 ~ 9,
        percent_undetectable < 95 ~ 9.5,
        percent_undetectable >= 95 ~ 10,
        TRUE ~ NA_real_
        )
    ) %>%
  # Relocate some variables
  relocate(c(tx_curr_vl_uptake, tx_curr_vl_uptake_score), .after = tx_curr_eligible_with_viral_load) %>%
  # Rename some variables
  rename(l_g_a = lga)

# Include the summary to the same workbook
# i. Load the existing workbook
wb <- loadWorkbook("viral_load_performance_assessment.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "summary")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "summary", x = tx_curr_vl_agg)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "viral_load_performance_assessment.xlsx", overwrite = TRUE)


# DEFINE THE VIRAL LOAD STATUS OF CLIENTS
# The categories are as follows: first viral load, viral load rebound, viral load re-suppression, 
# sustained viral load suppression, repeated unsuppressed viral load, transition from low-level viraemia to undetectable, 
# transition from undetectable to low-level viraemia, and other classifications
# a. Rank the viral load results for the active clients
tx_curr_vl_rank <- tx_curr_vl %>%
  # Calculate the duration on ART before sample collection
  mutate(duration_before_sample_collection_in_days = 
           time_length(
             difftime(
               as.Date(date_sample_collected), 
               as.Date(artstartdate)
               ), 
             "days")
         ) %>%
  # Filter with some conditions
  filter(between(as.Date(date_sample_collected), as.Date("2024-01-01"), as.Date(max_lastpickupdate)), # Sample was collected between 1st Jan, 2024 to date
         duration_before_sample_collection_in_days >= 90, # The sample must be collected at least after 90 days on ART
         interpretation %in% c("undetectable", "low-level viraemia", "unsuppressed") # Valid viral load result
         ) %>%
  # Exclude some variables
  select(-c(state.y, lga.y)) %>%
  # Rename some variables
  rename(patient_id = uniquepersonuuid,
         ndr_patient_identifier = ndrpatientidentifier
         )

# Remove ".x" from variable names
names(tx_curr_vl_rank) <- gsub("\\.x$", "", names(tx_curr_vl_rank))

# Step 1: Assign initial rank
tx_curr_vl_rank <- tx_curr_vl_rank %>%
  arrange(ndr_patient_identifier, date_sample_collected) %>% # Ensure ascending order
  group_by(ndr_patient_identifier) %>%
  mutate(date_sample_collected = as.Date(date_sample_collected),
         rank = rank(date_sample_collected, ties.method = "first")
         ) %>%
  ungroup()

# Step 2: Create Unique Identifiers for each tied value
tx_curr_vl_rank <- tx_curr_vl_rank %>%
  group_by(patient_id, date_sample_collected, result_mod, date_result_reported) %>%
  mutate(row_id = row_number()) %>%
  ungroup()

# Step 3: Remove one instance of tied values
tx_curr_vl_rank <- tx_curr_vl_rank %>%
  group_by(patient_id, date_sample_collected, result_mod, date_result_reported) %>%
  filter(row_id == min(row_id)) %>% # Keeps only one instance of a tie
  ungroup() %>%
  select(-row_id)

# Step 4: Rank the results again
tx_curr_vl_rank <- tx_curr_vl_rank %>%
  arrange(ndr_patient_identifier, date_sample_collected) %>% # Ensure ascending order
  group_by(ndr_patient_identifier) %>%
  mutate(rank = rank(date_sample_collected, ties.method = "first")) %>%
  ungroup()

# b. Select the relevant columns
tx_curr_vl_rank_plus <- tx_curr_vl_rank %>%
  # Select the relevant columns
  select(ip_name, 
         state,
         lga,
         facilityname,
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
         dateofregistration,
         dateofenrollment,
         artstartdate,
         enrollmentsetting,
         regimenlineatstart,
         regimenatstart,
         dateofstartofcurrentartregimen,
         currentregimenline,
         currentartregimen,
         regimen_type_at_start,
         current_regimen_type,
         currentstatus,
         currentstatusdate,
         clientverificationoutcome,
         previousstatus,
         previousstatusdate,
         category,
         test,
         laboratory_order_date,
         indication,
         date_sample_collected,
         result,
         date_result_reported,
         result_mod,
         interpretation,
         tat_days,
         rank
         )

# c. Categorise the viral load results
tx_curr_vl_rank_plus <- tx_curr_vl_rank_plus %>%
  group_by(ndr_patient_identifier) %>%
  mutate(
    viral_load_status = case_when(
      # a. Identify the first viral load
      rank == 1 ~ "first_viral_load_test",
      
      # b. Identify the clients with a viral load rebound, that is, the clients was previously suppressed and then became unsuppressed
      rank > 1 
      & (interpretation == "unsuppressed") 
      & (lag(interpretation) %in% c("undetectable", "low-level viraemia")) 
      ~ "viral_load_rebound",
      
      # c. Identify clients with a viral load re-suppression, that is, the clients was previously unsuppressed and then became suppressed
      rank > 1 
      & (interpretation %in% c("undetectable", "low-level viraemia"))
      & (lag(interpretation) == "unsuppressed")
      ~ "viral_load_re-suppression",
      
      # e. Repeated instances of unsuppressed viral load across consecutive tests
      rank > 1 
      & (interpretation == "unsuppressed") 
      & (lag(interpretation) == "unsuppressed")
      ~ "persistent_unsuppressed_vl",
      
      # f. Transition from low-level viraemia to undetectable viral load level 
      rank > 1 
      & (interpretation == "undetectable") 
      & (lag(interpretation) == "low-level viraemia")
      ~ "LLV_to_undetectable",
      
      # g. Transition from undetectable viral load to low-level viraemia 
      rank > 1 
      & (interpretation == "low-level viraemia") 
      & (lag(interpretation) == "undetectable")
      ~ "undetectable_to_LLV",
      
      # h. Every other category
      TRUE ~ "continous_viral_load_suppression"
      )
    ) %>%
    ungroup()

# d. Aggregate the data and compute score proportions for each facility
tx_curr_vl_agg_new <- tx_curr_vl_rank_plus %>%
  group_by(ip_name, state, lga, facilityname, datim_id) %>%
  summarise(number_of_clients = n_distinct(ndr_patient_identifier), # Total number of active clients with a viral load result
            number_of_clients_with_multiple_vl = n_distinct(ndr_patient_identifier[rank > 1]), # Total number of active clients with more than one viral load test
            number_of_clients_with_unsuppressed_vl = n_distinct(ndr_patient_identifier[interpretation == "unsuppressed"]), # Number of clients with at least one unsuppressed viral load result
            number_of_clients_with_suppressed_vl = n_distinct(ndr_patient_identifier[interpretation %in% c("undetectable", "low-level viraemia")]), # Number of clients with at least one suppressed viral load result
            viral_load_rebound = n_distinct(ndr_patient_identifier[viral_load_status == "viral_load_rebound"]), # Number of active clients who have experienced a viral load rebound
            viral_load_resuppression = n_distinct(ndr_patient_identifier[viral_load_status == "viral_load_re-suppression"]), # Number of active clients who were once unsuppressed but later experienced re-suppression
            continuous_viral_load_suppression = n_distinct(ndr_patient_identifier[viral_load_status == "continous_viral_load_suppression"]), # Number of clients with continuous viral load suppression across multiple tests
            persistent_unsuppressed_vl = n_distinct(ndr_patient_identifier[viral_load_status == "persistent_unsuppressed_vl"]), # Number of clients who have experienced persistent viral load unsuppression at least once
            undetectable_to_LLV = n_distinct(ndr_patient_identifier[viral_load_status == "undetectable_to_LLV"]), # Number of clients who transitioned from undetectable viral load to low-level viraemia (LLV)
            LLV_to_undetectable = n_distinct(ndr_patient_identifier[viral_load_status == "LLV_to_undetectable"]) # Number of clients who transitioned from low-level viraemia (LLV) to undetectable viral load
            ) %>%
  ungroup() %>%
  # Calculate the proportions
  mutate(percent_clients_with_unsuppressed_vl = 
           case_when(
             # a. No unsuppressed viral load tests
             number_of_clients_with_unsuppressed_vl == 0 ~ 0, 
             # b. Some clients are unsuppressed
             number_of_clients_with_unsuppressed_vl >= 1 ~ round(100 * number_of_clients_with_unsuppressed_vl / number_of_clients, digits = 2),
             # c. Others
             TRUE ~ NA_real_
             ),
         percent_clients_with_unsuppressed_vl_score = 
           case_when(
             percent_clients_with_unsuppressed_vl < 5 ~ 10,
             percent_clients_with_unsuppressed_vl < 10 ~ 9.5,
             percent_clients_with_unsuppressed_vl < 15 ~ 9,
             percent_clients_with_unsuppressed_vl < 20 ~ 8.5,
             percent_clients_with_unsuppressed_vl < 25 ~ 8,
             percent_clients_with_unsuppressed_vl < 30 ~ 7.5,
             percent_clients_with_unsuppressed_vl < 35 ~ 7,
             percent_clients_with_unsuppressed_vl < 40 ~ 6.5,
             percent_clients_with_unsuppressed_vl < 45 ~ 6,
             percent_clients_with_unsuppressed_vl < 50 ~ 5.5,
             percent_clients_with_unsuppressed_vl < 55 ~ 5,
             percent_clients_with_unsuppressed_vl < 60 ~ 4.5,
             percent_clients_with_unsuppressed_vl < 65 ~ 4,
             percent_clients_with_unsuppressed_vl < 70 ~ 3.5,
             percent_clients_with_unsuppressed_vl < 75 ~ 3,
             percent_clients_with_unsuppressed_vl < 80 ~ 2.5,
             percent_clients_with_unsuppressed_vl < 85 ~ 2,
             percent_clients_with_unsuppressed_vl < 90 ~ 1.5,
             percent_clients_with_unsuppressed_vl < 95 ~ 1.0,
             percent_clients_with_unsuppressed_vl >= 95 ~ 0,
             TRUE ~ NA_real_
             ),
         percent_viral_load_rebound = 
           case_when(
             # a. No viral rebound reported
             viral_load_rebound == 0 ~ 0,
             # b. There are reported cases of viral load rebound
             viral_load_rebound >= 1 ~ round(100 * viral_load_rebound / number_of_clients_with_suppressed_vl, digits = 2),
             # c. Others
             TRUE ~ NA_real_
             ),
         percent_viral_load_rebound_score = 
           case_when(
             percent_viral_load_rebound < 5 ~ 10,
             percent_viral_load_rebound < 10 ~ 9.5,
             percent_viral_load_rebound < 15 ~ 9,
             percent_viral_load_rebound < 20 ~ 8.5,
             percent_viral_load_rebound < 25 ~ 8,
             percent_viral_load_rebound < 30 ~ 7.5,
             percent_viral_load_rebound < 35 ~ 7,
             percent_viral_load_rebound < 40 ~ 6.5,
             percent_viral_load_rebound < 45 ~ 6,
             percent_viral_load_rebound < 50 ~ 5.5,
             percent_viral_load_rebound < 55 ~ 5,
             percent_viral_load_rebound < 60 ~ 4.5,
             percent_viral_load_rebound < 65 ~ 4,
             percent_viral_load_rebound < 70 ~ 3.5,
             percent_viral_load_rebound < 75 ~ 3,
             percent_viral_load_rebound < 80 ~ 2.5,
             percent_viral_load_rebound < 85 ~ 2,
             percent_viral_load_rebound < 90 ~ 1.5,
             percent_viral_load_rebound < 95 ~ 1.0,
             percent_viral_load_rebound >= 95 ~ 0,
             TRUE ~ NA_real_
             ),
         percent_viral_load_resuppression = 
           case_when(
             # a. There was no viral load re-suppression
             viral_load_resuppression == 0 ~ 0, 
             # b. There are reported cases of viral load re-suppression
             viral_load_resuppression >= 1 ~ round(100 * viral_load_resuppression / number_of_clients_with_unsuppressed_vl, digits = 2),
             # c. Others
             TRUE ~ NA_real_
             ),
         percent_viral_load_resuppression_score = 
           case_when(
             percent_viral_load_resuppression == 0 ~ 0,
             percent_viral_load_resuppression < 5 ~ 0.5,
             percent_viral_load_resuppression < 10 ~ 1,
             percent_viral_load_resuppression < 15 ~ 1.5,
             percent_viral_load_resuppression < 20 ~ 2,
             percent_viral_load_resuppression < 25 ~ 2.5,
             percent_viral_load_resuppression < 30 ~ 3,
             percent_viral_load_resuppression < 35 ~ 3.5,
             percent_viral_load_resuppression < 40 ~ 4,
             percent_viral_load_resuppression < 45 ~ 4.5,
             percent_viral_load_resuppression < 50 ~ 5,
             percent_viral_load_resuppression < 55 ~ 5.5,
             percent_viral_load_resuppression < 60 ~ 6,
             percent_viral_load_resuppression < 65 ~ 6.5,
             percent_viral_load_resuppression < 70 ~ 7,
             percent_viral_load_resuppression < 75 ~ 7.5,
             percent_viral_load_resuppression < 80 ~ 8,
             percent_viral_load_resuppression < 85 ~ 8.5,
             percent_viral_load_resuppression < 90 ~ 9,
             percent_viral_load_resuppression < 95 ~ 9.5,
             percent_viral_load_resuppression >= 95 ~ 10,
             TRUE ~ NA_real_
             ),
         percent_persistent_unsuppressed_vl = 
           case_when(
             # a. No case reported
             persistent_unsuppressed_vl == 0 ~ 0, 
             # b. At least 1 reported case
             persistent_unsuppressed_vl >= 1 ~ round(100 * persistent_unsuppressed_vl / number_of_clients_with_unsuppressed_vl, digits = 2),
             # c. Others
             TRUE ~ NA_real_
             ),
         percent_persistent_unsuppressed_vl_score = 
           case_when(
             percent_persistent_unsuppressed_vl < 5 ~ 10,
             percent_persistent_unsuppressed_vl < 10 ~ 9.5,
             percent_persistent_unsuppressed_vl < 15 ~ 9,
             percent_persistent_unsuppressed_vl < 20 ~ 8.5,
             percent_persistent_unsuppressed_vl < 25 ~ 8,
             percent_persistent_unsuppressed_vl < 30 ~ 7.5,
             percent_persistent_unsuppressed_vl < 35 ~ 7,
             percent_persistent_unsuppressed_vl < 40 ~ 6.5,
             percent_persistent_unsuppressed_vl < 45 ~ 6,
             percent_persistent_unsuppressed_vl < 50 ~ 5.5,
             percent_persistent_unsuppressed_vl < 55 ~ 5,
             percent_persistent_unsuppressed_vl < 60 ~ 4.5,
             percent_persistent_unsuppressed_vl < 65 ~ 4,
             percent_persistent_unsuppressed_vl < 70 ~ 3.5,
             percent_persistent_unsuppressed_vl < 75 ~ 3,
             percent_persistent_unsuppressed_vl < 80 ~ 2.5,
             percent_persistent_unsuppressed_vl < 85 ~ 2,
             percent_persistent_unsuppressed_vl < 90 ~ 1.5,
             percent_persistent_unsuppressed_vl < 95 ~ 1.0,
             percent_persistent_unsuppressed_vl >= 95 ~ 0,
             TRUE ~ NA_real_
             ),
         percent_undetectable_to_LLV = 
           case_when(
             # a. No reported case
             undetectable_to_LLV == 0 ~ 0, 
             # b. At least 1 reported case
             undetectable_to_LLV >= 1 ~ round(100 * undetectable_to_LLV / number_of_clients_with_suppressed_vl, digits = 2),
             # c. Others
             TRUE ~ NA_real_
             ),
         percent_LLV_to_undetectable = 
           case_when(
             # a. No reported case
             LLV_to_undetectable == 0 ~ 0,
             # b. At least 1 reported case
             LLV_to_undetectable >= 1 ~ round(100 * LLV_to_undetectable / number_of_clients_with_suppressed_vl, digits = 2),
             # c. Others
             TRUE ~ NA_real_
             )
         ) %>%
  # Rename some variables
  rename(l_g_a = lga,
         facility_name = facilityname
         )



# AGGREGATE THE VIRAL LOAD MONITORING ACHIEVEMENT FOR THE TX_CURR
tx_curr_vl_TA <- reduce(list(tx_curr_agg, vl_tat_agg, tx_curr_vl_agg, tx_curr_vl_agg_new), left_join, by = c("ip_name", "state", "l_g_a", "facility_name", "datim_id")) %>%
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
  select(-c(art_experienced, tx_new, tx_curr.x))

# Remove ".x" from variable names
names(tx_curr_vl_TA) <- gsub("\\.y$", "", names(tx_curr_vl_TA))

tx_curr_vl_score <- tx_curr_vl_TA %>%
  select(ip_name, state, l_g_a, facility_name, datim_id, number_of_areas_assessed, total_available_points, total_score)

# Add the prefix 'tx_curr_vl_'
tx_curr_vl_score <- tx_curr_vl_score %>%
  rename_with(.cols = number_of_areas_assessed:total_score, .fn = ~ paste0("tx_curr_vl_", .x))


# EXPORT THE DATA FOR THE ASSESSMENT OF THE VIRAL LOAD MONITORING PRACTICES AND ACHIEVEMENTS
# 1. Aggregate data
write.xlsx(tx_new_vl_summ_agg, "viral_load_monitoring_and_performance.xlsx", sheetName = "tx_new")

# Include more sheets
# i. Load the existing workbook
wb <- loadWorkbook("viral_load_monitoring_and_performance.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "vl_tat")
addWorksheet(wb, "tx_curr")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "vl_tat", x = vl_tat_agg)
writeData(wb, sheet = "tx_curr", x = tx_curr_vl_agg_new)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "viral_load_monitoring_and_performance.xlsx", overwrite = TRUE)

# 2. Linelist
write.xlsx(tx_new_vl_new, "Linelist_for_viral_load_assessment.xlsx", sheetName = "tx_new")

# Include more sheets
# i. Load the existing workbook
wb <- loadWorkbook("Linelist_for_viral_load_assessment.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "vl_tat")
addWorksheet(wb, "tx_curr")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "vl_tat", x = vl_tat)
writeData(wb, sheet = "tx_curr", x = tx_curr_vl_rank_plus)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "Linelist_for_viral_load_assessment.xlsx", overwrite = TRUE)

