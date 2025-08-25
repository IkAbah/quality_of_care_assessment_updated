# EVALUATION OF VIRAL LOAD MONITORING FOR NEWLY IDENTIFIED PEOPLE LIVING WITH HIV (PLHIV)

# Extract the TX_NEW cohort for viral load analysis, specifically active clients who were newly initiated on treatment between October 2024 and September 2025.
tx_new_cohort <- tx_curr %>%
  filter(category == "tx_new",
         artstartdate >= as.Date("2024-10-01")
         )


# SUMMARISE THE TX_NEW DATA
# i. By Facility
tx_new_agg <- tx_new_cohort %>%
  group_by(ip_name, state, lga, facilityname, datim_id) %>%
  summarise(tx_new = n(),
            less_than_5 = sum(age_at_art_start < 5, na.rm = TRUE),
            eligible_for_cd4 = sum(age_at_art_start >= 5, na.rm = TRUE)
            ) %>%
  ungroup() %>%
  # Rename some variables
  rename(facility_name  = facilityname,
         l_g_a = lga)

# ii. By Period
tx_new_agg_new <- tx_new_cohort %>%
  group_by(ip_name, state, lga, facilityname, datim_id, art_period) %>%
  summarise(tx_new = n(),
            less_than_5 = sum(age_at_art_start < 5, na.rm = TRUE),
            eligible_for_cd4 = sum(age_at_art_start >= 5, na.rm = TRUE)
            ) %>%
  ungroup() %>%
  # Rename some variables
  rename(facility_name  = facilityname,
         l_g_a = lga)

# b. Further cleaning of the viral load results
viral_load_result_mod_new <- viral_load_result_mod %>%
  # Exclude the archived records from the viral load report
  filter(archived == 0) %>%
  mutate(result_mod = ifelse(grepl("Copies", result),
                             trimws(gsub("Copies", "", result)),
                             result_mod
                             )
         ) %>%
  # Rename some variables
  rename(facilityname = facility_name,
         uniquepersonuuid = patient_id,
         ndrpatientidentifier = ndr_patient_identifier)

# c. Merge the tx_new and viral load result tables to get all the viral load tests for clients assessed
tx_new_vl <- left_join(tx_new_cohort, 
                       viral_load_result_mod_new, 
                       by = c("ip_name", "state", "lga", "facilityname","datim_id", "uniquepersonuuid", "ndrpatientidentifier")
                       ) 

tx_new_vl <- tx_new_vl %>%
  # Rename some variables
  rename(facility_name = facilityname,
         patient_id = uniquepersonuuid,
         ndr_patient_identifier = ndrpatientidentifier
         ) %>%
  # Sort the data using the ndr_patient_identifier
  arrange(ndr_patient_identifier) %>%
  mutate(date_sample_collected = ifelse(date_sample_collected == "", laboratory_order_date, date_sample_collected),
         duration_before_sample_collection_in_days = time_length(difftime(as.Date(date_sample_collected), as.Date(artstartdate)), "days"),
         regimen_type_at_start = ifelse(regimen_type_at_start == "Others" 
                                        & (artstartdate == dateofstartofcurrentartregimen),
                                        current_regimen_type, regimen_type_at_start
                                        ),
         duration_on_art_days = time_length(difftime(as.Date(max_lastpickupdate), as.Date(artstartdate)), "days"),
         # Update the eligibility criteria for viral load test, that is, 180 days
         eligible_for_vl = ifelse(duration_on_art_days >= 180, "yes", "no")
         ) %>%
  # Select the relevant columns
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
         dateofregistration,
         dateofenrollment,
         artstartdate,
         art_period,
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
         test,
         laboratory_order_date,
         indication,
         date_sample_collected,
         result,
         date_result_reported,
         result_mod,
         duration_before_sample_collection_in_days,
         interpretation,
         tat_days,
         duration_on_art_days,
         eligible_for_vl
         ) %>%
  # Rename some variables
  rename(l_g_a = lga)


# c. Get the aggregate data for those eligible for viral load test
# i. Aggregate data
eligible_for_vl_agg <- tx_new_vl %>%
  filter(artstartdate >= as.Date("2024-10-01")) %>%
  group_by(ip_name, state, l_g_a, facility_name, datim_id) %>%
  summarise(eligible_for_vl = n_distinct(ndr_patient_identifier[eligible_for_vl == "yes"])) %>%
  ungroup()

# ii. ART period
eligible_for_vl_agg_new <- tx_new_vl %>%
  filter(artstartdate >= as.Date("2024-10-01")) %>%
  group_by(ip_name, state, l_g_a, facility_name, datim_id, art_period) %>%
  summarise(eligible_for_vl = n_distinct(ndr_patient_identifier[eligible_for_vl == "yes"])) %>%
  ungroup()

# d. Rank the results for the eligible clients with viral load results
# Step 1: Get the list of those eligible clients with a viral load result
tx_new_vl_new <- tx_new_vl %>%
  filter(eligible_for_vl == "yes",
         !is.na(interpretation),
         duration_before_sample_collection_in_days > 30 # Remove those tests conducted before the clients were initiated on ART and at baseline
         )

# Step 2: Assign initial rank
tx_new_vl_new <- tx_new_vl_new %>%
  arrange(ndr_patient_identifier, date_sample_collected) %>% # Ensure ascending order
  group_by(ndr_patient_identifier) %>%
  mutate(date_sample_collected = as.Date(date_sample_collected),
         rank = rank(date_sample_collected, ties.method = "first")
         ) %>%
  ungroup()
  
# Step 3: Create Unique Identifiers for each tied value
tx_new_vl_new <- tx_new_vl_new %>%
  group_by(patient_id, date_sample_collected, result_mod, date_result_reported) %>%
  mutate(row_id = row_number()) %>%
  ungroup()

# Step 4: Remove one instance of tied values
tx_new_vl_new <- tx_new_vl_new %>%
  group_by(patient_id, date_sample_collected, result_mod, date_result_reported) %>%
  filter(row_id == min(row_id)) %>% # Keeps only one instance of a tie
  ungroup() %>%
  select(-row_id)

# Step 5: Rank the results again
tx_new_vl_new <- tx_new_vl_new %>%
  arrange(ndr_patient_identifier, date_sample_collected) %>% # Ensure ascending order
  group_by(ndr_patient_identifier) %>%
  mutate(rank = rank(date_sample_collected, ties.method = "first")) %>%
  ungroup()

# e. Evaluate the viral load results as per the guidelines
tx_new_vl_new <- tx_new_vl_new %>%
  # Sort the records using the ndr_patient_identifier
  mutate(viral_load_timing_status = 
           case_when(
             # In 2025, the eligibility criteria were updated to align with the National Guidelines, which recommend that clients newly initiating antiretroviral therapy (ART) undergo a viral load test six months after starting treatment.
             # 1. Timely Viral load tests
             # a. First viral load test
             rank == 1 & between(duration_before_sample_collection_in_days, 180, 200) ~ "timely",
             # b. Second viral Load Test
             # i. Suppressed clients
             rank == 2 & 
               (lag(interpretation) %in% c("undetectable", "low-level viraemia")) & 
                  (between(lag(duration_before_sample_collection_in_days), 180, 200)) &
                  (between(
                    time_length(
                      difftime(
                        as.Date(date_sample_collected, format = "%Y-%m-%d"), 
                        as.Date(lag(date_sample_collected), format = "%Y-%m-%d")), "days"),
                    180, 200)) ~ "timely",
             # c. Third Viral Load Tests
             # i. Persistent Viral Suppression
             rank == 3 & 
               (lag(interpretation, n = 1) %in% c("undetectable", "low-level viraemia") &
                  between(
                    time_length(
                      difftime(
                        as.Date(lag(date_sample_collected, n = 1), format = "%Y-%m-%d"), 
                        as.Date(lag(date_sample_collected, n = 2), format = "%Y-%m-%d")), "days"),
                    180, 200)) &
               (lag(interpretation, n = 2) %in% c("undetectable", "low-level viraemia") &
                  (between(lag(duration_before_sample_collection_in_days, n = 2), 180, 200))) &
               (between(
                 time_length(
                   difftime(
                     as.Date(date_sample_collected, format = "%Y-%m-%d"),
                     as.Date(lag(date_sample_collected), format = "%Y-%m-%d")), "days"),
                 365, 385)) ~ "timely",
             # ii. Second Result is Suppressed after the first one was unsuppressed
             rank == 3 & 
               ((lag(interpretation, n = 1) %in% c("undetectable", "low-level viraemia")) &
               (between(
                 time_length(
                   difftime(
                     as.Date(lag(date_sample_collected, n = 1), format = "%Y-%m-%d"), 
                     as.Date(lag(date_sample_collected, n = 2), format = "%Y-%m-%d")), "days"),
                 90, 110))) &  
               (lag(interpretation, n = 2) == "unsuppressed" & 
               between(lag(duration_before_sample_collection_in_days, n = 2), 180, 200)) &
               (between(
                 time_length(
                   difftime(
                     as.Date(date_sample_collected, format = "%Y-%m-%d"),
                     as.Date(lag(date_sample_collected), format = "%Y-%m-%d")),
                   "days"), 180, 200)) ~ "timely",
             # d. Unsuppressed clients
             rank > 1 &
               (lag(interpretation) == "unsuppressed") &
               (between(
                 time_length(
                   difftime(
                     as.Date(date_sample_collected, format = "%Y-%m-%d"),
                     as.Date(lag(date_sample_collected, n = 1), format = "%Y-%m-%d")),
                   "days"),
                 90, 110)) ~ "timely",
             
             # 2. Delayed Viral load tests
             # a. First viral load test
             rank == 1 & duration_before_sample_collection_in_days > 200 ~ "delayed",
             # b. For Second viral Load Test
             rank == 2 & 
               (lag(interpretation) %in% c("undetectable", "low-level viraemia") & 
                  (between(lag(duration_before_sample_collection_in_days), 180, 200))) &
               (time_length(
                 difftime(
                   as.Date(date_sample_collected, format = "%Y-%m-%d"), 
                   as.Date(lag(date_sample_collected), format = "%Y-%m-%d")), "days") > 200) ~ "delayed",
             # c. Third Viral Load Tests
             # i. Persistent Viral load Suppression
             rank == 3 & 
               (lag(interpretation, n = 1) %in% c("undetectable", "low-level viraemia")) &
               (between(
                 time_length(
                   difftime(
                     as.Date(lag(date_sample_collected, n = 1), format = "%Y-%m-%d"), 
                     as.Date(lag(date_sample_collected, n = 2), format = "%Y-%m-%d")), "days"),
                 180, 200)) &
               (lag(interpretation, n = 2) %in% c("undetectable", "low-level viraemia")) &
               (between(lag(duration_before_sample_collection_in_days, n = 2), 180, 200)) &
               (time_length(
                 difftime(
                   as.Date(date_sample_collected, format = "%Y-%m-%d"),
                   as.Date(lag(date_sample_collected), format = "%Y-%m-%d")),
                   "days") > 385) ~ "delayed",
             # ii. The second result shows viral suppression following an initial unsuppressed result.
             rank == 3 & 
               ((lag(interpretation, n = 1) %in% c("undetectable", "low-level viraemia")) &
                  (between(
                    time_length(
                      difftime(
                        as.Date(lag(date_sample_collected, n = 1), format = "%Y-%m-%d"), 
                        as.Date(lag(date_sample_collected, n = 2), format = "%Y-%m-%d")), "days"),
                    90, 110))) &  
               (lag(interpretation, n = 2) == "unsuppressed" & 
                  between(lag(duration_before_sample_collection_in_days, n = 2), 180, 200)) &
               (time_length(
                 difftime(
                   as.Date(date_sample_collected, format = "%Y-%m-%d"),
                   as.Date(lag(date_sample_collected), format = "%Y-%m-%d")),
                 "days") > 200) ~ "delayed",
             # d. Unsuppressed clients
             rank > 1 &
               (lag(interpretation) == "unsuppressed") &
               (time_length(
                 difftime(
                   as.Date(date_sample_collected, format = "%Y-%m-%d"),
                   as.Date(lag(date_sample_collected), format = "%Y-%m-%d")),
                 "days") > 110) ~ "delayed",
             
             # 3. Any other result
             TRUE ~ "early"
             )
         )


# Export this data in Excel
# write.xlsx(tx_new_vl_new, "tx_new_viral_load_monitoring_08-08-2025.xlsx")

# Get the line list for clients initiated on ART between October 2024 to September 2025
tx_new_vl_extract <- tx_new_vl_new %>%
  filter(artstartdate >= as.Date("2024-10-01")) %>%
  # Rename some variables
  rename(viral_load_timing = viral_load_timing_status)

# Export this data in Excel
write.xlsx(tx_new_vl_extract, "tx_new_viral_load_monitoring_08-08-2025.xlsx", sheetName = "Linelist")


# Evaluate the facilities
# 1. Categorize the viral load results - early, timely, and delayed
# a. Aggregate by Facility
tx_new_vl_agg <- tx_new_vl_extract %>%
  group_by(ip_name, state, l_g_a, facility_name, datim_id) %>%
  summarise(eligible_with_vl = n_distinct(ndr_patient_identifier), # NB: Baseline vl was excluded for this analysis
            total_vl_result = n(),
            early_sample_collection = sum(viral_load_timing == "early", na.rm = TRUE),
            timely_sample_collection = sum(viral_load_timing == "timely", na.rm = TRUE),
            delayed_sample_collection = sum(viral_load_timing == "delayed", na.rm = TRUE)
            ) %>%
  ungroup() %>%
  # Calculate the percentage of timely viral load tests
  mutate(average_number_of_results = round(total_vl_result / eligible_with_vl, digits = 1),
         percentage_timely_sample_collection = 
           case_when(
             # a. No reported case
             timely_sample_collection == 0 ~ 0,
             # b. There is a reported case
             timely_sample_collection >= 1 ~ round(100 * timely_sample_collection / total_vl_result, digits = 2),
             # c. Others
             TRUE ~ NA
             ),
         percentage_timely_sample_collection_score = 
           case_when(
             percentage_timely_sample_collection == 0 ~ 0,
             percentage_timely_sample_collection < 5 ~ 0.5,
             percentage_timely_sample_collection < 10 ~ 1,
             percentage_timely_sample_collection < 15 ~ 1.5,
             percentage_timely_sample_collection < 20 ~ 2,
             percentage_timely_sample_collection < 25 ~ 2.5,
             percentage_timely_sample_collection < 30 ~ 3,
             percentage_timely_sample_collection < 35 ~ 3.5,
             percentage_timely_sample_collection < 40 ~ 4,
             percentage_timely_sample_collection < 45 ~ 4.5,
             percentage_timely_sample_collection < 50 ~ 5,
             percentage_timely_sample_collection < 55 ~ 5.5,
             percentage_timely_sample_collection < 60 ~ 6,
             percentage_timely_sample_collection < 65 ~ 6.5,
             percentage_timely_sample_collection < 70 ~ 7,
             percentage_timely_sample_collection < 75 ~ 7.5,
             percentage_timely_sample_collection < 80 ~ 8,
             percentage_timely_sample_collection < 85 ~ 8.5,
             percentage_timely_sample_collection < 90 ~ 9,
             percentage_timely_sample_collection < 95 ~ 9.5,
             percentage_timely_sample_collection >= 95 ~ 10,
             TRUE ~ NA_real_
             )
         )

# b. Include the ART period
tx_new_vl_agg_new <- tx_new_vl_extract %>%
  group_by(ip_name, state, l_g_a, facility_name, datim_id, art_period) %>%
  summarise(eligible_with_vl = n_distinct(ndr_patient_identifier), # NB: Baseline vl was excluded for this analysis
            total_vl_result = n(),
            early_sample_collection = sum(viral_load_timing == "early", na.rm = TRUE),
            timely_sample_collection = sum(viral_load_timing == "timely", na.rm = TRUE),
            delayed_sample_collection = sum(viral_load_timing == "delayed", na.rm = TRUE)
            ) %>%
  ungroup() %>%
  # Calculate the percentage of timely viral load tests
  mutate(average_number_of_results = round(total_vl_result / eligible_with_vl, digits = 1),
         percentage_timely_sample_collection = 
           case_when(
             # a. No reported case
             timely_sample_collection == 0 ~ 0,
             # b. There is a reported case
             timely_sample_collection >= 1 ~ round(100 * timely_sample_collection / total_vl_result, digits = 2),
             # c. Others
             TRUE ~ NA
             ),
         percentage_timely_sample_collection_score = 
           case_when(
             percentage_timely_sample_collection == 0 ~ 0,
             percentage_timely_sample_collection < 5 ~ 0.5,
             percentage_timely_sample_collection < 10 ~ 1,
             percentage_timely_sample_collection < 15 ~ 1.5,
             percentage_timely_sample_collection < 20 ~ 2,
             percentage_timely_sample_collection < 25 ~ 2.5,
             percentage_timely_sample_collection < 30 ~ 3,
             percentage_timely_sample_collection < 35 ~ 3.5,
             percentage_timely_sample_collection < 40 ~ 4,
             percentage_timely_sample_collection < 45 ~ 4.5,
             percentage_timely_sample_collection < 50 ~ 5,
             percentage_timely_sample_collection < 55 ~ 5.5,
             percentage_timely_sample_collection < 60 ~ 6,
             percentage_timely_sample_collection < 65 ~ 6.5,
             percentage_timely_sample_collection < 70 ~ 7,
             percentage_timely_sample_collection < 75 ~ 7.5,
             percentage_timely_sample_collection < 80 ~ 8,
             percentage_timely_sample_collection < 85 ~ 8.5,
             percentage_timely_sample_collection < 90 ~ 9,
             percentage_timely_sample_collection < 95 ~ 9.5,
             percentage_timely_sample_collection >= 95 ~ 10,
             TRUE ~ NA_real_
             )
         )

# 2. The time taken before the first viral load sample is collected
# a. Aggregate
tx_new_first_vl_agg <- tx_new_vl_extract %>%
  filter(rank == 1) %>%
  group_by(ip_name, state, l_g_a, facility_name, datim_id) %>%
  summarise(number_of_vl_results = n(),
            min_time_to_first_vl = min(duration_before_sample_collection_in_days, na.rm = TRUE),
            max_time_to_first_vl = max(duration_before_sample_collection_in_days, na.rm = TRUE),
            average_time_to_first_vl = round(mean(duration_before_sample_collection_in_days, na.rm = TRUE), digits = 2),
            median_time_to_first_vl = round(median(duration_before_sample_collection_in_days, na.rm = TRUE), digits = 2),
            q1_time_to_first_vl = quantile(duration_before_sample_collection_in_days, 0.25, na.rm = TRUE),
            q3_time_to_first_vl = quantile(duration_before_sample_collection_in_days, 0.75, na.rm = TRUE)
            ) %>%
  ungroup() %>%
  # Include scores for the time to first vl
  mutate(
    iqr_time_to_first_vl = paste(q1_time_to_first_vl, q3_time_to_first_vl, sep = " - "),
    iqr_time_to_first_vl = paste0(iqr_time_to_first_vl, " days"),
    median_time_to_first_vl_score = 
           case_when(
             median_time_to_first_vl < 168 ~ 0,
             median_time_to_first_vl < 180 ~ 8,
             median_time_to_first_vl < 188 ~ 10,
             median_time_to_first_vl <= 200 ~ 6,
             median_time_to_first_vl <= 210 ~ 4,
             median_time_to_first_vl > 210 ~ 2,
             TRUE ~ NA
             )
         )

# b. ART Period
tx_new_first_vl_agg_new <- tx_new_vl_extract %>%
  filter(rank == 1) %>%
  group_by(ip_name, state, l_g_a, facility_name, datim_id, art_period) %>%
  summarise(number_of_vl_results = n(),
            min_time_to_first_vl = min(duration_before_sample_collection_in_days, na.rm = TRUE),
            max_time_to_first_vl = max(duration_before_sample_collection_in_days, na.rm = TRUE),
            average_time_to_first_vl = round(mean(duration_before_sample_collection_in_days, na.rm = TRUE), digits = 2),
            median_time_to_first_vl = round(median(duration_before_sample_collection_in_days, na.rm = TRUE), digits = 2),
            q1_time_to_first_vl = quantile(duration_before_sample_collection_in_days, 0.25, na.rm = TRUE),
            q3_time_to_first_vl = quantile(duration_before_sample_collection_in_days, 0.75, na.rm = TRUE)
            ) %>%
  ungroup() %>%
  # Include scores for the time to first vl
  mutate(
    iqr_time_to_first_vl = paste(q1_time_to_first_vl, q3_time_to_first_vl, sep = " - "),
    iqr_time_to_first_vl = paste0(iqr_time_to_first_vl, " days"),
    iqr_time_to_first_vl_score = 
      case_when(
        median_time_to_first_vl < 168 ~ 0,
        median_time_to_first_vl < 180 ~ 8,
        median_time_to_first_vl < 188 ~ 10,
        median_time_to_first_vl <= 200 ~ 6,
        median_time_to_first_vl <= 210 ~ 4,
        median_time_to_first_vl > 210 ~ 2,
        TRUE ~ NA
        )
    )

# c. By Rank
tx_new_first_vl_agg_rank <- tx_new_vl_extract %>%
  group_by(ip_name, state, l_g_a, facility_name, datim_id, art_period, rank) %>%
  summarise(number_of_vl_results = n(),
            min_time_to_vl = min(duration_before_sample_collection_in_days, na.rm = TRUE),
            max_time_to_vl = max(duration_before_sample_collection_in_days, na.rm = TRUE),
            average_time_to_vl = round(mean(duration_before_sample_collection_in_days, na.rm = TRUE), digits = 2),
            median_time_to_vl = round(median(duration_before_sample_collection_in_days, na.rm = TRUE), digits = 2),
            q1_time_to_vl = quantile(duration_before_sample_collection_in_days, 0.25, na.rm = TRUE),
            q3_time_to_vl = quantile(duration_before_sample_collection_in_days, 0.75, na.rm = TRUE)
            ) %>%
  ungroup() %>%
  mutate(
    iqr_time_to_vl = paste(q1_time_to_vl, q3_time_to_vl, sep = " - "),
    iqr_time_to_vl = paste0(iqr_time_to_vl, " days")
    )

# 4. VIRAL LOAD MONITORING SUMMARY FOR THE TX_NEW
tx_new_vl_summ_agg <- reduce(list(tx_new_agg, eligible_for_vl_agg, tx_new_vl_agg, tx_new_first_vl_agg),
                             left_join, 
                             by = c("ip_name", "state", "l_g_a", "facility_name", "datim_id")
                             ) %>%
  # Exclude the irrelevant columns
  select(-c(less_than_5, eligible_for_cd4))

# Include proportions
tx_new_vl_summ_agg <- tx_new_vl_summ_agg %>%
  mutate(tx_new_vl_uptake = 
           case_when(
             # a. No viral load result
             eligible_with_vl == 0 ~ 0,
             # b. eligible_with_vl >= 1
             eligible_with_vl >= 1 ~ round(100 * eligible_with_vl / eligible_for_vl, digits = 2),
             # c. Others
             TRUE ~ NA_real_
             ),
         tx_new_vl_uptake_score = 
           case_when(
             tx_new_vl_uptake == 0 ~ 0,
             tx_new_vl_uptake < 5 ~ 0.5,
             tx_new_vl_uptake < 10 ~ 1,
             tx_new_vl_uptake < 15 ~ 1.5,
             tx_new_vl_uptake < 20 ~ 2,
             tx_new_vl_uptake < 25 ~ 2.5,
             tx_new_vl_uptake < 30 ~ 3,
             tx_new_vl_uptake < 35 ~ 3.5,
             tx_new_vl_uptake < 40 ~ 4,
             tx_new_vl_uptake < 45 ~ 4.5,
             tx_new_vl_uptake < 50 ~ 5,
             tx_new_vl_uptake < 55 ~ 5.5,
             tx_new_vl_uptake < 60 ~ 6,
             tx_new_vl_uptake < 65 ~ 6.5,
             tx_new_vl_uptake < 70 ~ 7,
             tx_new_vl_uptake < 75 ~ 7.5,
             tx_new_vl_uptake < 80 ~ 8,
             tx_new_vl_uptake < 85 ~ 8.5,
             tx_new_vl_uptake < 90 ~ 9,
             tx_new_vl_uptake < 95 ~ 9.5,
             tx_new_vl_uptake >= 95 ~ 10,
             TRUE ~ NA_real_
             )
         ) %>%
  # Relocate some columns
  relocate(c(tx_new_vl_uptake, tx_new_vl_uptake_score), .after = eligible_with_vl)


# 5. VIRAL LOAD MONITORING SUMMARY FOR THE TX_NEW BY ART PERIOD
tx_new_vl_summ_agg_new <- reduce(list(tx_new_agg_new, eligible_for_vl_agg_new, tx_new_vl_agg_new, tx_new_first_vl_agg_new),
                                 left_join, 
                                 by = c("ip_name", "state", "l_g_a", "facility_name", "datim_id", "art_period")
                                 ) %>%
  # Exclude the irrelevant columns
  select(-c(less_than_5, eligible_for_cd4))

# Include proportions
tx_new_vl_summ_agg_new <- tx_new_vl_summ_agg_new %>%
  mutate(tx_new_vl_uptake = 
           case_when(
             # a. No viral load result
             eligible_with_vl == 0 ~ 0,
             # b. eligible_with_vl >= 1
             eligible_with_vl >= 1 ~ round(100 * eligible_with_vl / eligible_for_vl, digits = 2),
             # c. Others
             TRUE ~ NA_real_
             ),
         tx_new_vl_uptake_score = 
           case_when(
             tx_new_vl_uptake == 0 ~ 0,
             tx_new_vl_uptake < 5 ~ 0.5,
             tx_new_vl_uptake < 10 ~ 1,
             tx_new_vl_uptake < 15 ~ 1.5,
             tx_new_vl_uptake < 20 ~ 2,
             tx_new_vl_uptake < 25 ~ 2.5,
             tx_new_vl_uptake < 30 ~ 3,
             tx_new_vl_uptake < 35 ~ 3.5,
             tx_new_vl_uptake < 40 ~ 4,
             tx_new_vl_uptake < 45 ~ 4.5,
             tx_new_vl_uptake < 50 ~ 5,
             tx_new_vl_uptake < 55 ~ 5.5,
             tx_new_vl_uptake < 60 ~ 6,
             tx_new_vl_uptake < 65 ~ 6.5,
             tx_new_vl_uptake < 70 ~ 7,
             tx_new_vl_uptake < 75 ~ 7.5,
             tx_new_vl_uptake < 80 ~ 8,
             tx_new_vl_uptake < 85 ~ 8.5,
             tx_new_vl_uptake < 90 ~ 9,
             tx_new_vl_uptake < 95 ~ 9.5,
             tx_new_vl_uptake >= 95 ~ 10,
             TRUE ~ NA_real_
             )
         ) %>%
  # Relocate some columns
  relocate(c(tx_new_vl_uptake, tx_new_vl_uptake_score), .after = eligible_with_vl)

# Export this data in an Excel document
# i. Load the existing workbook
wb <- loadWorkbook("tx_new_viral_load_monitoring_08-08-2025.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "summary")
addWorksheet(wb, "art_period")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "summary", x = tx_new_vl_summ_agg)
writeData(wb, sheet = "art_period", x = tx_new_vl_summ_agg_new)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "tx_new_viral_load_monitoring_08-08-2025.xlsx", overwrite = TRUE)


# Score the viral load monitoring parameters for the TX_NEW
tx_new_vl_TA <- tx_new_vl_summ_agg %>%
  # Count the total number of areas assessed
  mutate(number_of_areas_assessed = rowSums(!is.na(across(ends_with("_score")))),
         # Calculate the total available scores
         total_available_points = number_of_areas_assessed * 10,
         # Calculate the total score by the facility
         total_score = rowSums(across(ends_with("_score")), na.rm = TRUE),
         # Calculate the percentage score
         percentage_tx_new_vl_TA_score = round(100 * total_score / total_available_points, digits = 2)
         )

tx_new_vl_score <- tx_new_vl_TA %>%
  select(ip_name, state, l_g_a, facility_name, datim_id, number_of_areas_assessed, total_available_points, total_score)

# Add the prefix 'tx_new_vl_'
tx_new_vl_score <- tx_new_vl_score %>%
  rename_with(.cols = number_of_areas_assessed:total_score, .fn = ~ paste0("tx_new_vl_", .x))
