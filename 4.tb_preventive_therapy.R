# DETERMINE THE UPTAKE OF TPT AMONG THE ACTIVE CLIENTS (TX_CURR)

# a. Remove trailing space from the tb_diagnostic_result column
tx_curr$tbdiagnosticresult <- str_trim(tx_curr$tbdiagnosticresult)

# b. Create a new data frame to assess the TPT uptake
tx_curr_tpt <- tx_curr %>%
  # Create a variable using the tb_diagnostic_test_type & tb_diagnostic_result
  mutate(code = as.character(paste(tbdiagnostictesttype, tbdiagnosticresult, sep = "_")))

# c. Map the results and the TB diagnostic methods accurately using the tb_result_map_doc
tx_curr_tpt <- left_join(tx_curr_tpt, tb_result_map_doc, by = "code") %>%
  mutate(new_code = paste(ndrpatientidentifier, new_result, sep = "_"))

# e. Eliminate the duplicates
# Step 1: Assign initial rank
tx_curr_tpt <- tx_curr_tpt %>%
  arrange(new_code) %>% # Ensure ascending order
  group_by(new_code) %>%
  mutate(rank = rank(new_code, ties.method = "first")) %>%
  ungroup()

# Step 2: Create Unique Identifiers for each tied value
tx_curr_tpt <- tx_curr_tpt %>%
  group_by(new_code) %>%
  mutate(row_id = row_number()) %>%
  ungroup()

# Step 3: Remove one instance of tied values
tx_curr_tpt <- tx_curr_tpt %>%
  group_by(new_code) %>%
  filter(row_id == min(row_id)) %>% # Keeps only one instance of a tie
  ungroup() %>%
  select(-row_id)


# Data Manipulation
tx_curr_tpt <- tx_curr_tpt %>%
  # Include the tb status of the clients
  mutate(
    # Re-map the tpt_type
    tpt_type_new = 
      case_when(
        ipttype %in% c("Isoniazid-(INH) 300mg", "Isoniazid (INH)", "Isoniazid 300mg", "Isoniazid 100mg", "Isoniazid-(INH) 100mg") ~ "INH",
        ipttype %in% c("Isoniazid and Rifampicin-(3HR)", "Isoniazid/Rifampicin(3HR)") ~ "3HR",
        ipttype %in% c("Isoniazid and Rifapentine-(3HP)", "Isoniazid/Rifampentine(3HP)")  ~ "3HP",
        ipttype %in% c("Isoniazid(300mg)/Pyridoxine(25mg)/Cotrimoxazole(960mg)", "Cotrimoxazole/Isoniazid/Pyridoxine Fixed Dose (CTX/INH/B6 FDC)-(QTIP)", "Cotrimoxazole/Isoniazid/Pyridoxine (960/300/25mg)") ~ "QTIP",
        TRUE ~ ipttype
        ),
    
    # Categorize the TB diagnostic results
    tb_diagnosed = 
      case_when(
        # a. Categorize the positive results
        new_result %in% c("Positive", 
                          "Suggestive of TB", 
                          "MTB detected RIF resistance not detected", 
                          "MTB detetcted RR not detected", 
                          "MTB detected RR detected", 
                          "MTB detected",
                          "MTB trace  RR indeterminate"
                          ) ~ "yes",
        # b. Categorise the negative results
        new_result %in% c("Negative",
                          "Not suggestive of TB",
                          "MTB not detected"
                          ) ~ "no",
        # c. Others
        TRUE ~ "unknown"
        ),
    
    # Identify clients who are eligible for TPT
    eligible_for_tpt = 
      case_when(
        # a. Already initiated on TPT
        !(is.na(dateofiptstart) | dateofiptstart == "") ~ "yes",
        # b. No signs or symptoms of TB with a diagnosis of TB at least 8 months ago
        (tbstatus == "No signs or symptoms of TB" | tbstatus == "") &
          (tb_diagnosed %in% c("no", "unknown") |
             (tb_diagnosed == "yes" &
                (round(
                  time_length(
                    difftime(
                      as.Date(max_lastpickupdate),
                      as.Date(dateoftbdiagnosticresultreceived)), "days"), digits = 1)
                 > 224))) ~ "yes",
        # c. Clients who have been on TB treatment for more than 8 months
        (round(
          time_length(
            difftime(
              as.Date(max_lastpickupdate),
              as.Date(tbtreatmentstartdate)), "days"), digits = 1)
         > 224) ~ "yes",
        # d. Presumptive TB with diagnosis of Tb for more than 8 months
        tbstatus == "Presumptive TB" & 
          (tb_diagnosed == "yes" & 
             (round(
               time_length(
                 difftime(
                   as.Date(max_lastpickupdate),
                   as.Date(dateoftbdiagnosticresultreceived)),"days"), digits = 1) 
              > 224)) ~ "yes",
        # e. Presumptive TB for more than 8 months with or without diagnosis of TB
        tbstatus == "Presumptive TB" & 
          tb_diagnosed != "yes" & 
          (round(
            time_length(
              difftime(
                as.Date(max_lastpickupdate),
                as.Date(dateoftbscreened)),"days"), digits = 1)
           > 224) ~ "yes",
        # f. Others
        TRUE ~ "no"
        ),
    
    # Replace the blank tpt_type with "unknown" for clients who have a date_of_tpt_start
    tpt_type = ifelse(!((is.na(dateofiptstart) | dateofiptstart == "")) & (ipttype == "" | is.na(ipttype)), "unknown", ipttype),
    
    # Identify clients who have initiated TPT
    tpt_initiated = ifelse(eligible_for_tpt == "yes" & !(dateofiptstart == "" | is.na(dateofiptstart)), "yes", "no"),
    
    # Identify those clients that should have completed TPT at the date the RADET was generated
    expected_tpt_completion = 
      case_when(
        # a. Consider clients on 3HP, whose TPT should span at least 12 weeks (Dose: 3 tablets weekly for 12 weeks, Total: 36 days)
        tpt_initiated == "yes" &
          (tpt_type_new == "3HP") &
          (round(
            time_length(
              difftime(
                as.Date(max_lastpickupdate),
                as.Date(dateofiptstart)),"days"), digits = 1) >= 36) ~ "yes",
        # b. Consider clients on 3HR, whose TPT should span at least 3 months (Dose: 1 tablets daily for 3 months, Total: 84 days)
        tpt_initiated == "yes" &
          (tpt_type_new == "3HR") &
          (round(
            time_length(
              difftime(
                as.Date(max_lastpickupdate),
                as.Date(dateofiptstart)),"days"), digits = 1) >= 84) ~ "yes",
        # c. Consider the other clients whose TPT is expected to span 6 - 8 months
        tpt_initiated == "yes"  & 
          (tpt_type_new %in% c("INH", "QTIP")) & 
          (round(
            time_length(
              difftime(
                as.Date(max_lastpickupdate),
                as.Date(dateofiptstart)),"days"), digits = 1) >= 168) ~ "yes",
        # d. Others
        TRUE ~ "no"
      ),
    
    # Identify clients who completed TPT
    tpt_completed = 
      ifelse(
        (expected_tpt_completion == "yes") &
          !(iptcompletiondate == "" | is.na(iptcompletiondate)) &
          ((iptcompletionstatus %in% c("Treatment Completed", "Treatment completed", "TPT COMPLETED", "TPT Completed")) | (iptcompletionstatus == "")) &
          (iptcompletiondate <= max_lastpickupdate), # Eliminate future values in the tpt_completion_date variable
        "yes", 
        "no"
        ),
    
    # Identify clients with negative outcomes
    negative_tpt_ouctomes = 
      ifelse(
        expected_tpt_completion == "yes" &
          !(iptcompletiondate == "" | is.na(iptcompletiondate)) &
          (iptcompletionstatus %in% c("Developed active TB", "Lost to follow up", "Stopped IPT", "Stopped TPT", "Died", "IIT")) &
          (iptcompletiondate <= max_lastpickupdate), 
        "yes", "no"
        ),
    
    # Identify clients with future values in the tpt_completion_date variable
    tpt_completion_future_date = 
      ifelse(
        !(iptcompletiondate == "" | is.na(iptcompletiondate)) &
          (iptcompletiondate > max_lastpickupdate), # Eliminate future values in the tpt_completion_date variable
        "yes", 
        "no"
        ),
    
    # Calculate the duration of TPT
    duration_of_tpt = 
      ifelse(
        tpt_completed == "yes" & (iptcompletiondate > dateofiptstart), 
        round(
          time_length(
            difftime(
              as.Date(iptcompletiondate, format = "%Y-%m-%d"),
              as.Date(dateofiptstart, format = "%Y-%m-%d")), "days"), 
          digits = 1),
        NA_real_
        ),
    
    # Identify clients who completed TPT within the stipulated duration
    timely_tpt_completion = 
      case_when(
        # a. 3HP
        (tpt_completed == "yes") & (tpt_type_new == "3HP") & (duration_of_tpt == 36) ~ "yes", 
        # b. 3HR
        (tpt_completed == "yes") & (tpt_type_new == "3HR") & (duration_of_tpt == 84) ~ "yes", 
        # c. INH and QTIP
        (tpt_completed == "yes") & (tpt_type_new %in% c("INH", "QTIP")) & (duration_of_tpt == 168) ~ "yes",
        # d. Consider the clients that have not been started on TPT
        (is.na(dateofiptstart) | dateofiptstart == "") ~ "tpt_not_initiated",
        # d. Consider the clients that are yet to complete TPT
        tpt_initiated == "yes" & (is.na(iptcompletiondate) | iptcompletiondate == "")  ~ "tpt_not_completed",
        # e. Consider the clients who did not complete due to other reasons
        (tpt_initiated == "yes" & iptcompletionstatus %in% c("Developed active TB", "Lost to follow up", "Stopped IPT", "Stopped TPT", "Died", "IIT")) ~ iptcompletionstatus,
        # f. Others
        TRUE ~ "no"
        ),
    
    # Define the TPT start period
    tpt_period = format(as.Date(dateofiptstart), "%b-%Y")
    )

# Export this line list in Excel
write.xlsx(tx_curr_tpt, "tpt_assessment_08-08-2025.xlsx", sheetName = "line_list")

# SUMMARISE THE DATA BY FACILITY
tx_curr_tpt_agg <- tx_curr_tpt %>%
  group_by(ip_name, state, lga, facilityname, datim_id) %>%
  summarise(tx_curr = n_distinct(ndrpatientidentifier),
            eligible_for_tpt = n_distinct(ndrpatientidentifier[eligible_for_tpt == "yes"]),
            tpt_initiated = n_distinct(ndrpatientidentifier[tpt_initiated == "yes"]),
            expected_tpt_completion = n_distinct(ndrpatientidentifier[expected_tpt_completion == "yes"]),
            negative_tpt_ouctomes = n_distinct(ndrpatientidentifier[negative_tpt_ouctomes == "yes"]),
            tpt_completed = n_distinct(ndrpatientidentifier[tpt_completed == "yes"]),
            tpt_completion_future_date = n_distinct(ndrpatientidentifier[tpt_completion_future_date == "yes"]),
            timely_tpt_completion = n_distinct(ndrpatientidentifier[timely_tpt_completion == "yes"])
            ) %>%
  ungroup() %>%
  # Calculate some proportions
  mutate(
    tpt_uptake = 
      case_when(
        # a. No client was initiated on TPT
        tpt_initiated == 0 ~ 0,
        # b. There are clients initiated on TPT
        tpt_initiated >= 1 ~ round(100 * tpt_initiated / eligible_for_tpt, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    tpt_uptake_score = 
      case_when(
        tpt_uptake == 0 ~ 0,
        tpt_uptake < 5 ~ 0.5,
        tpt_uptake < 10 ~ 1,
        tpt_uptake < 15 ~ 1.5,
        tpt_uptake < 20 ~ 2,
        tpt_uptake < 25 ~ 2.5,
        tpt_uptake < 30 ~ 3,
        tpt_uptake < 35 ~ 3.5,
        tpt_uptake < 40 ~ 4,
        tpt_uptake < 45 ~ 4.5,
        tpt_uptake < 50 ~ 5,
        tpt_uptake < 55 ~ 5.5,
        tpt_uptake < 60 ~ 6,
        tpt_uptake < 65 ~ 6.5,
        tpt_uptake < 70 ~ 7,
        tpt_uptake < 75 ~ 7.5,
        tpt_uptake < 80 ~ 8,
        tpt_uptake < 85 ~ 8.5,
        tpt_uptake < 90 ~ 9,
        tpt_uptake < 95 ~ 9.5,
        tpt_uptake >= 95 ~ 10,
        TRUE ~ NA
        ),
    expected_tpt_completion_adjusted = expected_tpt_completion - negative_tpt_ouctomes,
    tpt_completion_rate = 
      case_when(
        # a. No client completed TPT
        tpt_completed == 0 ~ 0,
        # b. There are clients who completed TPT
        tpt_completed >= 1 ~ round(100 * tpt_completed / expected_tpt_completion_adjusted, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    tpt_completion_rate_score = 
      case_when(
        tpt_completion_rate == 0 ~ 0,
        tpt_completion_rate < 5 ~ 0.5,
        tpt_completion_rate < 10 ~ 1,
        tpt_completion_rate < 15 ~ 1.5,
        tpt_completion_rate < 20 ~ 2,
        tpt_completion_rate < 25 ~ 2.5,
        tpt_completion_rate < 30 ~ 3,
        tpt_completion_rate < 35 ~ 3.5,
        tpt_completion_rate < 40 ~ 4,
        tpt_completion_rate < 45 ~ 4.5,
        tpt_completion_rate < 50 ~ 5,
        tpt_completion_rate < 55 ~ 5.5,
        tpt_completion_rate < 60 ~ 6,
        tpt_completion_rate < 65 ~ 6.5,
        tpt_completion_rate < 70 ~ 7,
        tpt_completion_rate < 75 ~ 7.5,
        tpt_completion_rate < 80 ~ 8,
        tpt_completion_rate < 85 ~ 8.5,
        tpt_completion_rate < 90 ~ 9,
        tpt_completion_rate < 95 ~ 9.5,
        tpt_completion_rate >= 95 ~ 10,
        TRUE ~ NA
        ),
    percentage_timely_tpt_completion = 
      case_when(
        # a. timely_tpt_completion == 0
        timely_tpt_completion == 0 ~ 0, 
        # b. timely_tpt_completion >= 1
        timely_tpt_completion >= 1 ~ round(100 * timely_tpt_completion / tpt_completed, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    timely_tpt_completion_score = 
      case_when(
        percentage_timely_tpt_completion == 0 ~ 0,
        percentage_timely_tpt_completion < 5 ~ 0.5,
        percentage_timely_tpt_completion < 10 ~ 1,
        percentage_timely_tpt_completion < 15 ~ 1.5,
        percentage_timely_tpt_completion < 20 ~ 2,
        percentage_timely_tpt_completion < 25 ~ 2.5,
        percentage_timely_tpt_completion < 30 ~ 3,
        percentage_timely_tpt_completion < 35 ~ 3.5,
        percentage_timely_tpt_completion < 40 ~ 4,
        percentage_timely_tpt_completion < 45 ~ 4.5,
        percentage_timely_tpt_completion < 50 ~ 5,
        percentage_timely_tpt_completion < 55 ~ 5.5,
        percentage_timely_tpt_completion < 60 ~ 6,
        percentage_timely_tpt_completion < 65 ~ 6.5,
        percentage_timely_tpt_completion < 70 ~ 7,
        percentage_timely_tpt_completion < 75 ~ 7.5,
        percentage_timely_tpt_completion < 80 ~ 8,
        percentage_timely_tpt_completion < 85 ~ 8.5,
        percentage_timely_tpt_completion < 90 ~ 9,
        percentage_timely_tpt_completion < 95 ~ 9.5,
        percentage_timely_tpt_completion >= 95 ~ 10,
        TRUE ~ NA
        )
    ) %>%
  # Rename some variables
  rename(facility_name = facilityname,
         l_g_a = lga)


# EVALUATE THE TPT UPTAKE BY ART START DATE
tpt_uptake_agg <- tx_curr_tpt %>%
  group_by(ip_name, state, lga, facilityname, datim_id, art_period) %>%
  summarise(tx_curr = n_distinct(ndrpatientidentifier),
            eligible_for_tpt = n_distinct(ndrpatientidentifier[eligible_for_tpt == "yes"]),
            tpt_initiated = n_distinct(ndrpatientidentifier[tpt_initiated == "yes"]),
            ) %>%
  ungroup() %>%
  # Calculate some proportions
  mutate(
    tpt_uptake = 
      case_when(
        # a. No client was initiated on TPT
        tpt_initiated == 0 ~ 0,
        # b. There are clients initiated on TPT
        tpt_initiated >= 1 ~ round(100 * tpt_initiated / eligible_for_tpt, digits = 2),
        # c. Others
        TRUE ~ NA
        )
    )


# EVALUATE THE TPT COMPLETION RATE BY IPT START DATE
tpt_completion_agg <- tx_curr_tpt %>%
  filter(!is.na(tpt_period)) %>%
  group_by(ip_name, state, lga, facilityname, datim_id, tpt_period) %>%
  summarise(expected_tpt_completion = n_distinct(ndrpatientidentifier[expected_tpt_completion == "yes"]),
            negative_tpt_ouctomes = n_distinct(ndrpatientidentifier[negative_tpt_ouctomes == "yes"]),
            tpt_completed = n_distinct(ndrpatientidentifier[tpt_completed == "yes"]),
            timely_tpt_completion = n_distinct(ndrpatientidentifier[timely_tpt_completion == "yes"])
            ) %>%
  ungroup() %>%
  # Calculate some proportions
  mutate(
    expected_tpt_completion_adjusted = expected_tpt_completion - negative_tpt_ouctomes,
    tpt_completion_rate = 
      case_when(
        # a. No client completed TPT
        tpt_completed == 0 ~ 0,
        # b. There are clients who completed TPT
        tpt_completed >= 1 ~ round(100 * tpt_completed / expected_tpt_completion_adjusted, digits = 2),
        # c. Others
        TRUE ~ NA
        ),
    percentage_timely_tpt_completion = 
      case_when(
        # a. timely_tpt_completion == 0
        timely_tpt_completion == 0 ~ 0, 
        # b. timely_tpt_completion >= 1
        timely_tpt_completion >= 1 ~ round(100 * timely_tpt_completion / tpt_completed, digits = 2),
        # c. Others
        TRUE ~ NA
        )
    ) %>%
  # Rename some variables
  rename(facility_name = facilityname,
         l_g_a = lga) %>%
  # Rearrange the variables
  select(ip_name, 
         state, 
         l_g_a, 
         facility_name, 
         datim_id, 
         tpt_period,
         expected_tpt_completion,
         negative_tpt_ouctomes, 
         expected_tpt_completion_adjusted,
         tpt_completed,
         timely_tpt_completion,
         tpt_completion_rate,
         percentage_timely_tpt_completion
         )


# EVALUATE THE TREATMENT DURATION ACROSS DIFFERENT TPT REGIMENS
duration_of_tpt <- tx_curr_tpt %>%
  filter(tpt_completed == "yes",
         duration_of_tpt >= 0 # This was included to exclude the wrongly documented dates for TPT initiation and completion
         ) %>%
  group_by(ip_name, state, lga, facilityname, datim_id, tpt_type_new) %>%
  summarise(number_completed = n(), # The number of clients that have completed TPT
            timely_tpt_completion = sum(timely_tpt_completion == "yes", na.rm = TRUE), # The number of clients that completed TPT within the expected time
            min_duration_of_tpt_days = min(duration_of_tpt, na.rm = TRUE), # Minimum duration of TPT
            q1_duration_of_tpt_days = round(quantile(duration_of_tpt, 0.25, na.rm = TRUE), digits = 0),# 25th percentile of TPT duration
            mean_duration_of_tpt_days = round(mean(duration_of_tpt, na.rm = TRUE), digits = 0), # Average duration of TPT
            median_duration_of_tpt_days = round(median(duration_of_tpt, na.rm = TRUE), digits = 0), # Median duration of TPT
            q3_duration_of_tpt_days = round(quantile(duration_of_tpt, 0.75, na.rm = TRUE), digits = 0), # 75th percentile of TPT duration
            max_duration_of_tpt_days = max(duration_of_tpt, na.rm = TRUE) # Maximum duration of TPT
            ) %>%
  ungroup() %>%
  mutate(percentage_timely_tpt_completion = ifelse(timely_tpt_completion == 0, 0, round(100 * timely_tpt_completion / number_completed, digits = 2)),
         interquartile_range_duration_on_treatment = paste(q1_duration_of_tpt_days, q3_duration_of_tpt_days, sep = " - "),
         assess_mean_duration_of_tpt = 
           case_when(
             # a. For INH and QTIP
             (tpt_type_new %in% c("INH", "QTIP")) & (mean_duration_of_tpt_days >= 168) & (mean_duration_of_tpt_days <= 180) ~ "compliant",
             # b. For 3HP
             (tpt_type_new == "3HP") & (mean_duration_of_tpt_days == 36) ~ "compliant",
             # c. For 3HR
             (tpt_type_new == "3HR") & (mean_duration_of_tpt_days == 84) ~ "compliant",
             # d. Where the tpt_type is unknown
             tpt_type_new == "unknown" ~ "not_assessed",
             # d. Other categories
             TRUE ~ "non-compliant"
             )
         # duration_of_tpt_status = paste0(mean_duration_of_tpt_days, " days", " (", assess_mean_duration_of_tpt, ")")
         )


# COMPREHENSIVE ASSESSMENT OF TPT REGIMEN USAGE ACROSS FACILITIES
duration_of_tpt_assessment <- duration_of_tpt %>%
  select(ip_name, state, lga, facilityname, datim_id, tpt_type_new, assess_mean_duration_of_tpt) %>%
  pivot_wider(names_from = tpt_type_new,
              values_from = assess_mean_duration_of_tpt
              ) %>%
  mutate(regimen_used = rowSums(!is.na(across(c("INH", "3HP", "3HR", "QTIP")))),
         compliance_score = rowSums(across(c("INH", "3HP", "3HR", "QTIP"), ~ tolower(.x) == "compliant", .names = "check_{.col}"), na.rm = TRUE),
         # Another option: compliance_score = rowSums(across(c("INH", "3HP", "3HR", "QTIP"), ~ grepl("^compliant$", as.character(.x), ignore.case = TRUE)), na.rm = TRUE)),
         percentage_compliance = 
           case_when(
             # a. compliance_score == 0
             compliance_score == 0 ~ 0,
             # b. compliance_score >= 1
             compliance_score >= 1 ~ round(100 * compliance_score / regimen_used),
             # c. Other categories
             TRUE ~ NA
             ),
         percentage_compliance_score = 
           case_when(
             percentage_compliance == 0 ~ 0,
             percentage_compliance < 5 ~ 0.5,
             percentage_compliance < 10 ~ 1,
             percentage_compliance < 15 ~ 1.5,
             percentage_compliance < 20 ~ 2,
             percentage_compliance < 25 ~ 2.5,
             percentage_compliance < 30 ~ 3,
             percentage_compliance < 35 ~ 3.5,
             percentage_compliance < 40 ~ 4,
             percentage_compliance < 45 ~ 4.5,
             percentage_compliance < 50 ~ 5,
             percentage_compliance < 55 ~ 5.5,
             percentage_compliance < 60 ~ 6,
             percentage_compliance < 65 ~ 6.5,
             percentage_compliance < 70 ~ 7,
             percentage_compliance < 75 ~ 7.5,
             percentage_compliance < 80 ~ 8,
             percentage_compliance < 85 ~ 8.5,
             percentage_compliance < 90 ~ 9,
             percentage_compliance < 95 ~ 9.5,
             percentage_compliance >= 95 ~ 10,
             TRUE ~ NA
             )
         ) %>%
  # Rename some variables
  rename(facility_name = facilityname,
         l_g_a = lga)

# Include the summarized data to the same workbook
# i. Load the existing workbook
wb <- loadWorkbook("tpt_assessment_08-08-2025.xlsx")
# ii. Create a new worksheet name
addWorksheet(wb, "summary")
addWorksheet(wb, "tpt_type")
# iii. Write the data frame to the new sheet
writeData(wb, sheet = "summary", x = tx_curr_tpt_agg)
writeData(wb, sheet = "tpt_type", x = duration_of_tpt_assessment)
# iv. Save the changes to the Workbook
saveWorkbook(wb, "tpt_assessment_08-08-2025.xlsx", overwrite = TRUE)


# COMPILE THE SCORE FOR THIS THEMATIC AREA
# a. Aggregate the TX_CURR by Category, that is, TX_NEW and ART-experienced
tx_curr_agg <- tx_curr %>%
  group_by(ip_name, state, lga, facilityname, datim_id, category) %>%
  summarise(tx_curr = n()) %>%
  ungroup() %>%
  pivot_wider(names_from = category, values_from = tx_curr, values_fill = 0) %>%
  mutate(tx_curr = art_experienced  + tx_new) %>%
  # Rename some variables
  rename(l_g_a = lga,
         facility_name = facilityname
         )

# Merge all the tables
tpt_TA <- reduce(list(tx_curr_agg, tx_curr_tpt_agg, duration_of_tpt_assessment), left_join, by = c("ip_name", "state", "l_g_a", "facility_name", "datim_id")) %>%
  # Exclude the tx_curr.y
  select(-tx_curr.y) %>%
  # Rename some columns
  rename(tx_curr = tx_curr.x) %>%
  # Count the total number of areas assessed
  mutate(number_of_areas_assessed = rowSums(!is.na(across(ends_with("_score")))),
         # Calculate the total available scores
         total_available_points = number_of_areas_assessed * 10,
         # Calculate the total score by the facility
         total_score = rowSums(across(ends_with("_score")), na.rm = TRUE),
         # Calculate the percentage score
         percentage_tpt_TA_score = round(100 * total_score / total_available_points, digits = 2)
         )

tpt_score <- tpt_TA %>%
  select(ip_name, state, l_g_a, facility_name, datim_id, number_of_areas_assessed, total_available_points, total_score)

# Add the prefix 'tpt_'
tpt_score <- tpt_score %>%
  rename_with(.cols = number_of_areas_assessed:total_score, .fn = ~ paste0("tpt_", .x))

