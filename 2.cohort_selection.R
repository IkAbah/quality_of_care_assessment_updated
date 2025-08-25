# Determine the TX_CURR and TX_NEW from the RADET and HTS_TST_POS from the HTS Report
# a. TX_CURR
tx_curr <- radet_mod %>%
  filter((currentstatus %in% c("Active", "Active Restart")) & (clientverificationoutcome %in% c("valid", "Valid") | clientverificationoutcome == "")) %>%
  # select the relevant columns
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
         currentstatusdate,
         clientverificationoutcome,
         previousstatus,
         previousstatusdate,
         dateoftbscreened,
         tbscreeningtype,
         tbstatus,
         tbstatusoutcome,
         dateoftbsamplecollection,
         tbdiagnostictesttype,
         dateoftbdiagnosticresultreceived,
         tbdiagnosticresult,
         cleaned_tbdiagnosticresult_interpretation,
         tbtreatmentstartdate,
         tbtreatmenttype,
         tbcompletiondate,
         tbtreatmentoutcome,
         dateofiptstart,
         ipttype,
         iptcompletiondate,
         iptcompletionstatus,
         art_period
         ) %>%
  # categorise the clients
  mutate(category = ifelse(careentry != "Transfer-in" 
                           & (clientverificationoutcome %in% c("valid", "Valid") | clientverificationoutcome == "")
                           & artstartdate >= as.Date("2024-01-01"),
                           "tx_new", "art_experienced"
                           )
         )


# Classify the dates into weeks
# Step 1: Convert period_definition to data.table and format dates
weekly_calendar <- as.data.table(period_definition)
weekly_calendar[, start_date := as.Date(start_date)]
weekly_calendar[, end_date := as.Date(end_date)]

# Step 2: Prepare tx_curr as data.table and format dates
tx_curr <- as.data.table(tx_curr)
tx_curr[, artstartdate := as.Date(artstartdate)]

# Step 3: Create start and end columns for foverlaps
tx_curr[, `:=`(start = artstartdate, end = artstartdate)]
weekly_calendar[, `:=`(start = start_date, end = end_date)]

# Step 4: Set keys for fast non-equi join
setkey(weekly_calendar, start, end)

# Step 5: Perform non-equi join
classified <- foverlaps(tx_curr, weekly_calendar, by.x = c("start", "end"), by.y = c("start", "end"), type = "within", nomatch = NA)

# Step 6: Add classification results to tx_curr
tx_curr[, `:=`(week_index = classified$Index, period_id = classified$period_id)]

# Step 7: Remove helper columns
tx_curr[, c("start", "end") := NULL]

# Step 8: Get the period definition
tx_curr <- left_join(tx_curr, period_definition, by = "period_id") 


# Export this data in Excel
write.xlsx(tx_curr, "tx_curr_08-08-2025.xlsx")


# b. TX_NEW
tx_new <- radet_mod %>%
  filter(tx_new == "Yes") %>%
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
         tbdiagnosticresult,
         tbtreatmentstartdate,
         tbcompletiondate,
         tbtreatmenttype,
         tbtreatmentoutcome,
         dateofiptstart,
         ipttype,
         iptcompletiondate,
         iptcompletionstatus,
         art_period
         )

# Classify the dates into weeks
# Step 1: Convert period_definition to data.table and format dates
weekly_calendar <- as.data.table(period_definition)
weekly_calendar[, start_date := as.Date(start_date)]
weekly_calendar[, end_date := as.Date(end_date)]

# Step 2: Prepare tx_new as data.table and format dates
tx_new <- as.data.table(tx_new)
tx_new[, artstartdate := as.Date(artstartdate)]

# Step 3: Create start and end columns for foverlaps
tx_new[, `:=`(start = artstartdate, end = artstartdate)]
weekly_calendar[, `:=`(start = start_date, end = end_date)]

# Step 4: Set keys for fast non-equi join
setkey(weekly_calendar, start, end)

# Step 5: Perform non-equi join
classified <- foverlaps(tx_new, weekly_calendar, by.x = c("start", "end"), by.y = c("start", "end"), type = "within", nomatch = NA)

# Step 6: Add classification results to tx_new
tx_new[, `:=`(week_index = classified$Index, period_id = classified$period_id)]

# Step 7: Remove helper columns
tx_new[, c("start", "end") := NULL]

# Step 8: Get the period definition
tx_new <- left_join(tx_new, period_definition, by = "period_id") 

# Export this data in Excel
write.xlsx(tx_new, "tx_new_08-08-2025.xlsx")


# c. HTS_TST_POS
hts_tst_pos <- hts_report_mod %>%
  filter(dateofhivtesting >= as.Date("2024-01-01") & finalhivtestresult == "Positive") %>%
  # Select the relevant columns
  select(im,
         state,
         lga,
         facility,
         clientcode,
         datim_id,
         patientid,
         sex,
         age,
         dateofbirth,
         age_group,
         age_new,
         age_group_new,
         eligible_for_recency_test,
         target_group_new,
         maritalstatus,
         education,
         occupation,
         datevisit,
         indexclient,
         prepoffered,
         prepaccepted,
         previouslytested,
         targetgroup,
         testingsetting,
         counselingtype,
         pregnancystatus,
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
         entrypoint
         ) %>%
  # Identify clients without patient_id
  mutate(pid_status = ifelse(patientid == "", "no", "yes"),
         hts_tst_pos = ifelse((pid_status == "yes") & (finalhivtestresult == "Positive"), "yes", "no"),
         hts_period = format(as.Date(dateofhivtesting), "%b-%Y")
         ) %>%
  # Exclude clients without patient_id
  filter(pid_status == "yes")

# Classify the dates into weeks
# Step 1: Convert period_definition to data.table and format dates
weekly_calendar <- as.data.table(period_definition)
weekly_calendar[, start_date := as.Date(start_date)]
weekly_calendar[, end_date := as.Date(end_date)]

# Step 2: Prepare hts_tst_pos as data.table and format dates
hts_tst_pos <- as.data.table(hts_tst_pos)
hts_tst_pos[, dateofhivtesting := as.Date(dateofhivtesting)]

# Step 3: Create start and end columns for foverlaps
hts_tst_pos[, `:=`(start = dateofhivtesting, end = dateofhivtesting)]
weekly_calendar[, `:=`(start = start_date, end = end_date)]

# Step 4: Set keys for fast non-equi join
setkey(weekly_calendar, start, end)

# Step 5: Perform non-equi join
classified <- foverlaps(hts_tst_pos, weekly_calendar, by.x = c("start", "end"), by.y = c("start", "end"), type = "within", nomatch = NA)

# Step 6: Add classification results to hts_tst_pos
hts_tst_pos[, `:=`(week_index = classified$Index, period_id = classified$period_id)]

# Step 7: Remove helper columns
hts_tst_pos[, c("start", "end") := NULL]

# Step 8: Get the period definition
hts_tst_pos <- left_join(hts_tst_pos, period_definition, by = "period_id") 

# Export this data in Excel
write.xlsx(hts_tst_pos, "hts_tst_pos_08-08-2025.xlsx")
