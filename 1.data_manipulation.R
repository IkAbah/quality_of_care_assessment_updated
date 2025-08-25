library(readr)
library(dplyr)
library(purrr)
library(tidyverse)
library(openxlsx)
library(readxl)
library(janitor)
library(data.table)

# ADDITION OF MORE VARIABLES TO SOME REPORTS
# 1. PHARMACY REPORT
pharm_report <- `pharm_report_08-08-2025` %>%
  rename(datim_id = pharma_ods_datim_id,
         patient_id = hiv_enrollment_uuid,
         regimen_line = ods_hiv_regimen_type_description
         ) %>%
  mutate(ndr_patient_identifier = paste(datim_id, patient_id, sep = "_"),
         regimen_categrory = ifelse(regimen_line %in% c("Adult 1st Line",
                                                        "Paediatric 1st Line",
                                                        "Adult 3rd Line",
                                                        "ART First Line Adult",
                                                        "ART Second Line Adult",
                                                        "Third Line",
                                                        "ARV Prophylaxis for Pregnant Women",
                                                        "Adult 2nd Line",
                                                        "Paediatric 2nd Line",
                                                        "ARV Prophylaxis for Infants",
                                                        "ART First Line Children",
                                                        "ART Second Line Children"
                                                        ),
                                    "ARV", "Others"
                                    )
         )

# Save in an rds format
saveRDS(pharm_report, "pharm_report_mod.rds")

# 2. RADET
radet <- `radet_08-08-2025` %>%
  mutate(
    # Include the IP name for Calabar Municipal OSS
    ip_name = ifelse(facilityname == "Calabar Municipal  OSS", "CARE 1", ip_name),
    # Standardize the target groups
    target_group_new = 
      case_when(
        is.na(targetgroup) | targetgroup == "" ~ "Gen Pop", 
        targetgroup == "SEXUAL PARTNERS" ~ "SP",
        targetgroup == "TG0" ~ "TRANSGENDER",
        targetgroup == "PRISONS" ~ "PRISON",
        TRUE ~ targetgroup
        ),
    # Calculate the age and age groups
    age = round(time_length(difftime(as.Date(dateofcurrentartstatus, format = "%Y-%m-%d"), as.Date(dateofbirth, format = "%Y-%m-%d")), "years"), digits = 2),
    age_group = 
      case_when(
        age < 0 ~ "unknown",
        age < 5 ~ "0-4",
        age < 10 ~ "5-9",
        age < 15 ~ "10-14",
        age < 20 ~ "15-19",
        age < 25 ~ "20-24",
        age < 30 ~ "25-29",
        age < 35 ~ "30-34",
        age < 40 ~ "35-39",
        age < 45 ~ "40-44",
        age < 50 ~ "45-49",
        age < 55 ~ "50-54",
        age < 60 ~ "55-59",
        age < 65 ~ "60-64",
        age >= 65 ~ "65+",
        TRUE ~ "unknown"
        ),
    # Age at ART start
    age_at_art_start = round(time_length(difftime(as.Date(artstartdate, format = "%Y-%m-%d"), as.Date(dateofbirth, format = "%Y-%m-%d")), "years"), digits = 2),
    age_group_at_art_start = 
      case_when(
        age_at_art_start < 0 ~ "Unknown",
        age_at_art_start < 10 ~ "5-9",
        age_at_art_start < 15 ~ "10-14",
        age_at_art_start < 20 ~ "15-19",
        age_at_art_start < 25 ~ "20-24",
        age_at_art_start < 30 ~ "25-29",
        age_at_art_start < 35 ~ "30-34",
        age_at_art_start < 40 ~ "35-39",
        age_at_art_start < 45 ~ "40-44",
        age_at_art_start < 50 ~ "45-49",
        age_at_art_start < 55 ~ "50-54",
        age_at_art_start < 60 ~ "55-59",
        age_at_art_start < 65 ~ "60-64",
        age_at_art_start >= 65 ~ "65+",
        TRUE ~ "unknown"
        ),
    # Calculate duration on ART
    duration_on_art_days = time_length(difftime(as.Date(max(`radet_08-08-2025`$lastpickupdate), format = "%Y-%m-%d"), as.Date(artstartdate, format = "%Y-%m-%d")), "days"),
    duration_on_art_months = round(time_length(difftime(as.Date(max(`radet_08-08-2025`$lastpickupdate), format = "%Y-%m-%d"), as.Date(artstartdate, format = "%Y-%m-%d")), "months"), digits = 0),
    duration_on_art_group = 
      case_when(
        duration_on_art_months < 0 ~ "unknown",
        duration_on_art_months <= 12 ~ "<1year",
        duration_on_art_months <= 24 ~ "1-2years",
        duration_on_art_months <= 36 ~ "2-3years",
        duration_on_art_months <= 48 ~ "3-4years",
        duration_on_art_months <= 60 ~ "4-5years",
        duration_on_art_months <= 72 ~ "5-6years",
        duration_on_art_months <= 84 ~ "6-7years",
        duration_on_art_months <= 96 ~ "7-8years",
        duration_on_art_months <= 108 ~ "8-9years",
        duration_on_art_months <= 120 ~ "9-10years",
        duration_on_art_months > 120 ~ "10years+",
        TRUE ~ "unknown"
        ),
    # ART status classification
    tx_curr = ifelse((currentstatus %in% c("Active", "Active Restart"))
                     & (clientverificationoutcome %in% c("valid", "Valid") | clientverificationoutcome == ""),
                     "Yes", "No"
                     ),
    tx_new = ifelse(careentry != "Transfer-in" 
                    & (clientverificationoutcome %in% c("valid", "Valid") | clientverificationoutcome == "") 
                    & (artstartdate >= as.Date("2024-01-01")),
                    "Yes", "No"
                    ),
    # Calculate the Duration on ART before the VL sample was collected
    duration_on_art_in_days_before_sample_Collection = time_length(difftime(as.Date(dateofcurrentviralloadsample, format = "%Y-%m-%d"), as.Date(artstartdate, format = "%Y-%m-%d")), "days"),
    duration_on_art_in_months_before_sample_Collection = time_length(difftime(as.Date(dateofcurrentviralloadsample, format = "%Y-%m-%d"), as.Date(artstartdate, format = "%Y-%m-%d")), "months"),
    # ART regimen classification
    regimen_type_at_start = ifelse(grepl("DTG", regimenatstart, ignore.case = TRUE) | grepl("Dolutegravir", regimenatstart, ignore.case = TRUE), "DTG-based regimen", "Others"),
    current_regimen_type = ifelse(grepl("DTG", currentartregimen, ignore.case = TRUE) | grepl("Dolutegravir", currentartregimen, ignore.case = TRUE), "DTG-based regimen", "Others"),
    # Convert the Current VL result column to numeric variable
    current_viral_load = as.numeric(currentviralload),
    art_period = format(as.Date(artstartdate), "%b-%Y")
    ) %>%
  # Add row_id column
  rowid_to_column()

# Save in an rds format
saveRDS(radet, "radet_mod.rds")

# 3. LABORATORY RESULTS
# a. All the lab results
lab_result <- `lab_report_08-08-2025` %>%
  # Rename some variables for clarity
  rename(datim_id = ods_datim_id,
         patient_id = patient_uuid
         ) %>%
  # Include the ndr_patient_identifier
  mutate(ndr_patient_identifier = paste(datim_id, patient_id, sep = "_")) %>%
  relocate(ndr_patient_identifier, .after = patient_id)

# Save in an rds format
saveRDS(lab_result, "lab_result_mod.rds")

# b. CD4 tests
cd4_result  <- lab_result_mod %>%
  filter(test %in% c("Visitect CD4", "CD4"),
         result != ""
         ) %>%
  mutate(result = gsub("cell/pl|cell/mm3|`|_|-|\\\\|cells|,|\\?|CELLS", " ", result, ignore.case = TRUE),
         result = gsub(" ", "", result),
         result = trimws(result),
         result_mod = 
           case_when(
             as.numeric(result) < 200 | grepl("<", result) | result %in% c("LESSTHAN", "lessthan200") ~ "<200",
             as.numeric(result) >= 200 | result %in% c("=200", "GREATERTHAN200", "GRATERTHAN200") | grepl(">", result) ~ ">=200",
             TRUE ~ "no_result"
             ),
         ahd = 
           case_when(
             result_mod == "<200" ~ "yes",
             result_mod == ">=200" ~ "no",
             result_mod == "" | is.na(result_mod) ~ "no_result",
             TRUE ~ "no_result"
             )
         )

# Save in an rds format
saveRDS(cd4_result, "cd4_result_mod.rds")

# c. Viral load test
viral_load_result <- lab_result_mod %>%
  filter(test == "Viral Load",
         indication != "Confirmation for recent infection",
         result != ""
         ) %>%
  mutate(result = gsub(">\\s*|<\\s*|detected|cp|CP|cml|N.D|c|N/D|Copies/mL|,|copies|`|-|/ml\\s*|CP/ML", "", result),
         result = gsub(" ", "", result),
         result = trimws(result),
         result_mod = as.numeric(result),
         interpretation = case_when(result_mod < as.numeric(50) ~ "undetectable",
                                    result_mod < as.numeric(1000) ~ "low-level viraemia",
                                    result_mod >= as.numeric(1000) ~ "unsuppressed",
                                    is.na(result_mod) & (result %in% c("TND", "tnd", "TNF", "TMD", "t.n.d")) ~ "undetectable",
                                    is.na(result_mod) & result %in% c("NotDetected", "notdet", "ND", "nd", "ntdet", "ntdet", "NOTDETECT", "NOTDETECTED", "ntdec", "notdetec", "TMD") ~ "undetectable",
                                    TRUE ~ "unknown"
                                    ),
         tat_days = round(time_length(difftime(as.Date(date_result_reported, format = "%Y-%m-%d"), as.Date(date_sample_collected, format = "%Y-%m-%d")), "days"), digits = 0)
         )

# Save in an rds format
saveRDS(viral_load_result, "viral_load_result_mod.rds")

# d. TB test result
tb_test_result <- lab_result_mod %>%
  filter(test %in% c("AFB smear microscopy", 
                     "Gene Xpert", 
                     "TB LAMP",
                     "TB-LAM", 
                     "Chest X-ray", 
                     "TB LF LAM", 
                     "LF-LAM", 
                     "Sputum Smear",
                     "AFB microscopy"
                     ),
         result != ""
         )

# Save in an rds format
saveRDS(tb_test_result, "tb_test_result_mod.rds")

# d. CrAg results
crAg_result <- lab_result_mod %>%
  filter(test %in% c("Serum crAg", "CSF crAg", "Cryptococcal Antigen"),
         result != ""
         ) %>%
  # Map the results in the report
  mutate(new_result = 
           case_when(
             result %in% c("NEGATIVE",
                           "-",
                           "Neg",
                           "NAGETIVE",
                           "Non Reactive",
                           "NETATIVE",
                           "non-reactive",
                           "Nergative",
                           "_-",
                           "Negative",
                           "neg",
                           "NEGATINE",
                           "negative ",
                           "NAGATIVE",
                           "negative",
                           "NEGATIVES",
                           "Non reactive",
                           "ng",
                           "NRGATIVE",
                           " NEGATIVE",
                           "NEG",
                           "NEGATIVE ",
                           "nagetive",
                           "negetive",
                           "negtive",
                           "NEGTAIVE",
                           "Negative ",
                           "NEGETIVE",
                           "Negatve",
                           "Negetive",
                           "negaitive",
                           " NEGAIVE") ~ "negative",
             result %in% c("POSITIVE",
                           "POSITIVE ",
                           "positive",
                           "POS",
                           "positive ",
                           "P0SIT",
                           "Reactive",
                           "Positive",
                           "+") ~ "positive",
             TRUE ~ "invalid"
             )
         )

# Save in an rds format
saveRDS(crAg_result, "crAg_result_mod.rds")

# 4. HTS REPORT
# More manipulation
# 1. Standardize the date formats
# The reports were split based on the similarities in the date formats. 
# From preliminary review. ACE-1 and ACE-3 had date formats different from the d because of the differences in the date format

# a. ACE-1 and ACE-3
hts_report_ace1and3 <- `hts_report_08-08-2025` %>%
  filter(im %in% c("ACE-1", "ACE-3")) %>%
  # Standardize the dates
  # mutate(across(all_of(contains("date")), ~ as.Date(., format = "%d-%m-%y", origin = "1899-12-30")))
  mutate(across(all_of(contains("date")), ~ as.Date(.)))

# b. Other mechanisms
hts_report_others <- `hts_report_08-08-2025` %>%
  filter(!im %in% c("ACE-1", "ACE-3")) %>%
  # Standardize the dates
  mutate(across(all_of(contains("date")), ~ as.Date(.)))

# c. Merge both data frames
hts_report <- bind_rows(hts_report_ace1and3, hts_report_others)
      
# d. Include more variables for analysis
hts_report_new <- hts_report %>%
  dplyr::mutate(age = as.integer(age),
                # Define the Age groups using the original Age in the report
                age_group = 
                  case_when(
                    age < 0 ~ "unknown",
                    age < 1 ~ "<1",
                    age < 5 ~ "1-4",
                    age < 10 ~ "5-9",
                    age < 15 ~ "10-14",
                    age < 20 ~ "15-19",
                    age < 25 ~ "20-24",
                    age < 30 ~ "25-29",
                    age < 35 ~ "30-34",
                    age < 40 ~ "35-39",
                    age < 45 ~ "40-44",
                    age < 50 ~ "45-49",
                    age < 55 ~ "50-54",
                    age < 60 ~ "55-59",
                    age < 65 ~ "60-64",
                    age >= 65 ~ "65+",
                    TRUE ~ "unknown"
                    ),
                # Create a calculate Age field
                age_new = time_length(difftime(as.Date(dateofhivtesting), as.Date(dateofbirth)), "years"),
                # Define the Age groups
                age_group_new = 
                  case_when(
                    age_new < 0 ~ "unknown",
                    age_new < 1 ~ "<1",
                    age_new < 5 ~ "1-4",
                    age_new < 10 ~ "5-9",
                    age_new < 15 ~ "10-14",
                    age_new < 20 ~ "15-19",
                    age_new < 25 ~ "20-24",
                    age_new < 30 ~ "25-29",
                    age_new < 35 ~ "30-34",
                    age_new < 40 ~ "35-39",
                    age_new < 45 ~ "40-44",
                    age_new < 50 ~ "45-49",
                    age_new < 55 ~ "50-54",
                    age_new < 60 ~ "55-59",
                    age_new < 65 ~ "60-64",
                    age_new >= 65 ~ "65+",
                    TRUE ~ "unknown"
                    ),
                # Identify the clients eligible for Recent Infection testing, that is, clients who are 15 years and above
                eligible_for_recency_test = ifelse(finalhivtestresult == "Positive" & age_new >= 15, "yes", "no"),
                # Clean the Target group column
                target_group_new = ifelse(is.na(targetgroup), "Gen Pop", targetgroup)
                )

# Save this in an rds format
saveRDS(hts_report_new, "hts_report_mod.rds")

# 5. Get the facility list from the RADET
radet_fac_list <- radet_mod %>%
  group_by(ip_name, state, lga, facilityname, datim_id) %>%
  summarise(count = n()) %>%
  ungroup()

# 6. Get the max lastpickupdate and artstartdate from the RADET
max_lastpickupdate <- max(radet_mod$lastpickupdate)
max_artstartdate <- max(radet_mod$artstartdate)

# 7. Get the max Sample collection date from the Laboratory Report
max_samplecollectiondate <- max(lab_result_mod$date_sample_collected)

# 8. Date definitions
date_definition <- read.xlsx("C:\\Users\\ikechukwuka.abah\\OneDrive - Palladium International, LLC\\Documents\\Public Health Surveillance and HREC Support\\FY 25\\New_Implementation_Post_SWO\\weekly_calendar_20-08-2025.xlsx")

# Save in an rds format
saveRDS(date_definition, "period_definition.rds")


