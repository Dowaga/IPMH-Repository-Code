# Header -----------------------------------------------------------------------

# Author(s): Dowaga
# Date: December 7, 2026
# This is a script to prepare a cleaned Infant HIV Result Form
# that's ready for analysis, manuscript writing, and sharing 

# Setup ------------------------------------------------------------------------
# Reference source codes & other dependencies:
source("Dependencies.R")
source("DataTeam_ipmh.R")
source("data_import.R")


#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# INFANT HIV RESULTS FORM: DATA CLEANING, QUALITY CONTROL AND EXPORT
# Population: Infants born to participants living with HIV at enrollment
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 1. only keep the databases we need----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
rm(list = setdiff(ls(), c("ppw_rct_df", "ppw_sae_df","ipmh_filepath",
                          "data_freeze", "clean_dir")))


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 2. Create visit type from redcap event names and filter Enrollment----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

ppw_rct_df <- ppw_rct_df %>% 
    mutate(
        visit_type = case_when(
            grepl("Enrollment", redcap_event_name) ~ "Enrollment",
            grepl("6 Weeks", redcap_event_name) ~ "6 Weeks",
            grepl("14 Weeks", redcap_event_name) ~ "14 Weeks", 
            grepl("6 Months", redcap_event_name) ~ "6 Months",
            TRUE ~ NA_character_
        )) 

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 3. Create enrollment HIV Status----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

ppw_rct_df <- ppw_rct_df %>%
    group_by(clt_ptid) %>%
    mutate(
        enrollment_hiv_status = case_when(
            any(
                visit_type == "Enrollment" &
                    med_pastdiag___2 == "Checked",
                na.rm = TRUE
            ) ~ "LHIV",
            
            TRUE ~ "HIV-negative"
        )
    ) %>%
    ungroup()


#==============================================================================
# 4. SELECT INFANT HIV RESULTS RECORDS
#==============================================================================

infant_hiv_results_df <- ppw_rct_df %>%
    filter(enrollment_hiv_status == "LHIV") %>%
    select(
        clt_ptid,
        clt_study_site,
        clt_date,
        visit_type,
        enrollment_hiv_status,
        nda_pcr_hiv,
        starts_with("bhiv_"),
        infant_hiv_results_form_complete
    )

# Check selected population
infant_hiv_results_df %>%
    distinct(clt_ptid, enrollment_hiv_status) %>%
    count(enrollment_hiv_status)

# Check number of records and participants
nrow(infant_hiv_results_df)

infant_hiv_results_df %>%
    summarise(
        n_records = n(),
        n_participants = n_distinct(clt_ptid),
        n_sites = n_distinct(clt_study_site)
    )


#==============================================================================
# 5. STANDARDIZE WHETHER FIRST INFANT HIV PCR TEST WAS CONDUCTED
# 1 = Yes
# 0 = No
#==============================================================================

infant_hiv_results_df <- infant_hiv_results_df %>%
    mutate(
        pcr_test_conducted = case_when(
            as.character(nda_pcr_hiv) %in% c("Yes", "1") ~ 1,
            as.character(nda_pcr_hiv) %in% c("No", "0") ~ 0,
            TRUE ~ NA_real_
        )
    )

# QC: Check missing or unrecognized PCR test responses
pcr_conducted_missing_qc <- infant_hiv_results_df %>%
    filter(is.na(nda_pcr_hiv) | is.na(pcr_test_conducted)) %>%
    select(clt_ptid, visit_type, nda_pcr_hiv, pcr_test_conducted)

# Check distribution
infant_hiv_results_df %>%
    count(nda_pcr_hiv, pcr_test_conducted)


#==============================================================================
# 6. STANDARDIZE DATE OF FIRST INFANT HIV TEST
# Applicable when nda_pcr_hiv = Yes
# Original REDCap date format: dd/mm/yyyy
#==============================================================================

infant_hiv_results_df <- infant_hiv_results_df %>%
    mutate(
        inf_pcrsample_date = case_when(
            pcr_test_conducted == 1 ~ ymd(as.character(bhiv_test_date)),
            TRUE ~ as.Date(NA)
        )
    )

# QC: Invalid or unparseable PCR test dates
pcr_date_invalid_qc <- infant_hiv_results_df %>%
    filter(
        !is.na(bhiv_test_date) &
            is.na(inf_pcrsample_date) &
            pcr_test_conducted == 1
    ) %>%
    select(
        clt_ptid, visit_type, nda_pcr_hiv,
        bhiv_test_date, inf_pcrsample_date
    )

# QC: PCR test date missing despite test being conducted
pcr_date_missing_qc <- infant_hiv_results_df %>%
    filter(
        pcr_test_conducted == 1,
        is.na(bhiv_test_date)
    ) %>%
    select(clt_ptid, visit_type, bhiv_test_date)

# QC: PCR test date entered despite test not being conducted
pcr_date_not_applicable_qc <- infant_hiv_results_df %>%
    filter(
        pcr_test_conducted == 0,
        !is.na(bhiv_test_date)
    ) %>%
    select(clt_ptid, visit_type, nda_pcr_hiv, bhiv_test_date)


#==============================================================================
# 7. STANDARDIZE INFANT HIV TEST METHOD
# 1 = Rapid test
# 2 = PCR test
# 98 = Test not done
#==============================================================================

infant_hiv_results_df <- infant_hiv_results_df %>%
    mutate(
        pcr_test_method = case_when(
            as.character(bhiv_test_method) %in% c("1", "Rapid test") ~
                "Rapid test",
            as.character(bhiv_test_method) %in% c("2", "PCR test") ~
                "PCR test",
            as.character(bhiv_test_method) %in% c("98", "Test not done") ~
                "Test not done",
            TRUE ~ NA_character_
        )
    )

# QC: Missing test method despite PCR test being reported as conducted
pcr_method_missing_qc <- infant_hiv_results_df %>%
    filter(
        pcr_test_conducted == 1,
        is.na(pcr_test_method)
    ) %>%
    select(
        clt_ptid, visit_type, nda_pcr_hiv,
        bhiv_test_method, pcr_test_method
    )

# QC: Test method recorded when PCR test was not conducted
pcr_method_not_applicable_qc <- infant_hiv_results_df %>%
    filter(
        pcr_test_conducted == 0,
        !is.na(bhiv_test_method)
    ) %>%
    select(
        clt_ptid, visit_type, nda_pcr_hiv,
        bhiv_test_method, pcr_test_method
    )

# QC: Unrecognized test method
pcr_method_invalid_qc <- infant_hiv_results_df %>%
    filter(
        !is.na(bhiv_test_method),
        is.na(pcr_test_method)
    ) %>%
    select(clt_ptid, visit_type, bhiv_test_method)


#==============================================================================
# 8. STANDARDIZE FIRST INFANT HIV TEST RESULT
# 0 = HIV negative
# 1 = HIV positive
# 2 = Indeterminate
# 3 = Results not available yet
# 4 = Not done
#==============================================================================

infant_hiv_results_df <- infant_hiv_results_df %>%
    mutate(
        pcr_test_result = case_when(
            pcr_test_conducted == 1 &
                as.character(bhiv_test_result) %in%
                c("0", "HIV negative") ~ 0,
            
            pcr_test_conducted == 1 &
                as.character(bhiv_test_result) %in%
                c("1", "HIV positive") ~ 1,
            
            pcr_test_conducted == 1 &
                as.character(bhiv_test_result) %in%
                c("2", "Indeterminate") ~ 2,
            
            pcr_test_conducted == 1 &
                as.character(bhiv_test_result) %in%
                c("3", "Results not available yet") ~ 3,
            
            pcr_test_conducted == 1 &
                as.character(bhiv_test_result) %in%
                c("4", "Not done") ~ 4,
            
            TRUE ~ NA_real_
        )
    )

# QC: Missing HIV test results despite PCR test being conducted
pcr_result_missing_qc <- infant_hiv_results_df %>%
    filter(
        pcr_test_conducted == 1,
        is.na(bhiv_test_result)
    ) %>%
    select(
        clt_ptid, visit_type, nda_pcr_hiv,
        bhiv_test_result, pcr_test_result
    )

# QC: Invalid or unrecognized HIV test results
pcr_result_invalid_qc <- infant_hiv_results_df %>%
    filter(
        !is.na(bhiv_test_result),
        is.na(pcr_test_result)
    ) %>%
    select(
        clt_ptid, visit_type,
        bhiv_test_result, pcr_test_result
    )

# QC: HIV test result entered when first PCR test was not conducted
pcr_result_not_applicable_qc <- infant_hiv_results_df %>%
    filter(
        pcr_test_conducted == 0,
        !is.na(bhiv_test_result)
    ) %>%
    select(
        clt_ptid, visit_type,
        nda_pcr_hiv, bhiv_test_result
    )

# Check original versus cleaned results
infant_hiv_results_df %>%
    count(bhiv_test_result, pcr_test_result)


#==============================================================================
# 9. FIELD TEAM FOLLOW-UP: PCR RESULTS NOT YET AVAILABLE
# pcr_test_result = 3
#==============================================================================

result_follow_up <- infant_hiv_results_df %>%
    filter(
        pcr_test_conducted == 1,
        pcr_test_result == 3
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        clt_date,
        visit_type,
        inf_pcrsample_date,
        pcr_test_method,
        pcr_test_result
    ) %>%
    mutate(
        field_team_follow_up = paste(
            "PCR test result was not available at the time of data collection.",
            "Please follow up with the facility to establish whether the result",
            "is now available. If available, verify and update the result in REDCap.",
            "If still unavailable, document the follow-up outcome and expected",
            "date of result availability."
        )
    )

# Check follow-up workload
nrow(result_follow_up)

number_site <- result_follow_up %>%
    count(clt_study_site, name = "records_requiring_follow_up") %>% 
    arrange(desc(records_requiring_follow_up))


#==============================================================================
# 10. STANDARDIZE DATE OF CONFIRMATORY HIV TEST
# Applicable only when pcr_test_result = 1 or 2
#==============================================================================

infant_hiv_results_df <- infant_hiv_results_df %>%
    mutate(
        hiv_result_confirmation_date = case_when(
            pcr_test_result %in% c(1, 2) ~
                ymd(as.character(bhiv_confirmatory_hiv_test)),
            TRUE ~ as.Date(NA)
        )
    )

# QC: Confirmatory date missing when applicable
confirmatory_date_missing_qc <- infant_hiv_results_df %>%
    filter(
        pcr_test_result %in% c(1, 2),
        is.na(bhiv_confirmatory_hiv_test)
    ) %>%
    select(
        clt_ptid, visit_type, pcr_test_result,
        bhiv_confirmatory_hiv_test
    )

# QC: Invalid or unparseable confirmatory dates
confirmatory_date_invalid_qc <- infant_hiv_results_df %>%
    filter(
        pcr_test_result %in% c(1, 2),
        !is.na(bhiv_confirmatory_hiv_test),
        is.na(hiv_result_confirmation_date)
    ) %>%
    select(
        clt_ptid, visit_type, pcr_test_result,
        bhiv_confirmatory_hiv_test,
        hiv_result_confirmation_date
    )

# QC: Confirmatory date entered when not applicable
confirmatory_date_not_applicable_qc <- infant_hiv_results_df %>%
    filter(
        !pcr_test_result %in% c(1, 2),
        !is.na(bhiv_confirmatory_hiv_test)
    ) %>%
    select(
        clt_ptid, visit_type, pcr_test_result,
        bhiv_confirmatory_hiv_test
    )

# QC: Confirmatory date precedes initial HIV test date
confirmatory_date_sequence_qc <- infant_hiv_results_df %>%
    filter(
        !is.na(hiv_result_confirmation_date),
        !is.na(inf_pcrsample_date),
        hiv_result_confirmation_date < inf_pcrsample_date
    ) %>%
    select(
        clt_ptid, visit_type,
        inf_pcrsample_date,
        hiv_result_confirmation_date
    )


#==============================================================================
# 11. STANDARDIZE CONFIRMATORY HIV TEST RESULT
# 0 = HIV negative
# 1 = HIV positive
# 2 = Indeterminate
# Applicable only when pcr_test_result = 1 or 2
#==============================================================================

infant_hiv_results_df <- infant_hiv_results_df %>%
    mutate(
        confirmatory_test_result = case_when(
            pcr_test_result %in% c(1, 2) &
                as.character(bhiv_confirm_test_result) %in%
                c("0", "HIV negative") ~ 0,
            
            pcr_test_result %in% c(1, 2) &
                as.character(bhiv_confirm_test_result) %in%
                c("1", "HIV positive") ~ 1,
            
            pcr_test_result %in% c(1, 2) &
                as.character(bhiv_confirm_test_result) %in%
                c("2", "Indeterminate") ~ 2,
            
            TRUE ~ NA_real_
        )
    )

# QC: Confirmatory result missing when applicable
confirmatory_result_missing_qc <- infant_hiv_results_df %>%
    filter(
        pcr_test_result %in% c(1, 2),
        is.na(bhiv_confirm_test_result)
    ) %>%
    select(
        clt_ptid, visit_type, pcr_test_result,
        bhiv_confirm_test_result
    )

# QC: Invalid confirmatory HIV test results
confirmatory_result_invalid_qc <- infant_hiv_results_df %>%
    filter(
        !is.na(bhiv_confirm_test_result),
        is.na(confirmatory_test_result)
    ) %>%
    select(
        clt_ptid, visit_type, pcr_test_result,
        bhiv_confirm_test_result
    )

# QC: Confirmatory result recorded when not applicable
confirmatory_result_not_applicable_qc <- infant_hiv_results_df %>%
    filter(
        !pcr_test_result %in% c(1, 2),
        !is.na(bhiv_confirm_test_result)
    ) %>%
    select(
        clt_ptid, visit_type, pcr_test_result,
        bhiv_confirm_test_result
    )

# Check original versus cleaned confirmatory results
infant_hiv_results_df %>%
    count(bhiv_confirm_test_result, confirmatory_test_result)


#==============================================================================
# 12. STANDARDIZE CONFIRMATORY HIV TEST METHOD
# 1 = ELISA
# 2 = Western Blot
# 3 = Rapid test
# 4 = Viral load
# Applicable only when pcr_test_result = 1 or 2
#==============================================================================

infant_hiv_results_df <- infant_hiv_results_df %>%
    mutate(
        confirmatory_test_method = case_when(
            pcr_test_result %in% c(1, 2) &
                as.character(bhiv_confirm_test_method) %in%
                c("1", "ELISA") ~ "ELISA",
            
            pcr_test_result %in% c(1, 2) &
                as.character(bhiv_confirm_test_method) %in%
                c("2", "Western Blot") ~ "Western Blot",
            
            pcr_test_result %in% c(1, 2) &
                as.character(bhiv_confirm_test_method) %in%
                c("3", "Rapid test") ~ "Rapid test",
            
            pcr_test_result %in% c(1, 2) &
                as.character(bhiv_confirm_test_method) %in%
                c("4", "Viral load") ~ "Viral load",
            
            TRUE ~ NA_character_
        )
    )

# QC: Confirmatory test method missing when applicable
confirmatory_method_missing_qc <- infant_hiv_results_df %>%
    filter(
        pcr_test_result %in% c(1, 2),
        is.na(bhiv_confirm_test_method)
    ) %>%
    select(
        clt_ptid, visit_type, pcr_test_result,
        bhiv_confirm_test_method
    )

# QC: Invalid confirmatory test method
confirmatory_method_invalid_qc <- infant_hiv_results_df %>%
    filter(
        !is.na(bhiv_confirm_test_method),
        is.na(confirmatory_test_method)
    ) %>%
    select(
        clt_ptid, visit_type, pcr_test_result,
        bhiv_confirm_test_method
    )

# QC: Confirmatory method entered when not applicable
confirmatory_method_not_applicable_qc <- infant_hiv_results_df %>%
    filter(
        !pcr_test_result %in% c(1, 2),
        !is.na(bhiv_confirm_test_method)
    ) %>%
    select(
        clt_ptid, visit_type, pcr_test_result,
        bhiv_confirm_test_method
    )


#==============================================================================
# 13. CROSS-CHECK INITIAL AND CONFIRMATORY HIV RESULTS
# Review combinations of initial and confirmatory results.
# These are review flags, not automatic corrections.
#==============================================================================

confirmatory_result_combination_qc <- infant_hiv_results_df %>%
    filter(
        pcr_test_result %in% c(1, 2),
        !is.na(confirmatory_test_result)
    ) %>%
    select(
        clt_ptid, visit_type,
        pcr_test_result,
        confirmatory_test_result
    ) %>%
    mutate(
        result_combination = case_when(
            pcr_test_result == 1 &
                confirmatory_test_result == 0 ~
                "Initial positive / Confirmatory negative",
            
            pcr_test_result == 1 &
                confirmatory_test_result == 1 ~
                "Initial positive / Confirmatory positive",
            
            pcr_test_result == 1 &
                confirmatory_test_result == 2 ~
                "Initial positive / Confirmatory indeterminate",
            
            pcr_test_result == 2 &
                confirmatory_test_result == 0 ~
                "Initial indeterminate / Confirmatory negative",
            
            pcr_test_result == 2 &
                confirmatory_test_result == 1 ~
                "Initial indeterminate / Confirmatory positive",
            
            pcr_test_result == 2 &
                confirmatory_test_result == 2 ~
                "Initial indeterminate / Confirmatory indeterminate"
        )
    )

# Review distribution of result combinations
confirmatory_result_combination_qc %>%
    count(result_combination)


#==============================================================================
# 14. ADDITIONAL DATA INTEGRITY CHECKS
#==============================================================================

# Check duplicate participant and visit records
infant_hiv_duplicate_qc <- infant_hiv_results_df %>%
    group_by(clt_ptid, visit_type) %>%
    filter(n() > 1) %>%
    ungroup() %>%
    select(clt_ptid, clt_study_site, visit_type)

# Check missing participant identifiers
infant_hiv_id_missing_qc <- infant_hiv_results_df %>%
    filter(is.na(clt_ptid)) %>%
    select(clt_ptid, clt_study_site, visit_type)

# Check missing study site
infant_hiv_site_missing_qc <- infant_hiv_results_df %>%
    filter(is.na(clt_study_site)) %>%
    select(clt_ptid, clt_study_site, visit_type)

# Check records outside the LHIV enrollment population
infant_hiv_population_qc <- infant_hiv_results_df %>%
    filter(
        is.na(enrollment_hiv_status) |
            enrollment_hiv_status != "LHIV"
    ) %>%
    select(clt_ptid, enrollment_hiv_status)

# Check missing visit type
infant_hiv_visit_missing_qc <- infant_hiv_results_df %>%
    filter(is.na(visit_type)) %>%
    select(clt_ptid, clt_study_site, visit_type)


#==============================================================================
# 14. COMPILE ALL QC DATASETS
#==============================================================================

infant_hiv_qc_list <- list(
    
    pcr_conducted_missing = pcr_conducted_missing_qc,
    
    pcr_date_invalid = pcr_date_invalid_qc,
    pcr_date_missing = pcr_date_missing_qc,
    pcr_date_not_applicable = pcr_date_not_applicable_qc,
    
    pcr_method_missing = pcr_method_missing_qc,
    pcr_method_invalid = pcr_method_invalid_qc,
    pcr_method_not_applicable = pcr_method_not_applicable_qc,
    
    pcr_result_missing = pcr_result_missing_qc,
    pcr_result_invalid = pcr_result_invalid_qc,
    pcr_result_not_applicable = pcr_result_not_applicable_qc,
    
    confirmatory_date_missing = confirmatory_date_missing_qc,
    confirmatory_date_invalid = confirmatory_date_invalid_qc,
    confirmatory_date_not_applicable =
        confirmatory_date_not_applicable_qc,
    confirmatory_date_sequence = confirmatory_date_sequence_qc,
    
    confirmatory_result_missing = confirmatory_result_missing_qc,
    confirmatory_result_invalid = confirmatory_result_invalid_qc,
    confirmatory_result_not_applicable =
        confirmatory_result_not_applicable_qc,
    
    confirmatory_method_missing = confirmatory_method_missing_qc,
    confirmatory_method_invalid = confirmatory_method_invalid_qc,
    confirmatory_method_not_applicable =
        confirmatory_method_not_applicable_qc,
    
    confirmatory_result_combinations =
        confirmatory_result_combination_qc,
    
    form_status = infant_hiv_form_status_qc,
    
    duplicate_records = infant_hiv_duplicate_qc,
    missing_participant_id = infant_hiv_id_missing_qc,
    missing_site = infant_hiv_site_missing_qc,
    population = infant_hiv_population_qc,
    missing_visit_type = infant_hiv_visit_missing_qc
)

# QC summary: Number of records flagged in each QC dataset
infant_hiv_qc_summary <- tibble(
    qc_check = names(infant_hiv_qc_list),
    n_flagged = sapply(infant_hiv_qc_list, nrow)
)


#==============================================================================
# 15. FINAL CLEANED ANALYSIS DATASET
# Retain original REDCap variables and standardized analysis variables.
#==============================================================================

infant_hiv_results_clean_df <- infant_hiv_results_df %>%
    select(
        clt_ptid,
        clt_study_site,
        clt_date,
        visit_type,
        enrollment_hiv_status,
        
        # Original PCR fields
        nda_pcr_hiv,
        bhiv_test_date,
        bhiv_test_method,
        bhiv_test_result,
        
        # Cleaned PCR fields
        pcr_test_conducted,
        inf_pcrsample_date,
        pcr_test_method,
        pcr_test_result,
        
        # Original confirmatory fields
        bhiv_confirmatory_hiv_test,
        bhiv_confirm_test_result,
        bhiv_confirm_test_method,
        
        # Cleaned confirmatory fields
        hiv_result_confirmation_date,
        confirmatory_test_result,
        confirmatory_test_method,
        
        # Other information
        bhiv_comments,
        infant_hiv_form_status
    )

# Final dataset checks
infant_hiv_results_clean_df %>%
    summarise(
        n_records = n(),
        n_participants = n_distinct(clt_ptid),
        n_sites = n_distinct(clt_study_site),
        missing_ids = sum(is.na(clt_ptid)),
        missing_pcr_results = sum(is.na(pcr_test_result)),
        positive_results = sum(pcr_test_result == 1, na.rm = TRUE),
        negative_results = sum(pcr_test_result == 0, na.rm = TRUE),
        indeterminate_results = sum(pcr_test_result == 2, na.rm = TRUE),
        pending_results = sum(pcr_test_result == 3, na.rm = TRUE)
    )

# Confirmatory results should only be present for PCR results 1 or 2
infant_hiv_results_clean_df %>%
    filter(!is.na(confirmatory_test_result)) %>%
    count(pcr_test_result, confirmatory_test_result)

# Check final variable structure
str(infant_hiv_results_clean_df)


#==============================================================================
# 15 EXPORT ALL INFANT HIV QUALITY CONTROL DATASETS TO EXCEL
#==============================================================================
# output_dir <- "C:/Users/hp/OneDrive/Desktop/IPMH/Data Cleaning/Infant HIV Results"
# 
# if (!dir.exists(output_dir)) {
#     dir.create(output_dir, recursive = TRUE)
# }
# 
# # Add field follow-up dataset to the QC list
# infant_hiv_qc_list$result_follow_up <- result_follow_up
# 
# # Retain only QC datasets containing flagged records
# infant_hiv_qc_list_nonempty <- infant_hiv_qc_list[
#     sapply(infant_hiv_qc_list, nrow) > 0
# ]
# 
# # Update QC summary to include only exported QC datasets
# infant_hiv_qc_summary_nonempty <- tibble(
#     qc_check = names(infant_hiv_qc_list_nonempty),
#     n_flagged = sapply(infant_hiv_qc_list_nonempty, nrow)
# )
# 
# # Create Excel workbook
# qc_wb <- createWorkbook()
# 
# # Add QC summary sheet
# addWorksheet(qc_wb, "QC Summary")
# 
# writeData(
#     qc_wb,
#     sheet = "QC Summary",
#     x = infant_hiv_qc_summary_nonempty,
#     withFilter = TRUE
# )
# 
# freezePane(qc_wb, sheet = "QC Summary", firstRow = TRUE)
# 
# # Add only non-empty QC datasets
# for (i in seq_along(infant_hiv_qc_list_nonempty)) {
# 
#     sheet_name <- substr(names(infant_hiv_qc_list_nonempty)[i], 1, 31)
# 
#     addWorksheet(qc_wb, sheet_name)
# 
#     writeData(
#         qc_wb,
#         sheet = sheet_name,
#         x = infant_hiv_qc_list_nonempty[[i]],
#         withFilter = TRUE
#     )
# 
#     setColWidths(
#         qc_wb,
#         sheet = sheet_name,
#         cols = seq_len(ncol(infant_hiv_qc_list_nonempty[[i]])),
#         widths = "auto"
#     )
# 
#     freezePane(qc_wb, sheet = sheet_name, firstRow = TRUE)
# }
# 
# # Save workbook
# saveWorkbook(
#     qc_wb,
#     file = file.path(output_dir, "Infant_HIV_Results_All_QC.xlsx"),
#     overwrite = TRUE
# )
