#===============================================================================
# MENTAL HEALTH SERVICE UTILIZATION CRF
#===============================================================================
# Author(s): Dowaga
# Date: December 11, 2026

# Purpose:
# To clean and standardize responses on mental health service utilization,
# including screening, access to mental health services, PM+ and telepsychiatry.
#
# Variables:
# su_phq2, su_gap2, su_phq9, su_gad7, su_access, su_referral,
# su_pmp, su_many, su_pmrestart, su_pmrestart_sp,
# su_pmrestart_spother, su_tele
#===============================================================================


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 1. only keep the databases we need----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
rm(list = setdiff(ls(), c("ppw_rct_df","ipmh_filepath",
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


#-------------------------------------------------------------------------------
# 3. Select relevant variables and visits
#-------------------------------------------------------------------------------

mh_service_use_df <- ppw_rct_df %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        su_phq2,
        su_gap2,
        su_phq9,
        su_gad7,
        su_access,
        su_referral,
        su_pmp,
        su_many,
        su_pmrestart___1,
        su_pmrestart___2,
        su_pmrestart___0,
        su_pmrestart_sp,
        su_pmrestart_spother,
        su_tele,
        mental_health_service_utilization_complete
    )%>%
    filter(visit_type %in% c("Enrollment", "6 Weeks", 
                             "14 Weeks", "6 Months"))


#-------------------------------------------------------------------------------
# 4. Clean mental health screening variables
#-------------------------------------------------------------------------------

# Standardize responses to PHQ-2, GAD-2, PHQ-9 and GAD-7 screening questions.
# 1 = Yes; 0 = No.

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_phq2_clean = case_when(
            as.character(su_phq2) == "Yes" ~ 1,
            as.character(su_phq2) == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_gap2_clean = case_when(
            as.character(su_gap2) == "Yes" ~ 1,
            as.character(su_gap2) == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_phq9_clean = case_when(
            as.character(su_phq9) == "Yes" ~ 1,
            as.character(su_phq9) == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_gad7_clean = case_when(
            as.character(su_gad7) == "Yes" ~ 1,
            as.character(su_gad7) == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )


#-------------------------------------------------------------------------------
# 3. Clean mental health service access variables
#-------------------------------------------------------------------------------

# Standardize responses on access to mental health providers and referrals.
# 1 = Yes; 0 = No.

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_access_clean = case_when(
            as.character(su_access) == "Yes" ~ 1,
            as.character(su_access) == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_referral_clean = case_when(
            as.character(su_referral) == "Yes" ~ 1,
            as.character(su_referral) == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )



#-------------------------------------------------------------------------------
# 5. Clean number of PM+ sessions completed
#-------------------------------------------------------------------------------

# Convert the reported number of PM+ sessions to numeric.
# Retain missing values where no valid numeric response was recorded.

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_many_clean = case_when(
            su_many == "None" ~ "0",
            TRUE ~ as.character(su_many)
        ),
        su_many_clean = as.numeric(su_many))

# Flag non-numeric responses for review
qc_su_many <- mh_service_use_df %>%
    filter(
        !is.na(su_many) &
            is.na(su_many_clean)
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        su_many
    )



#-------------------------------------------------------------------------------
# 6. Clean PM+ stopping/restarting variables
#-------------------------------------------------------------------------------

# Checkbox options:
# su_pmrestart___1 = Stopped PM+
# su_pmrestart___2 = Restarted PM+
# su_pmrestart___0 = No

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_pmrestart_none_clean =case_when(
            su_pmrestart___0 == "Checked" ~ "Yes",
            su_pmrestart___0 == "Unchecked" ~ "No",
            TRUE ~ su_pmrestart___0
        )
    )


mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_pmrestart_stopped_clean = case_when(
            su_pmrestart___1 == "Checked" ~ "Yes",
            su_pmrestart___1 == "Unchecked" ~ "No", 
            TRUE ~ su_pmrestart___1
        )
    )

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_pmrestart_restarted_clean = case_when(
            su_pmrestart___2 == "Checked" ~ "Yes",
            su_pmrestart___2 == "Unchecked" ~ "No",
            TRUE ~ su_pmrestart___2
        )
    )

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_pmrestart_none_clean =case_when(
            su_pmrestart___0 == "Checked" ~ "Yes",
            su_pmrestart___0 == "Unchecked" ~ "No",
            TRUE ~ su_pmrestart___0
        ),
        # Ensure PM restart variables are factors
        across(c(su_pmrestart_stopped_clean, su_pmrestart_restarted_clean, su_pmrestart_none_clean), as.factor)
    )

    

#-------------------------------------------------------------------------------
# 7. Clean reason for stopping/restarting PM+
#-------------------------------------------------------------------------------

# Response options:
# 1  = Weekly schedule did not work
# 2  = PM+ provider unavailable
# 3  = Financial challenges attending sessions
# 4  = PM+ not useful/not important
# 99 = Other
mh_service_use_df <- mh_service_use_df %>% 
    mutate(pm_resstop_reason = case_when(
        # Apply only if participant stopped or restarted PM+
        (as.character(su_pmrestart_stopped_clean) == "Yes" |
             as.character(su_pmrestart_restarted_clean) == "Yes") &
            as.character(su_pmrestart_sp) %in% c(
                "The weekly schedule didn't work for me",
                "PM+ provider was unavailable",
                "Financial challenges attending sessions",
                "I didn't find it useful/ didn't think it was important",
                "Other {su_pmrestart_spother}"
            ) ~ as.character(su_pmrestart_sp),
        
        TRUE ~ NA_character_
    ),
    
    # Assign standardized response labels
    pm_resstop_reason = factor(
        pm_resstop_reason,
        levels = c(
            "The weekly schedule didn't work for me",
            "PM+ provider was unavailable",
            "Financial challenges attending sessions",
            "I didn't find it useful/ didn't think it was important",
            "Other {su_pmrestart_spother}"
        ),
        labels = c(
            "Weekly schedule did not work",
            "PM+ provider unavailable",
            "Financial challenges attending sessions",
            "Did not find PM+ useful or important",
            "Other"
        )
    )
)

# Specify other reasons for stopping PM+
# Applicable only if the reason for stopping was "Other"

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        pm_resstop_other_reasons = case_when(
            as.character(pm_resstop_reason) == "Other" ~
                na_if(trimws(as.character(su_pmrestart_spother)), ""),
            TRUE ~ NA_character_
        )
    )


#-------------------------------------------------------------------------------
# 8. Clean telepsychiatry variable
#-------------------------------------------------------------------------------

# 1 = Connected to a psychiatrist through online/phone support
# 0 = Not connected

mh_service_use_df <- mh_service_use_df %>%
    mutate(
        su_tele_clean = case_when(
            as.character(su_tele) == "Yes" ~ 1,
            as.character(su_tele) == "NO" ~ 0,
            TRUE ~ NA_real_
        )
    )


#-------------------------------------------------------------------------------
# 10. Quality control checks
#-------------------------------------------------------------------------------

# Check duplicate participant-visit records
qc_mental_health_duplicates <- mh_service_use_df %>%
    count(clt_ptid, visit_type) %>%
    filter(n > 1)


# Check inconsistent PM+ checkbox selections:
# "No" should not be selected alongside "Stopped PM+" or "Restarted PM+"

qc_pmrestart_inconsistent <- mh_service_use_df %>%
    filter(
        as.character(su_pmrestart_none_clean) == "Yes" &
            (
                as.character(su_pmrestart_stopped_clean) == "Yes" |
                    as.character(su_pmrestart_restarted_clean) == "Yes"
            )
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        su_pmrestart___0,
        su_pmrestart___1,
        su_pmrestart___2
    )


# Check whether PM+ session counts were reported without PM+ connection
qc_pm_sessions_without_connection <- mh_service_use_df %>%
    filter(
        !is.na(su_many_clean) &
            as.character(su_pmp) == "No"
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        su_pmp,
        su_many,
        su_many_clean
    )


# Check PM+ stopping/restarting responses without PM+ connection
qc_pmrestart_without_connection <- mh_service_use_df %>%
    filter(
        as.character(su_pmp) == "No" &
            (
                as.character(su_pmrestart_stopped_clean) == "Yes" |
                    as.character(su_pmrestart_restarted_clean) == "Yes" |
                    as.character(su_pmrestart_none_clean) == "Yes"
            )
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        su_pmp,
        su_pmrestart___0,
        su_pmrestart___1,
        su_pmrestart___2
    )


# Check whether "Other" was selected without a specified reason
qc_pmrestart_other_missing <- mh_service_use_df %>%
    filter(
        as.character(pm_resstop_reason) == "Other" &
            (
                is.na(su_pmrestart_spother) |
                    trimws(as.character(su_pmrestart_spother)) == ""
            )
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        su_pmrestart_sp,
        su_pmrestart_spother
    )


# Check whether an other reason was recorded without selecting "Other"
qc_pmrestart_other_unexpected <- mh_service_use_df %>%
    filter(
        !is.na(su_pmrestart_spother) &
            trimws(as.character(su_pmrestart_spother)) != "" &
            as.character(pm_resstop_reason) != "Other"
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        su_pmrestart_sp,
        su_pmrestart_spother,
        pm_resstop_reason
    )


# Check unexpected responses in the original yes/no variables
# This is important because the cleaned variables recode unrecognized
# responses to NA, which would otherwise conceal unexpected source values.

yesno_variables <- c(
    "su_phq2",
    "su_gap2",
    "su_phq9",
    "su_gad7",
    "su_access",
    "su_referral",
    "su_pmp",
    "su_tele"
)

qc_mental_health_invalid <- mh_service_use_df %>%
    filter(
        if_any(
            all_of(yesno_variables),
            ~ !is.na(.) & !as.character(.) %in% c("Yes", "No")
        )
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        all_of(yesno_variables)
    )

#-------------------------------------------------------------------------------
# 11. Final analysis dataset
#-------------------------------------------------------------------------------

mh_service_use_clean_df <- mh_service_use_df %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        su_phq2_clean,
        su_gap2_clean,
        su_phq9_clean,
        su_gad7_clean,
        su_access_clean,
        su_referral_clean,
        su_many_clean,
        su_pmrestart_stopped_clean,
        su_pmrestart_restarted_clean,
        su_pmrestart_none_clean,
        pm_resstop_reason,
        pm_resstop_other_reasons,
        su_tele_clean
    )


#==============================================================================
# 11. EXPORT ALL MENTAL HEALTH SERVICE UTILIZATION QC DATASETS TO EXCEL
#==============================================================================

# Define output directory
output_dir <- "C:/Users/hp/OneDrive/Desktop/IPMH/Data Cleaning/Mental Health Service Utilization"

# Create output directory if it does not exist
if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
}


#------------------------------------------------------------------------------
# Collect all QC datasets
#------------------------------------------------------------------------------

mh_service_use_qc_list <- list(
    
    qc_mental_health_duplicates = qc_mental_health_duplicates,
    
    qc_pmrestart_inconsistent = qc_pmrestart_inconsistent,
    
    qc_pm_sessions_without_connection = qc_pm_sessions_without_connection,
    
    qc_pmrestart_without_connection = qc_pmrestart_without_connection,
    
    qc_pmrestart_other_missing = qc_pmrestart_other_missing,
    
    qc_pmrestart_other_unexpected = qc_pmrestart_other_unexpected,
    
    qc_mental_health_invalid = qc_mental_health_invalid
    
)


#------------------------------------------------------------------------------
# Retain only QC datasets containing flagged records
#------------------------------------------------------------------------------

mh_service_use_qc_list_nonempty <- mh_service_use_qc_list[
    sapply(mh_service_use_qc_list, nrow) > 0
]


#------------------------------------------------------------------------------
# Create QC summary
#------------------------------------------------------------------------------

mh_service_use_qc_summary <- tibble(
    qc_check = names(mh_service_use_qc_list_nonempty),
    n_flagged = sapply(mh_service_use_qc_list_nonempty, nrow)
)


#------------------------------------------------------------------------------
# Create Excel workbook
#------------------------------------------------------------------------------

qc_wb <- createWorkbook()


# Add QC summary sheet
addWorksheet(qc_wb, "QC Summary")

writeData(
    qc_wb,
    sheet = "QC Summary",
    x = mh_service_use_qc_summary,
    withFilter = TRUE
)

setColWidths(
    qc_wb,
    sheet = "QC Summary",
    cols = 1:ncol(mh_service_use_qc_summary),
    widths = "auto"
)

freezePane(
    qc_wb,
    sheet = "QC Summary",
    firstRow = TRUE
)


#------------------------------------------------------------------------------
# Add only non-empty QC datasets
#------------------------------------------------------------------------------

if (length(mh_service_use_qc_list_nonempty) > 0) {
    
    for (i in seq_along(mh_service_use_qc_list_nonempty)) {
        
        sheet_name <- substr(
            names(mh_service_use_qc_list_nonempty)[i],
            1,
            31
        )
        
        addWorksheet(qc_wb, sheet_name)
        
        writeData(
            qc_wb,
            sheet = sheet_name,
            x = mh_service_use_qc_list_nonempty[[i]],
            withFilter = TRUE
        )
        
        setColWidths(
            qc_wb,
            sheet = sheet_name,
            cols = seq_len(ncol(mh_service_use_qc_list_nonempty[[i]])),
            widths = "auto"
        )
        
        freezePane(
            qc_wb,
            sheet = sheet_name,
            firstRow = TRUE
        )
    }
}


#------------------------------------------------------------------------------
# Save workbook
#------------------------------------------------------------------------------

saveWorkbook(
    qc_wb,
    file = file.path(
        output_dir,
        "Mental_Health_Service_Utilization_All_QC.xlsx"
    ),
    overwrite = TRUE
)


# Display export summary
message(
    "QC export completed. ",
    length(mh_service_use_qc_list_nonempty),
    " non-empty QC datasets exported."
)


