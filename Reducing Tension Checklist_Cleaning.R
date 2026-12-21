#===============================================================================
# REDUCING TENSION CHECKLIST (RTC)

# Author(s): Dowaga
# Date: December 14, 2026

# Purpose:
# To clean and standardize responses, scoring, quality control and QC export
# 
#===============================================================================

# Setup ------------------------------------------------------------------------
# Reference source codes & other dependencies:
source("Dependencies.R")
source("DataTeam_ipmh.R")
source("data_import.R")


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 1. Create visit type from REDCap event names
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

ppw_rct_df <- ppw_rct_df %>%
    mutate(
        visit_type = case_when(
            grepl("Enrollment", redcap_event_name) ~ "Enrollment",
            grepl("6 Weeks", redcap_event_name) ~ "6 Weeks",
            grepl("14 Weeks", redcap_event_name) ~ "14 Weeks",
            grepl("6 Months", redcap_event_name) ~ "6 Months",
            TRUE ~ NA_character_
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 2. Select relevant variables and assessment time points
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

reducing_tension_checklist_df <- ppw_rct_df %>%
    select(
        clt_ptid,
        clt_study_site,
        redcap_event_name,
        visit_type,
        all_of(paste0("rtc_", 1:10)),
        reducing_tension_checklist_complete
    ) %>%
    filter(
        visit_type %in% c(
            "Enrollment",
            "6 Weeks",
            "14 Weeks",
            "6 Months"
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 3. Clean RTC item responses
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Standardize the descriptive REDCap response labels to numeric scores:
#
# 0 = Not at all
# 1 = A little/rarely (once or twice in the past month)
# 2 = Sometimes (about once a week)
# 3 = Most of the time (a few times per week)
# 4 = All the time (almost every day)
#
# Missing and unexpected responses are assigned NA.
# Original response variables are retained.

rtc_raw_items <- paste0("rtc_", 1:10)

reducing_tension_checklist_df <- reducing_tension_checklist_df %>%
    mutate(
        across(
            all_of(rtc_raw_items),
            ~ case_when(
                trimws(as.character(.x)) == "Not at all" ~ 0,
                
                trimws(as.character(.x)) ==
                    "A little/rarely (once or twice in the past month)" ~ 1,
                
                trimws(as.character(.x)) ==
                    "Sometimes (about once a week)" ~ 2,
                
                trimws(as.character(.x)) ==
                    "Most of the time (a few times per week)" ~ 3,
                
                trimws(as.character(.x)) ==
                    "All the time (almost every day)" ~ 4,
                
                TRUE ~ NA_real_
            ),
            .names = "{.col}_clean"
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 4. Count valid RTC item responses
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# A valid response is a numeric score between 0 and 4.
# Count the number of valid responses across the ten RTC items.

rtc_items <- paste0("rtc_", 1:10, "_clean")

reducing_tension_checklist_df <- reducing_tension_checklist_df %>%
    mutate(
        rtc_n_answered = rowSums(
            !is.na(pick(all_of(rtc_items)))
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 5. Calculate RTC total score
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Total score ranges from 0 to 40.
# Calculate only when all ten items have valid responses.
# Higher scores indicate more frequent engagement in the listed activities.

reducing_tension_checklist_df <- reducing_tension_checklist_df %>%
    mutate(
        rtc_total_score = if_else(
            rtc_n_answered == 10,
            rowSums(pick(all_of(rtc_items))),
            NA_real_
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 6. Calculate RTC mean score
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Mean score ranges from 0 to 4.
# Calculate only when all ten items have valid responses.

reducing_tension_checklist_df <- reducing_tension_checklist_df %>%
    mutate(
        rtc_mean_score = if_else(
            rtc_n_answered == 10,
            rowMeans(pick(all_of(rtc_items))),
            NA_real_
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 8. Quality control checks
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


#-------------------------------------------------------------------------------
# 8.1 Check duplicate participant-visit records
#-------------------------------------------------------------------------------

qc_rtc_duplicates <- reducing_tension_checklist_df %>%
    count(clt_ptid, visit_type) %>%
    filter(n > 1)


#-------------------------------------------------------------------------------
# 8.2 Check unexpected RTC response labels
#-------------------------------------------------------------------------------

# Identify non-missing responses that do not match the permitted REDCap labels.

rtc_valid_labels <- c(
    "Not at all",
    "A little/rarely (once or twice in the past month)",
    "Sometimes (about once a week)",
    "Most of the time (a few times per week)",
    "All the time (almost every day)"
)

qc_rtc_invalid_responses <- reducing_tension_checklist_df %>%
    filter(
        if_any(
            all_of(rtc_raw_items),
            ~ !is.na(.) &
                !trimws(as.character(.)) %in% rtc_valid_labels
        )
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        all_of(rtc_raw_items)
    )


#-------------------------------------------------------------------------------
# 8.3 Check incomplete RTC questionnaires
#-------------------------------------------------------------------------------

# Identify records with fewer than ten valid item responses.

qc_rtc_incomplete <- reducing_tension_checklist_df %>%
    filter(rtc_n_answered < 10) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        all_of(rtc_items),
        rtc_n_answered,
        rtc_total_score,
        rtc_mean_score
    )


#-------------------------------------------------------------------------------
# 8.4 Check RTC scoring range
#-------------------------------------------------------------------------------

# Total score must be between 0 and 40.
# Mean score must be between 0 and 4.

qc_rtc_invalid_scores <- reducing_tension_checklist_df %>%
    filter(
        (!is.na(rtc_total_score) &
             !(rtc_total_score %in% 0:40)) |
            (!is.na(rtc_mean_score) &
                 (rtc_mean_score < 0 | rtc_mean_score > 4))
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        rtc_total_score,
        rtc_mean_score
    )


#-------------------------------------------------------------------------------
# 8.5 Check consistency between total and mean scores
#-------------------------------------------------------------------------------

# Mean score should equal total score divided by ten.

qc_rtc_score_consistency <- reducing_tension_checklist_df %>%
    filter(
        !is.na(rtc_total_score) &
            !is.na(rtc_mean_score) &
            abs(rtc_mean_score - (rtc_total_score / 10)) > 0.0001
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        rtc_total_score,
        rtc_mean_score
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 9. Final RTC analysis dataset
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Retain participant identifiers, assessment time points,
# cleaned item scores and calculated scores

reducing_tension_checklist_clean <- reducing_tension_checklist_df %>%
    select(
        clt_ptid,
        clt_study_site,
        redcap_event_name,
        visit_type,
        
        # Original RTC responses
        #all_of(rtc_raw_items),
        
        # Cleaned numeric RTC item scores
        all_of(rtc_items),
        
        # Number of valid item responses
        rtc_n_answered,
        
        # Calculated RTC scores
        rtc_total_score,
        rtc_mean_score
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 10. Review final RTC dataset
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Final dataset dimensions
dim(reducing_tension_checklist_clean)


# Check missingness in cleaned variables
colSums(is.na(reducing_tension_checklist_clean))


# Number of records by assessment time point
reducing_tension_checklist_clean %>%
    count(visit_type)


# RTC scoring summary by assessment time point
rtc_score_summary <- reducing_tension_checklist_clean %>%
    group_by(visit_type) %>%
    summarise(
        n_records = n(),
        n_scored = sum(!is.na(rtc_total_score)),
        mean_total_score = if (all(is.na(rtc_total_score))) {
            NA_real_
        } else {
            mean(rtc_total_score, na.rm = TRUE)
        },
        sd_total_score = if (sum(!is.na(rtc_total_score)) < 2) {
            NA_real_
        } else {
            sd(rtc_total_score, na.rm = TRUE)
        },
        mean_item_score = if (all(is.na(rtc_mean_score))) {
            NA_real_
        } else {
            mean(rtc_mean_score, na.rm = TRUE)
        },
        .groups = "drop"
    )

print(rtc_score_summary)


# Check response distribution for each cleaned RTC item
lapply(
    reducing_tension_checklist_clean %>%
        select(all_of(rtc_items)),
    table,
    useNA = "always"
)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 11. EXPORT ALL RTC QUALITY CONTROL DATASETS TO EXCEL
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Define output directory
output_dir <- "C:/Users/hp/OneDrive/Desktop/IPMH/Data Cleaning/Reducing Tension Checklist"

if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
}


#-------------------------------------------------------------------------------
# Collect all RTC QC datasets
#-------------------------------------------------------------------------------

rtc_qc_list <- list(
    
    qc_rtc_duplicates = qc_rtc_duplicates,
    
    qc_rtc_invalid_responses = qc_rtc_invalid_responses,
    
    qc_rtc_invalid_scores = qc_rtc_invalid_scores,
    
    qc_rtc_score_consistency = qc_rtc_score_consistency
    
)


#-------------------------------------------------------------------------------
# Retain only QC datasets containing flagged records
#-------------------------------------------------------------------------------

rtc_qc_list_nonempty <- rtc_qc_list[
    sapply(rtc_qc_list, nrow) > 0
]


#-------------------------------------------------------------------------------
# Create QC summary
#-------------------------------------------------------------------------------

rtc_qc_summary <- tibble(
    qc_check = names(rtc_qc_list_nonempty),
    n_flagged = sapply(rtc_qc_list_nonempty, nrow)
)


#-------------------------------------------------------------------------------
# Create Excel workbook
#-------------------------------------------------------------------------------

qc_wb <- createWorkbook()


# Add QC summary sheet
addWorksheet(qc_wb, "QC Summary")

writeData(
    qc_wb,
    sheet = "QC Summary",
    x = rtc_qc_summary,
    withFilter = TRUE
)

setColWidths(
    qc_wb,
    sheet = "QC Summary",
    cols = seq_len(ncol(rtc_qc_summary)),
    widths = "auto"
)

freezePane(
    qc_wb,
    sheet = "QC Summary",
    firstRow = TRUE
)


#-------------------------------------------------------------------------------
# Add only non-empty QC datasets
#-------------------------------------------------------------------------------

if (length(rtc_qc_list_nonempty) > 0) {
    
    for (i in seq_along(rtc_qc_list_nonempty)) {
        
        sheet_name <- substr(
            names(rtc_qc_list_nonempty)[i],
            1,
            31
        )
        
        addWorksheet(qc_wb, sheet_name)
        
        writeData(
            qc_wb,
            sheet = sheet_name,
            x = rtc_qc_list_nonempty[[i]],
            withFilter = TRUE
        )
        
        setColWidths(
            qc_wb,
            sheet = sheet_name,
            cols = seq_len(ncol(rtc_qc_list_nonempty[[i]])),
            widths = "auto"
        )
        
        freezePane(
            qc_wb,
            sheet = sheet_name,
            firstRow = TRUE
        )
    }
}


#-------------------------------------------------------------------------------
# Save QC workbook
#-------------------------------------------------------------------------------

saveWorkbook(
    qc_wb,
    file = file.path(
        output_dir,
        "Reducing_Tension_Checklist_All_QC.xlsx"
    ),
    overwrite = TRUE
)


message(
    "RTC QC export completed. ",
    length(rtc_qc_list_nonempty),
    " non-empty QC datasets exported."
)

#===============================================================================
# END OF REDUCING TENSION CHECKLIST CLEANING SCRIPT
#===============================================================================
