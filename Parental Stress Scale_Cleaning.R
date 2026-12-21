
# Header -----------------------------------------------------------------------

# Author(s): Dowaga
# Data cleaning, scoring, quality control and QC export
#-------------------------------------------------------------------------------

# Date: December 21, 2026
# This is a script to prepare a Parental Stress Scale CRF
# that's ready for analysis, manuscript writing, and sharing 
# Set working directory
setwd("C:/Users/hp/OneDrive/Desktop/IPMH-Repository-code")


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

parental_stress_df <- ppw_rct_df %>%
    select(
        clt_ptid,
        clt_study_site,
        redcap_event_name,
        visit_type,
        pstress_happy,
        pstress_certain,
        pstress_stress,
        pstress_financial,
        pstress_over,
        pstress_find,
        parental_stress_scale_complete
    ) %>%
    filter(
        visit_type %in% c(
            "6 Weeks",
            "6 Months"
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 3. Clean parental stress scale item responses
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Response options:
# 1 = Strongly disagree
# 2 = Disagree
# 3 = Undecided
# 4 = Agree
# 5 = Strongly agree
#
# Convert descriptive REDCap response labels to numeric scores.
# Missing and unexpected responses are assigned NA.
# Original response variables are retained.

pstress_items <- c(
    "pstress_happy",
    "pstress_certain",
    "pstress_stress",
    "pstress_financial",
    "pstress_over",
    "pstress_find"
)

pstress_valid_labels <- c(
    "Strongly disagree",
    "Disagree",
    "Undecided",
    "Agree",
    "Strongly agree"
)

parental_stress_df <- parental_stress_df %>%
    mutate(
        across(
            all_of(pstress_items),
            ~ case_when(
                trimws(as.character(.x)) == "Strongly disagree" ~ 1,
                trimws(as.character(.x)) == "Disagree" ~ 2,
                trimws(as.character(.x)) == "Undecided" ~ 3,
                trimws(as.character(.x)) == "Agree" ~ 4,
                trimws(as.character(.x)) == "Strongly agree" ~ 5,
                TRUE ~ NA_real_
            ),
            .names = "{.col}_clean"
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 4. Reverse-code positively worded items
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Positive items:
# pstress_happy
# pstress_certain
# pstress_find
#
# Reverse scoring:
# 1 becomes 5
# 2 becomes 4
# 3 remains 3
# 4 becomes 2
# 5 becomes 1
#
# This ensures that higher scores consistently indicate greater parental stress.

parental_stress_df <- parental_stress_df %>%
    mutate(
        pstress_happy_scored = case_when(
            !is.na(pstress_happy_clean) ~ 6 - pstress_happy_clean,
            TRUE ~ NA_real_
        )
    )

parental_stress_df <- parental_stress_df %>%
    mutate(
        pstress_certain_scored = case_when(
            !is.na(pstress_certain_clean) ~ 6 - pstress_certain_clean,
            TRUE ~ NA_real_
        )
    )

parental_stress_df <- parental_stress_df %>%
    mutate(
        pstress_find_scored = case_when(
            !is.na(pstress_find_clean) ~ 6 - pstress_find_clean,
            TRUE ~ NA_real_
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 5. Retain negative items without reverse scoring
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Negative items already have the correct direction:
# Higher responses indicate greater parental stress.

parental_stress_df <- parental_stress_df %>%
    mutate(
        pstress_stress_scored = pstress_stress_clean
    )

parental_stress_df <- parental_stress_df %>%
    mutate(
        pstress_financial_scored = pstress_financial_clean
    )

parental_stress_df <- parental_stress_df %>%
    mutate(
        pstress_over_scored = pstress_over_clean
    )



#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 6. Count valid item responses
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

pstress_scored_items <- c(
    "pstress_happy_scored",
    "pstress_certain_scored",
    "pstress_stress_scored",
    "pstress_financial_scored",
    "pstress_over_scored",
    "pstress_find_scored"
)

parental_stress_df <- parental_stress_df %>%
    mutate(
        pstress_n_answered = rowSums(
            !is.na(pick(all_of(pstress_scored_items)))
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 7. Calculate total parental stress score
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Total score ranges from 6 to 30.
# Calculate only when all six items have valid responses.
# Higher scores indicate greater parental stress.

parental_stress_df <- parental_stress_df %>%
    mutate(
        pstress_total_score = if_else(
            pstress_n_answered == 6,
            rowSums(pick(all_of(pstress_scored_items))),
            NA_real_
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 9. Calculate mean parental stress score
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Mean score ranges from 1 to 5.
# Calculate only when all six items have valid responses.

parental_stress_df <- parental_stress_df %>%
    mutate(
        pstress_mean_score = if_else(
            pstress_n_answered == 6,
            rowMeans(pick(all_of(pstress_scored_items))),
            NA_real_
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 10. Quality control checks
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


#-------------------------------------------------------------------------------
# 10.1 Check duplicate participant-visit records
#-------------------------------------------------------------------------------

qc_pstress_duplicates <- parental_stress_df %>%
    count(clt_ptid, visit_type) %>%
    filter(n > 1)


#-------------------------------------------------------------------------------
# 10.2 Check unexpected item response labels
#-------------------------------------------------------------------------------

qc_pstress_invalid_responses <- parental_stress_df %>%
    filter(
        if_any(
            all_of(pstress_items),
            ~ !is.na(.) &
                !trimws(as.character(.)) %in% pstress_valid_labels
        )
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        all_of(pstress_items)
    )

#-------------------------------------------------------------------------------
# 10.3 Check total and mean score ranges
#-------------------------------------------------------------------------------

# Total score must be between 6 and 30.
# Mean score must be between 1 and 5.

qc_pstress_invalid_scores <- parental_stress_df %>%
    filter(
        (!is.na(pstress_total_score) &
             !(pstress_total_score %in% 6:30)) |
            (!is.na(pstress_mean_score) &
                 (pstress_mean_score < 1 |
                      pstress_mean_score > 5))
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        pstress_total_score,
        pstress_mean_score
    )


#-------------------------------------------------------------------------------
# 10.4 Check consistency between total and mean scores
#-------------------------------------------------------------------------------

# Mean score should equal total score divided by six.

qc_pstress_score_consistency <- parental_stress_df %>%
    filter(
        !is.na(pstress_total_score) &
            !is.na(pstress_mean_score) &
            abs(
                pstress_mean_score -
                    (pstress_total_score / 6)
            ) > 0.0001
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        pstress_total_score,
        pstress_mean_score
    )



#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 11. Final parental stress analysis dataset
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

parental_stress_clean <- parental_stress_df %>%
    select(
        clt_ptid,
        clt_study_site,
        redcap_event_name,
        visit_type,
        
        # Original responses
        #all_of(pstress_items),
        
        # Cleaned original item scores
        ends_with("_clean"),
        
        # Reverse-scored and retained item scores
        all_of(pstress_scored_items),
        
        # Number of valid responses
        pstress_n_answered,
        
        # Calculated scores
        pstress_total_score,
        pstress_mean_score
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 12. Review final parental stress dataset
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Final dataset dimensions
dim(parental_stress_clean)


# Check missingness in cleaned variables
colSums(is.na(parental_stress_clean))


# Number of records by assessment time point
parental_stress_clean %>%
    count(visit_type)


# Summary of parental stress scores by assessment time point
pstress_score_summary <- parental_stress_clean %>%
    group_by(visit_type) %>%
    summarise(
        n_records = n(),
        n_scored = sum(!is.na(pstress_total_score)),
        mean_total_score = if (all(is.na(pstress_total_score))) {
            NA_real_
        } else {
            mean(pstress_total_score, na.rm = TRUE)
        },
        sd_total_score = if (sum(!is.na(pstress_total_score)) < 2) {
            NA_real_
        } else {
            sd(pstress_total_score, na.rm = TRUE)
        },
        mean_item_score = if (all(is.na(pstress_mean_score))) {
            NA_real_
        } else {
            mean(pstress_mean_score, na.rm = TRUE)
        },
        .groups = "drop"
    )



# Check cleaned item response distributions
lapply(
    parental_stress_clean %>%
        select(
            pstress_happy_clean,
            pstress_certain_clean,
            pstress_stress_clean,
            pstress_financial_clean,
            pstress_over_clean,
            pstress_find_clean
        ),
    table,
    useNA = "always"
)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 13. EXPORT ALL PARENTAL STRESS QUALITY CONTROL DATASETS TO EXCEL
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

output_dir <- "C:/Users/hp/OneDrive/Desktop/IPMH/Data Cleaning/Parental Stress Scale"

if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
}


# Collect all QC datasets
parental_stress_qc_list <- list(
    
    qc_pstress_duplicates = qc_pstress_duplicates,
    
    qc_pstress_invalid_responses = qc_pstress_invalid_responses,
    
    qc_pstress_invalid_scores = qc_pstress_invalid_scores,
    
    qc_pstress_score_consistency = qc_pstress_score_consistency
    
)


# Retain only QC datasets containing flagged records
parental_stress_qc_list_nonempty <- parental_stress_qc_list[
    sapply(parental_stress_qc_list, nrow) > 0
]


# Create QC summary
parental_stress_qc_summary <- tibble(
    qc_check = names(parental_stress_qc_list_nonempty),
    n_flagged = sapply(parental_stress_qc_list_nonempty, nrow)
)


# Create Excel workbook
qc_wb <- createWorkbook()


# Add QC summary sheet
addWorksheet(qc_wb, "QC Summary")

writeData(
    qc_wb,
    sheet = "QC Summary",
    x = parental_stress_qc_summary,
    withFilter = TRUE
)

setColWidths(
    qc_wb,
    sheet = "QC Summary",
    cols = seq_len(ncol(parental_stress_qc_summary)),
    widths = "auto"
)

freezePane(
    qc_wb,
    sheet = "QC Summary",
    firstRow = TRUE
)


# Add only non-empty QC datasets
if (length(parental_stress_qc_list_nonempty) > 0) {
    
    for (i in seq_along(parental_stress_qc_list_nonempty)) {
        
        sheet_name <- substr(
            names(parental_stress_qc_list_nonempty)[i],
            1,
            31
        )
        
        addWorksheet(qc_wb, sheet_name)
        
        writeData(
            qc_wb,
            sheet = sheet_name,
            x = parental_stress_qc_list_nonempty[[i]],
            withFilter = TRUE
        )
        
        setColWidths(
            qc_wb,
            sheet = sheet_name,
            cols = seq_len(
                ncol(parental_stress_qc_list_nonempty[[i]])
            ),
            widths = "auto"
        )
        
        freezePane(
            qc_wb,
            sheet = sheet_name,
            firstRow = TRUE
        )
    }
}


# Save QC workbook
saveWorkbook(
    qc_wb,
    file = file.path(
        output_dir,
        "Parental_Stress_Scale_All_QC.xlsx"
    ),
    overwrite = TRUE
)


message(
    "Parental Stress Scale QC export completed. ",
    length(parental_stress_qc_list_nonempty),
    " non-empty QC datasets exported."
)

