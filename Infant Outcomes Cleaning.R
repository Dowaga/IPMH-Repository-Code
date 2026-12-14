# Header -----------------------------------------------------------------------

# Author(s): Dowaga
# Date: November 27, 2026
# This is a script to prepare a cleaned Pregnancy Outcomes
# that's ready for analysis, manuscript writing, and sharing 

# Setup ------------------------------------------------------------------------
# Reference source codes & other dependencies:
source("Dependencies.R")
source("DataTeam_ipmh.R")
source("data_import.R")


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
# 3. Select varibales from infant Outcomes----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
infoutcome_data <- ppw_rct_df %>% 
    select(clt_ptid, clt_study_site, clt_date, visit_type, starts_with("infant_"), 
           starts_with("inf_"), starts_with("io_"))

#========================================================
# INFANT OUTCOMES: VISIT ELIGIBILITY
# Enrollment = Not collected
# Follow-up visits = Eligible for collection
#========================================================

infoutcome_data <- infoutcome_data %>%
    filter(visit_type %in% c("6 Weeks", "14 Weeks", "6 Months")
    )

#========================================================
# INFANT TWIN STATUS
# 1 = Yes
# 0 = No
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        infant_twin_clean = case_when(
            as.character(infant_twin) == "Yes" ~ 1,
            as.character(infant_twin) == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )

# Standardize infant twin status across follow-up visits by carrying forward 
# the 6-week twin status (0 or 1) to subsequent visits whenever a 
# valid 6-week twin status is available.

infoutcome_data <- infoutcome_data %>%
    group_by(clt_ptid) %>%
    mutate(
        twin_6weeks = infant_twin_clean[visit_type == "6 Weeks"][1],
        infant_twin_clean = case_when(
            !is.na(twin_6weeks) &
                twin_6weeks %in% c(0, 1) &
                visit_type != "6 Weeks" ~ twin_6weeks,
            TRUE ~ infant_twin_clean
        )
    ) %>%
    ungroup() %>%
    select(-twin_6weeks)


#========================================================
# FIRST INFANT STATUS
# 1 = Alive
# 0 = Dead
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        inf_status_clean = case_when(
            as.character(inf_status) == "Alive" ~ 1,
            as.character(inf_status) == "Dead" ~ 0,
            TRUE ~ NA_real_
        )
    )

#========================================================
# SECOND INFANT STATUS
# Applicable to twins only
# 1 = Alive
# 0 = Dead
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        inf_status_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(inf_status_2) == "Alive" ~ 1,
            
            infant_twin_clean == 1 &
                as.character(inf_status_2) == "Dead " ~ 0,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: PREVIOUS ILLNESS
# 1 = Yes
# 0 = No
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_ill_clean = case_when(
            as.character(io_ill) == "Yes"  ~ 1,
            as.character(io_ill) == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )


#========================================================
# SECOND INFANT: PREVIOUS ILLNESS
# Twins only
# 1 = Yes
# 0 = No
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_ill_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(io_ill_2) == "Yes" ~ 1,
            
            infant_twin_clean == 1 &
                as.character(io_ill_2) == "No" ~ 0,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: PREVIOUS ILLNESS SPECIFICATION
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_illsp_clean = case_when(
            io_ill_clean == 1 ~ na_if(trimws(as.character(io_illsp)), ""),
            TRUE ~ NA_character_
        )
    )

#========================================================
# SECOND INFANT: PREVIOUS ILLNESS SPECIFICATION
# Twins only
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_illsp_2_clean = case_when(
            infant_twin_clean == 1 &
                io_ill_2_clean == 1 ~
                na_if(trimws(as.character(io_illsp_2)), ""),
            
            TRUE ~ NA_character_
        )
    )

#========================================================
# FIRST INFANT: PREVIOUS HOSPITALIZATION
# 1 = Yes
# 0 = No
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_hosp_clean = case_when(
            as.character(io_hosp) == "Yes" ~ 1,
            as.character(io_hosp) == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )

#========================================================
# SECOND INFANT: PREVIOUS HOSPITALIZATION
# Twins only
# 1 = Yes
# 0 = No
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_hosp_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(io_hosp_2) == "Yes" ~ 1,
            
            infant_twin_clean == 1 &
                as.character(io_hosp_2) == "No" ~ 0,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: HOSPITALIZATION SPECIFICATION
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_hospsp_clean = case_when(
            io_hosp_clean == 1 ~ na_if(trimws(as.character(io_hospsp)), ""),
            TRUE ~ NA_character_
        )
    )

#========================================================
# SECOND INFANT: HOSPITALIZATION SPECIFICATION
# Twins only
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_hospsp_2_clean = case_when(
            infant_twin_clean == 1 &
                io_hosp_2_clean == 1 ~
                na_if(trimws(as.character(io_hospsp_2)), ""),
            
            TRUE ~ NA_character_
        )
    )

#========================================================
# FIRST INFANT: CURRENTLY BREASTFEEDING
# 1 = Yes
# 0 = No
# -2 = No answer
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_bf_clean = case_when(
            inf_status_clean == 1 &
                as.character(io_bf) == "Yes" ~ 1,
            
            inf_status_clean == 1 &
                as.character(io_bf) == "No" ~ 0,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: OTHER FOOD OR DRINK
# 1 = Yes
# 0 = No
# 88 = Don't know
# -2 = No answer
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_mf_clean = case_when(
            io_bf_clean == 1 &
                as.character(io_mf) == "Yes" ~ 1,
            
            io_bf_clean == 1 &
                as.character(io_mf) == "No" ~ 2,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: HIV STATUS
# 1 = Positive
# 0 = Negative
# 2 = Not available
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_ihiv_clean = case_when(
            as.character(io_ihiv) == "Positive" ~ 1,
            as.character(io_ihiv) == "Negative" ~ 0,
            as.character(io_ihiv) == "Not available" ~ 2,
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: ARV PROPHYLAXIS
# 1 = Yes
# 0 = No
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_iarv_clean = case_when(
            as.character(io_iarv) == "Yes" ~ 1,
            as.character(io_iarv) == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: COTRIMOXAZOLE PROPHYLAXIS
# 1 = Yes
# 0 = No
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_icorti_clean = case_when(
            as.character(io_icorti) =="Yes" ~ 1,
            as.character(io_icorti) == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )

#========================================================
# SECOND INFANT: HIV STATUS
# Twins only
# 1 = Positive
# 0 = Negative
# 2 = Not available
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_ihiv_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(io_ihiv_2) == "Positive" ~ 1,
            
            infant_twin_clean == 1 &
                as.character(io_ihiv_2) == "Negative" ~ 0,
            
            infant_twin_clean == 1 &
                as.character(io_ihiv_2) == "Not available" ~ 2,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# SECOND INFANT: ARV PROPHYLAXIS
# Twins only
# 1 = Yes
# 0 = No
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_iarv_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(io_iarv_2) == "Yes" ~ 1,
            
            infant_twin_clean == 1 &
                as.character(io_iarv_2) == "No" ~ 0,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# SECOND INFANT: COTRIMOXAZOLE PROPHYLAXIS
# Twins only
# 1 = Yes
# 0 = No
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        io_icorti_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(io_icorti_2) == "Yes" ~ 1,
            
            infant_twin_clean == 1 &
                as.character(io_icorti_2) == "No" ~ 0,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FINAL INFANT HEALTH OUTCOMES ANALYSIS DATASET
#========================================================

infant_outcomes_clean <- infoutcome_data %>%
    transmute(
        clt_ptid,
        clt_study_site,
        visit_type,
        clt_date,
        
        # Birth characteristics
        infant_twin_clean,
        
        # Infant survival
        inf_status_clean,
        inf_status_2_clean,
        
        # First infant illness and hospitalization
        io_ill_clean,
        io_illsp_clean,
        io_hosp_clean,
        io_hospsp_clean,
        
        # Second infant illness and hospitalization
        io_ill_2_clean,
        io_illsp_2_clean,
        io_hosp_2_clean,
        io_hospsp_2_clean,
        
        # Nutrition
        io_bf_clean,
        io_mf_clean,
        
        # First infant HIV-related outcomes
        io_ihiv_clean,
        io_iarv_clean,
        io_icorti_clean,
        
        # Second infant HIV-related outcomes
        io_ihiv_2_clean,
        io_iarv_2_clean,
        io_icorti_2_clean
    )


#========================================================
# QC 1: INFANT TWIN STATUS
#========================================================

io_twin_qc <- infoutcome_data %>%
    filter(is.na(infant_twin_clean))


# inconsistencies in twin status across follow-up visits by
# comparing each participant's twin status at later visits with the twin status
# recorded at the 6-week visit.
infant_twin_status_qc <- infoutcome_data %>%
    group_by(clt_ptid) %>%
    mutate(twin_6weeks = infant_twin[visit_type == "6 Weeks"][1]) %>%
    filter(
        !is.na(twin_6weeks),
        visit_type != "6 Weeks",
        !is.na(infant_twin),
        infant_twin != twin_6weeks
    )


#========================================================
# QC 2: SECOND INFANT DATA RECORDED FOR SINGLETONS
#========================================================

io_second_infant_qc <- infoutcome_data %>%
    filter(
        infant_twin_clean == 0 &
            (
                !is.na(inf_status_2) |
                    !is.na(io_ill_2) |
                    !is.na(io_illsp_2) |
                    !is.na(io_hosp_2) |
                    !is.na(io_hospsp_2) |
                    !is.na(io_ihiv_2) |
                    !is.na(io_iarv_2) |
                    !is.na(io_icorti_2)
            )
    )

#========================================================
# QC 3: FIRST INFANT STATUS MISSING
#========================================================

io_status_qc <- infoutcome_data %>%
    filter(
        infant_twin_clean %in% c(0, 1) &
            is.na(inf_status_clean)
    )

#========================================================
# QC 4: BREASTFEEDING INFORMATION FOR NON-ALIVE INFANTS
#========================================================

io_breastfeeding_qc <- infoutcome_data %>%
    filter(
        inf_status_clean != 1 &
            (
                !is.na(io_bf) |
                    !is.na(io_mf)
            )
    )

#========================================================
# QC 5: COMPLEMENTARY FEEDING WITHOUT BREASTFEEDING
#========================================================

io_mf_qc <- infoutcome_data %>%
    filter(
        as.character(io_bf) != "1" &
            !is.na(io_mf)
    )

#========================================================
# QC 6: ILLNESS SPECIFICATION WITHOUT YES RESPONSE
#========================================================

io_illsp_qc <- infoutcome_data %>%
    filter(
        (
            as.character(io_ill) != "Yes" &
                !is.na(io_illsp)
        ) |
            (
                infant_twin_clean != 1 &
                    !is.na(io_illsp_2)
            ) |
            (
                infant_twin_clean == 1 &
                    as.character(io_ill_2) != "Yes" &
                    !is.na(io_illsp_2)
            )
    )

#========================================================
# QC 7: HOSPITALIZATION SPECIFICATION WITHOUT YES RESPONSE
#========================================================

io_hospsp_qc <- infoutcome_data %>%
    filter(
        (
            as.character(io_hosp) != "Yes" &
                !is.na(io_hospsp)
        ) |
            (
                infant_twin_clean != 1 &
                    !is.na(io_hospsp_2)
            ) |
            (
                infant_twin_clean == 1 &
                    as.character(io_hosp_2) != "Yes" &
                    !is.na(io_hospsp_2)
            )
    )

#========================================================
# QC 8: DUPLICATE PARTICIPANT-VISIT RECORDS
#========================================================

io_duplicate_visit_qc <- infoutcome_data %>%
    count(clt_ptid, visit_type, name = "n_records") %>%
    filter(n_records > 1)
