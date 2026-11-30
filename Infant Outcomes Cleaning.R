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
            as.character(infant_twin) %in% c("1", "Yes") ~ 1,
            as.character(infant_twin) %in% c("0", "No") ~ 0,
            TRUE ~ NA_real_
        )
    )


#========================================================
# FIRST INFANT STATUS
# 1 = Alive
# 2 = Dead
#========================================================

infoutcome_data <- infoutcome_data %>%
    mutate(
        inf_status_clean = case_when(
            infant_twin_clean %in% c(0, 1) &
                as.character(inf_status) == "1" ~ 1,
            
            infant_twin_clean %in% c(0, 1) &
                as.character(inf_status) == "2" ~ 2,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# SECOND INFANT STATUS
# Applicable to twins only
# 1 = Alive
# 2 = Dead
#========================================================

io_data <- io_data %>%
    mutate(
        inf_status_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(inf_status_2) == "1" ~ 1,
            
            infant_twin_clean == 1 &
                as.character(inf_status_2) == "2" ~ 2,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: PREVIOUS ILLNESS
# 1 = Yes
# 0 = No
#========================================================

io_data <- io_data %>%
    mutate(
        io_ill_clean = case_when(
            as.character(io_ill) %in% c("1", "Yes") ~ 1,
            as.character(io_ill) %in% c("0", "No") ~ 0,
            TRUE ~ NA_real_
        )
    )


#========================================================
# SECOND INFANT: PREVIOUS ILLNESS
# Twins only
# 1 = Yes
# 0 = No
#========================================================

io_data <- io_data %>%
    mutate(
        io_ill_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(io_ill_2) %in% c("1", "Yes") ~ 1,
            
            infant_twin_clean == 1 &
                as.character(io_ill_2) %in% c("0", "No") ~ 0,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: PREVIOUS ILLNESS SPECIFICATION
#========================================================

io_data <- io_data %>%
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

io_data <- io_data %>%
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

io_data <- io_data %>%
    mutate(
        io_hosp_clean = case_when(
            as.character(io_hosp) %in% c("1", "Yes") ~ 1,
            as.character(io_hosp) %in% c("0", "No") ~ 0,
            TRUE ~ NA_real_
        )
    )

#========================================================
# SECOND INFANT: PREVIOUS HOSPITALIZATION
# Twins only
# 1 = Yes
# 0 = No
#========================================================

io_data <- io_data %>%
    mutate(
        io_hosp_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(io_hosp_2) %in% c("1", "Yes") ~ 1,
            
            infant_twin_clean == 1 &
                as.character(io_hosp_2) %in% c("0", "No") ~ 0,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: HOSPITALIZATION SPECIFICATION
#========================================================

io_data <- io_data %>%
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

io_data <- io_data %>%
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
# 2 = No
# -2 = No answer
#========================================================

io_data <- io_data %>%
    mutate(
        io_bf_clean = case_when(
            inf_status_clean == 1 &
                as.character(io_bf) == "1" ~ 1,
            
            inf_status_clean == 1 &
                as.character(io_bf) == "2" ~ 2,
            
            inf_status_clean == 1 &
                as.character(io_bf) == "-2" ~ -2,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: OTHER FOOD OR DRINK
# 1 = Yes
# 2 = No
# 88 = Don't know
# -2 = No answer
#========================================================

io_data <- io_data %>%
    mutate(
        io_mf_clean = case_when(
            io_bf_clean == 1 &
                as.character(io_mf) == "1" ~ 1,
            
            io_bf_clean == 1 &
                as.character(io_mf) == "2" ~ 2,
            
            io_bf_clean == 1 &
                as.character(io_mf) == "88" ~ 88,
            
            io_bf_clean == 1 &
                as.character(io_mf) == "-2" ~ -2,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: HIV STATUS
# 1 = Positive
# 0 = Negative
# 2 = Not available
#========================================================

io_data <- io_data %>%
    mutate(
        io_ihiv_clean = case_when(
            as.character(io_ihiv) == "1" ~ 1,
            as.character(io_ihiv) == "0" ~ 0,
            as.character(io_ihiv) == "2" ~ 2,
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: ARV PROPHYLAXIS
# 1 = Yes
# 0 = No
#========================================================

io_data <- io_data %>%
    mutate(
        io_iarv_clean = case_when(
            as.character(io_iarv) %in% c("1", "Yes") ~ 1,
            as.character(io_iarv) %in% c("0", "No") ~ 0,
            TRUE ~ NA_real_
        )
    )

#========================================================
# FIRST INFANT: COTRIMOXAZOLE PROPHYLAXIS
# 1 = Yes
# 0 = No
#========================================================

io_data <- io_data %>%
    mutate(
        io_icorti_clean = case_when(
            as.character(io_icorti) %in% c("1", "Yes") ~ 1,
            as.character(io_icorti) %in% c("0", "No") ~ 0,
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

io_data <- io_data %>%
    mutate(
        io_ihiv_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(io_ihiv_2) == "1" ~ 1,
            
            infant_twin_clean == 1 &
                as.character(io_ihiv_2) == "0" ~ 0,
            
            infant_twin_clean == 1 &
                as.character(io_ihiv_2) == "2" ~ 2,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# SECOND INFANT: ARV PROPHYLAXIS
# Twins only
# 1 = Yes
# 0 = No
#========================================================

io_data <- io_data %>%
    mutate(
        io_iarv_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(io_iarv_2) %in% c("1", "Yes") ~ 1,
            
            infant_twin_clean == 1 &
                as.character(io_iarv_2) %in% c("0", "No") ~ 0,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# SECOND INFANT: COTRIMOXAZOLE PROPHYLAXIS
# Twins only
# 1 = Yes
# 0 = No
#========================================================

io_data <- io_data %>%
    mutate(
        io_icorti_2_clean = case_when(
            infant_twin_clean == 1 &
                as.character(io_icorti_2) %in% c("1", "Yes") ~ 1,
            
            infant_twin_clean == 1 &
                as.character(io_icorti_2) %in% c("0", "No") ~ 0,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# FINAL INFANT HEALTH OUTCOMES ANALYSIS DATASET
#========================================================

infant_outcomes_clean <- io_data %>%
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
        io_icorti_2_clean,
        
        # Form completion
        infant_outcomes_complete_clean
    )


#========================================================
# QC 1: INFANT TWIN STATUS
#========================================================

io_twin_qc <- io_data %>%
    filter(is.na(infant_twin_clean))


#========================================================
# QC 2: SECOND INFANT DATA RECORDED FOR SINGLETONS
#========================================================

io_second_infant_qc <- io_data %>%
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

io_status_qc <- io_data %>%
    filter(
        infant_twin_clean %in% c(0, 1) &
            is.na(inf_status_clean)
    )

#========================================================
# QC 4: BREASTFEEDING INFORMATION FOR NON-ALIVE INFANTS
#========================================================

io_breastfeeding_qc <- io_data %>%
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

io_mf_qc <- io_data %>%
    filter(
        as.character(io_bf) != "1" &
            !is.na(io_mf)
    )

#========================================================
# QC 6: ILLNESS SPECIFICATION WITHOUT YES RESPONSE
#========================================================

io_illsp_qc <- io_data %>%
    filter(
        (
            as.character(io_ill) != "1" &
                !is.na(io_illsp)
        ) |
            (
                infant_twin_clean != 1 &
                    !is.na(io_illsp_2)
            ) |
            (
                infant_twin_clean == 1 &
                    as.character(io_ill_2) != "1" &
                    !is.na(io_illsp_2)
            )
    )

#========================================================
# QC 7: HOSPITALIZATION SPECIFICATION WITHOUT YES RESPONSE
#========================================================

io_hospsp_qc <- io_data %>%
    filter(
        (
            as.character(io_hosp) != "1" &
                !is.na(io_hospsp)
        ) |
            (
                infant_twin_clean != 1 &
                    !is.na(io_hospsp_2)
            ) |
            (
                infant_twin_clean == 1 &
                    as.character(io_hosp_2) != "1" &
                    !is.na(io_hospsp_2)
            )
    )

#========================================================
# QC 8: DUPLICATE PARTICIPANT-VISIT RECORDS
#========================================================

io_duplicate_visit_qc <- io_data %>%
    count(clt_ptid, visit_type, name = "n_records") %>%
    filter(n_records > 1)