# Header -----------------------------------------------------------------------

# Author(s): Dowaga
# Date: November 24, 2026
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
# 3. Select varibales from Pregnancy Outcomes----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
tpnc_df <- ppw_rct_df %>% 
    filter(visit_type == "6 Weeks") %>% 
    select(clt_ptid, clt_study_site, clt_date, visit_type, starts_with("tpnc_"), 
           pregnancy_outcomes_complete)


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 4. Select variables from SAEs for Still births or Miscarriages----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
ppw_sae_df <- ppw_sae_df %>%
    mutate(
        visit_type = case_when(
            grepl("Enrollment", redcap_event_name) ~ "Enrollment",
            grepl("6 Weeks", redcap_event_name) ~ "6 Weeks",
            grepl("14 Weeks", redcap_event_name) ~ "14 Weeks", 
            grepl("6 Months", redcap_event_name) ~ "6 Months",
            TRUE ~ NA_character_
        ),
        arm = case_when(
            grepl("Arm 1: Intervention", redcap_event_name) ~ "Intervention",
            grepl("Arm 2: Control", redcap_event_name) ~ "Control",
            TRUE ~ "Unknown"
        )
    )

# Still birth or Miscarriages
still_misc <- ppw_sae_df %>%
    select(record_id,starts_with("ae_"))%>% 
    filter(ae_yn == "Yes") %>%
    filter(str_detect(ae_cat, "Miscarriage or stillbirth")) %>% 
    select(record_id, ae_yn, ae_cat) %>% 
    rename(clt_ptid = record_id)

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 5. Join still birth and Miscarriages with pregnancy outcome
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
tpnc_df <- tpnc_df %>%
    left_join(still_misc, by = "clt_ptid") %>%
    mutate(
        tpnc_ended = case_when(
            ae_yn == "Yes" & ae_cat == "Miscarriage or stillbirth (loss of pregnancy) (SAE)" ~ "Yes",
            TRUE ~ tpnc_ended
        ),
        tpnc_lb = case_when(
            ae_yn == "Yes" & ae_cat == "Miscarriage or stillbirth (loss of pregnancy) (SAE)" ~ "No",
            TRUE ~ tpnc_lb
        )
    )


#--------------------------------------------------
# 6. Pregnancy ended
# 1 = Yes; 0 = No
#--------------------------------------------------

tpnc_df <- tpnc_df %>%
    
    mutate(
        tpnc_ended_clean = case_when(
            tpnc_ended == "Yes" ~ 1,
            tpnc_ended == "No"  ~ 0,
            TRUE ~ NA_real_
        ))
        
        
#--------------------------------------------------
# 7. Live birth
# 1 = Yes; 0 = No
# Applicable when pregnancy ended
#--------------------------------------------------
# Check those who experience stillbirthsor miscariage 


tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_lb_clean = case_when(
            tpnc_ended_clean == 1 & tpnc_lb == "Yes" ~ 1,
            tpnc_ended_clean == 1 & tpnc_lb == "No"  ~ 0,
            TRUE ~ NA_real_
        )
    )


#--------------------------------------------------
# 8. Date pregnancy ended
# Applicable when pregnancy ended
#--------------------------------------------------

tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_date_clean = case_when(
            tpnc_ended_clean == 1 ~ as.Date(tpnc_date),
            TRUE ~ as.Date(NA)
        )
    )


#--------------------------------------------------
# 9. Gestational age at birth
# Calculated using LMP and pregnancy end date
# Retain plausible values: 1-45 weeks
#--------------------------------------------------
# Enrollment LMP
lmp_df <- ppw_rct_df %>% 
    filter(visit_type == "Enrollment") %>% 
    select(clt_ptid, med_lmp)

# Add LMP to pregnancy outcomes dataset
tpnc_df <- tpnc_df %>%
    left_join(lmp_df, by = "clt_ptid")

tpnc_df <- tpnc_df %>%
    mutate(
        
        med_lmp = as.Date(med_lmp),
        tpnc_date_clean = as.Date(tpnc_date_clean),
        
        # Calculated gestational age (weeks)
        tpnc_gestage_calc = case_when(
                !is.na(tpnc_date_clean) & !is.na(med_lmp) ~ 
                    as.numeric(tpnc_date_clean - med_lmp) / 7,
                TRUE ~ NA_real_
            )) 

#--------------------------------------------------
# 10. Abstracted gestational age
# Source: MCH booklet or Labour Department registry
# Retain plausible values: 1-45 weeks
#--------------------------------------------------

tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_gestfill_numeric = case_when(
            between(as.numeric(as.character(tpnc_gestfill)), 1, 45) ~
                as.numeric(as.character(tpnc_gestfill)),
            TRUE ~ NA_real_
        )
    )
#-----------------------------------------------------------------
# 11. Gestational age at birth abstracted from the MCH booklet
# or Labor Department registry.
# Convert to numeric and retain valid non-negative values.
#------------------------------------------------------------------
ppw_rct_df <- tpnc_df %>%
    mutate(
        tpnc_gestfill_clean = case_when(
            !is.na(as.numeric(as.character(tpnc_gestfill))) &
                as.numeric(as.character(tpnc_gestfill)) >= 0 ~
                as.numeric(as.character(tpnc_gestfill)),
            TRUE ~ NA_real_
        )
    )


#--------------------------------------------------
# 12. Final cleaned gestational age
#--------------------------------------------------
tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_gestage_final = round(
            case_when(
                tpnc_ended_clean == 1 &
                    tpnc_lb_clean == 1 &
                    !is.na(as.numeric(as.character(tpnc_gestage_calc))) ~
                    as.numeric(as.character(tpnc_gestage_calc)),
                
                tpnc_ended_clean == 1 &
                    tpnc_lb_clean == 1 &
                    !is.na(tpnc_gestfill_numeric) ~
                    tpnc_gestfill_numeric,
                
                TRUE ~ NA_real_
            ),
            2
        )
    )



#--------------------------------------------------
# 13. Source of abstracted gestational age
# Retain recognized sources only when gestational age was recorded.
#--------------------------------------------------
tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_gestfill_source_clean = case_when(
            !is.na(tpnc_gestfill_clean) &
                tpnc_gestfill_source %in%
                c("MCH Booklet", "Labor Department Registry") ~
                as.character(tpnc_gestfill_source),
            TRUE ~ NA_character_
        )
    )

#--------------------------------------------------
# 13. Place of delivery
# Retain the place of delivery for ended pregnancies resulting in live birth.
#--------------------------------------------------

tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_place_clean = case_when(
            tpnc_ended == "Yes" &
                tpnc_lb == "Yes" &
                tpnc_place %in% c(
                    "Health Facility",
                    "Home",
                    "Other"
                ) ~ as.character(tpnc_place),
            TRUE ~ NA_character_
        )
    )

#--------------------------------------------------
# 15. Mode of delivery
# 1 = Vaginal delivery
# 2 = Caesarean section
#--------------------------------------------------

# Mode of delivery for live births.
# Retain recognized delivery categories only.

tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_mode_clean = case_when(
            tpnc_ended == "Yes" &
                tpnc_lb == "Yes" &
                tpnc_mode %in% c(
                    "Vaginal delivery",
                    "Cesarian Section (C-section)"
                ) ~ as.character(tpnc_mode),
            TRUE ~ NA_character_
        )
    )


#--------------------------------------------------
# 16. First child's sex
# Clean the sex of the first child.
# Applicable only to live births.
#--------------------------------------------------
tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_sex_clean = case_when(
            tpnc_ended == "Yes" &
                tpnc_lb == "Yes" &
                tpnc_sex %in% c("Female", "Male") ~
                as.character(tpnc_sex),
            TRUE ~ NA_character_
        )
    )


#--------------------------------------------------
# 17. First child's birth measurements available
# Indicate whether birth weight and birth length
# were abstractable from available records.

tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_birth_abstr_clean = case_when(
            tpnc_ended == "Yes" &
                tpnc_lb == "Yes" &
                tpnc_birth_abstr == "Yes" ~ 1,
            tpnc_ended == "Yes" &
                tpnc_lb == "Yes" &
                tpnc_birth_abstr == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )


#--------------------------------------------------
# 18. First child's birth weight
# Clean only when birth measurements were abstractable.
# Retain non-negative values.
#--------------------------------------------------

tpcn_df <- tpnc_df %>%
    mutate(
        tpnc_birthweight_clean = case_when(
            tpnc_birth_abstr == "Yes" &
                !is.na(as.numeric(as.character(tpnc_birthweight))) &
                as.numeric(as.character(tpnc_birthweight)) >= 0 ~
                as.numeric(as.character(tpnc_birthweight)),
            TRUE ~ NA_real_
        )
    )

#--------------------------------------------------
# 19. First child's birth length
# Clean only when birth measurements were abstractable.
# Retain non-negative values.
#--------------------------------------------------
    
tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_birthlength_clean = case_when(
            tpnc_birth_abstr == "Yes" &
                !is.na(as.numeric(as.character(tpnc_birthlength))) &
                as.numeric(as.character(tpnc_birthlength)) >= 0 ~
                as.numeric(as.character(tpnc_birthlength)),
            TRUE ~ NA_real_
        )
    )

#--------------------------------------------------
# 20. Twin status - Identify whether the live-born child was a twin.
# Recode Yes = 1 and No = 0.
#--------------------------------------------------
tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_twin_clean = case_when(
            tpnc_ended == "Yes" &
                tpnc_lb == "Yes" &
                tpnc_twin == "Yes" ~ 1,
            tpnc_ended == "Yes" &
                tpnc_lb == "Yes" &
                tpnc_twin == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )

#--------------------------------------------------
# 21. Second child's sex
# 1 = Female; 0 = Male
# Applicable to twins only
#--------------------------------------------------

tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_sex_2_clean = case_when(
            tpnc_twin_clean == 1 &
                as.numeric(as.character(tpnc_sex_2)) %in% c(0, 1) ~
                as.numeric(as.character(tpnc_sex_2)),
            TRUE ~ NA_real_
        )
    )

#--------------------------------------------------------------
# 22. Indicate whether birth weight and birth length
# for the second child were abstractable.
#---------------------------------------------------------------

tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_birth_abstr_2_clean = case_when(
            tpnc_twin == "Yes" &
                tpnc_birth_abstr_2 == "Yes" ~ 1,
            tpnc_twin == "Yes" &
                tpnc_birth_abstr_2 == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )


#--------------------------------------------------
# 23. Second child's birth weight
# Birth weight in kilograms for the second child.
# Clean only when second-child measurements were abstractable.
#--------------------------------------------------
tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_birthweight_2_clean = case_when(
            tpnc_birth_abstr_2 == "Yes" &
                !is.na(as.numeric(as.character(tpnc_birthweight_2))) &
                as.numeric(as.character(tpnc_birthweight_2)) >= 0 ~
                as.numeric(as.character(tpnc_birthweight_2)),
            TRUE ~ NA_real_
        )
    )


#--------------------------------------------------
# 24. Second child's birth length
# Birth length in centimeters for the second child.
# Clean only when second-child measurements were abstractable.

tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_birthlength_2_clean = case_when(
            tpnc_birth_abstr_2 == "Yes" &
                !is.na(as.numeric(as.character(tpnc_birthlength_2))) &
                as.numeric(as.character(tpnc_birthlength_2)) >= 0 ~
                as.numeric(as.character(tpnc_birthlength_2)),
            TRUE ~ NA_real_
        )
    )

#========================================================
# INFANT HIV STATUS - FIRST CHILD
#========================================================

# 25. Clean HIV status of the first child.
# Retain valid HIV status categories.
#---------------------------------------------------------------

tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_ihiv_clean = case_when(
            tpnc_ihiv %in% c(
                "Positive",
                "Negative",
                "Not available"
            ) ~ as.character(tpnc_ihiv),
            TRUE ~ NA_character_
        )
    )

#--------------------------------------------------
# 26. Second child's HIV status
# Clean HIV status of the second child in twin pregnancies.
    # Retain valid HIV status categories.
#--------------------------------------------------
    
tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_ihiv_2_clean = case_when(
            tpnc_twin == "Yes" &
                tpnc_ihiv_2 %in% c(
                    "Positive",
                    "Negative",
                    "Not available"
                ) ~ as.character(tpnc_ihiv_2),
            TRUE ~ NA_character_
        )
    )
#------------------------------------------------------------------
# INFANT ARV PROPHYLAXIS - FIRST CHILD
# 27. Recode whether the first child was given ARV prophylaxis.
# Yes = 1; No = 0.
#-------------------------------------------------------------------

tpnc_df <- tpnc_df %>%
    mutate(
        tpnc_iarv_clean = case_when(
            tpnc_iarv == "Yes" ~ 1,
            tpnc_iarv == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )
#--------------------------------------------------------------------
# 28 Clean ARV prophylaxis status for the second child
# in twin pregnancies.
# Yes = 1; No = 0.
#-------------------------------------------------------------------
tpcn_df <- tpcn_df %>%
    mutate(
        tpnc_iarv_2_clean = case_when(
            tpnc_twin == "Yes" &
                tpnc_iarv_2 == "Yes" ~ 1,
            tpnc_twin == "Yes" &
                tpnc_iarv_2 == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )

#========================================================
# INFANT COTRIMOXAZOLE PROPHYLAXIS - FIRST CHILD
#========================================================

# 29.  Recode whether cotrimoxazole prophylaxis was initiated
# for the first child.
# Yes = 1; No = 0.
#---------------------------------------------------------------

tpcn_df <- tpcn_df %>%
    mutate(
        tpnc_icorti_clean = case_when(
            tpnc_icorti == "Yes" ~ 1,
            tpnc_icorti == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )
#----------------------------------------------------------------------
# 30. Clean cotrimoxazole prophylaxis status for the second child
# in twin pregnancies.
# Yes = 1; No = 0.
#----------------------------------------------------------------------
tpcn_df <- tpcn_df %>%
    mutate(
        tpnc_icorti_2_clean = case_when(
            tpnc_twin == "Yes" &
                tpnc_icorti_2 == "Yes" ~ 1,
            tpnc_twin == "Yes" &
                tpnc_icorti_2 == "No" ~ 0,
            TRUE ~ NA_real_
        )
    )

# QC: Identify ended pregnancies with missing pregnancy end dates.

tpnc_missing_enddate_qc <- tpcn_df%>%
    filter(
        tpnc_ended == "Yes" &
            is.na(tpnc_date_clean)
    )

# QC: Identify live births with missing gestational age.

tpnc_missing_gestage_qc <- tpnc_df %>%
    filter(
        tpnc_ended == "Yes" &
            tpnc_lb == "Yes" &
            is.na(tpnc_gestage_final)
    )


# QC: Identify first-child birth measurements marked abstractable
# but with missing birth weight or birth length.

tpnc_missing_birthmeasure_qc <- tpcn_df %>%
    filter(
        tpnc_birth_abstr == "Yes" &
            (
                is.na(tpnc_birthweight_clean) |
                    is.na(tpnc_birthlength_clean)
            )
    )

# QC: Identify second-child birth measurements marked abstractable
# but with missing birth weight or birth length.

tpnc_missing_birthmeasure_2_qc <- tpnc_df %>%
    filter(
        tpnc_twin == "Yes" &
            tpnc_birth_abstr_2 == "Yes" &
            (
                is.na(tpnc_birthweight_2_clean) |
                    is.na(tpnc_birthlength_2_clean)
            )
    )

# QC: Identify twin pregnancies with missing second-child HIV status.

tpnc_missing_ihiv_2_qc <- ppw_rct_df %>%
    filter(
        tpnc_twin == "Yes" &
            is.na(tpnc_ihiv_2_clean)
    )

# QC: Review the distribution of pregnancy outcomes.

tpnc_df %>%
    tabyl(tpnc_ended_clean, tpnc_lb_clean)

# QC: Review twin status among live births.

tpnc_df %>%
    tabyl(tpnc_twin_clean)

# QC: Review ARV and cotrimoxazole prophylaxis status.

tpnc_df%>%
    tabyl(tpnc_iarv_clean, tpnc_icorti_clean)

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Select cleaned pregnancy outcomes variables for analysis and storage
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

tpnc_clean_df <- tpnc_df %>%
    select(
        # Participant identification
        clt_ptid,
        clt_study_site,
        
        # Pregnancy outcome
        tpnc_ended_clean,
        tpnc_lb_clean,
        tpnc_date_clean,
        
        # Gestational age
        tpnc_gestage_final,
        
        # Delivery characteristics
        tpnc_place_clean,
        tpnc_mode_clean,
        
        # First infant
        tpnc_sex_clean,
        tpnc_birthweight_clean,
        tpnc_birthlength_clean,
        
        # Twin status
        tpnc_twin_clean,
        
        # Second infant (twins)
        tpnc_sex_2_clean,
        tpnc_birthweight_2_clean,
        tpnc_birthlength_2_clean,
        
        # Infant HIV status
        tpnc_ihiv_clean,
        tpnc_ihiv_2_clean,
        
        # Infant ARV prophylaxis
        tpnc_iarv_clean,
        tpnc_iarv_2_clean,
        
        # Infant cotrimoxazole prophylaxis
        tpnc_icorti_clean,
        tpnc_icorti_2_clean
    )
