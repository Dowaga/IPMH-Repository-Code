# Header -----------------------------------------------------------------------
    
    # Author(s): Dowaga
    # Date: November 04, 2026
    # This is a script to prepare a cleaned RCT HIV Care and Treatment
    # that's ready for analysis, manuscript writing, and sharing 
    
    # Setup ------------------------------------------------------------------------
# Reference source codes & other dependencies:
source("Dependencies.R")
source("DataTeam_ipmh.R")
source("data_import.R")


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 1. only keep the databases we need----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
rm(list = setdiff(ls(), c("ppw_rct_df", "ipmh_filepath",
                          "data_freeze", "clean_dir")))


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 2. Create visit type from REDCap events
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
# 3. Select HIV Care & Treatment Variables and create baseline HIV status
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
hivct_df <- ppw_rct_df %>%
    group_by(clt_ptid) %>%
    mutate(
        
        # Determine enrollment HIV status once per participant
        enrollment_hiv_status = case_when(
            any(
                visit_type == "Enrollment" &
                    med_pastdiag___2 == "Checked",
                na.rm = TRUE
            ) ~ "LHIV",
            TRUE ~ "HIV-negative"
        ),
        
        # Carry enrollment status forward to all visits
        baseline_hiv_status = enrollment_hiv_status
        
    ) %>%
    ungroup() %>%
    select(
        clt_ptid,
        clt_study_site,
        clt_date,
        visit_type,
        baseline_hiv_status,
        starts_with("hivct_"),
        hiv_care_and_treatment_complete
    )

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Check enrollment HIV status
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

hivct_df %>%
    filter(visit_type == "Enrollment") %>%
    tabyl(baseline_hiv_status)

# 417 participants were enrolled living with HIV
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 4. Keep all records for participants LHIV at enrollment
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

lhiv_ids <- hivct_df %>%
    filter(
        visit_type == "Enrollment",
        baseline_hiv_status == "LHIV"
    ) %>%
    pull(clt_ptid)

lhiv_data <- hivct_df %>%
    filter(clt_ptid %in% lhiv_ids) %>%
    mutate(
        clt_date = as.Date(clt_date)
    )

# Obtain each participant's enrollment date.
enrollment_dates <- lhiv_data %>%
    filter(visit_type == "Enrollment") %>%
    select(clt_ptid, clt_date) %>%
    distinct(clt_ptid, .keep_all = TRUE) %>%
    rename(enrollment_date = clt_date)

lhiv_data <- lhiv_data %>%
    left_join(enrollment_dates, by = "clt_ptid")



#========================================================
# HIV STATUS
# 1 = Living with HIV
# 0 = Not living with HIV
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_status_clean = case_when(
            as.character(hivct_status) %in% c("1", "Living with HIV") ~ 1,
            as.character(hivct_status) %in% c("0", "Not living with HIV") ~ 0,
            TRUE ~ NA_real_
        )
    )


#========================================================
# KNOWLEDGE OF HIV STATUS AT PREGNANCY
# 1 = Yes; 0 = No; -2 = No answer
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_knowstatus_preg_clean = case_when(
            as.character(hivct_knowstatus_preg) %in% c("1", "Yes") ~ 1,
            as.character(hivct_knowstatus_preg) %in% c("0", "No") ~ 0,
            TRUE ~ NA_real_
        )
    )

#========================================================
# HIV DIAGNOSIS VARIABLES
#========================================================

#========================================================
# KNOWLEDGE OF HIV DIAGNOSIS DATE/YEAR
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_knowstatus_knowdate_clean = case_when(
            as.character(hivct_knowstatus_knowdate) %in%
                c("1", "Yes, knows date") ~ "Yes, knows date",
            as.character(hivct_knowstatus_knowdate) %in%
                c("2", "Yes, knows year") ~ "Yes, knows year",
            as.character(hivct_knowstatus_knowdate) %in%
                c("0", "No") ~ "No",
            TRUE ~ NA_character_
        )
    )

#========================================================
# REPORTED HIV DIAGNOSIS DATE
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_diagnosis_date = case_when(
            hivct_knowstatus_knowdate_clean == "Yes, knows date" ~
                suppressWarnings(lubridate::ymd(
                    as.character(hivct_knowstatus_date)
                )),
            TRUE ~ as.Date(NA)
        )
    )

#========================================================
# REPORTED HIV DIAGNOSIS YEAR
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_diagnosis_year_reported = suppressWarnings(
            as.numeric(as.character(hivct_knowstatus_year))
        )
    )

        
# Recover a calendar year mistakenly entered in the duration field.
# Only do this when the participant reported knowing the year or
# reported "No" but entered a calendar year in the numeric field.

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_knowstatus_num_numeric = suppressWarnings(
            as.numeric(as.character(hivct_knowstatus_num))
        )
    )

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_diagnosis_year = case_when(
            hivct_knowstatus_knowdate_clean == "Yes, knows year" &
                between(hivct_diagnosis_year_reported, 1980,
                        lubridate::year(Sys.Date())) &
                hivct_diagnosis_year_reported != 9999 ~
                hivct_diagnosis_year_reported,
            
            hivct_knowstatus_knowdate_clean == "No" &
                hivct_knowstatus_units %in% c("2", 2, "Years") &
                between(hivct_knowstatus_num_numeric, 1980,
                        lubridate::year(Sys.Date())) ~
                hivct_knowstatus_num_numeric,
            
            TRUE ~ NA_real_
        )
    )

#========================================================
# HIV DIAGNOSIS DURATION UNITS
#========================================================

# Standardize reported diagnosis-duration units.
# Codes: 1 = Months, 2 = Years, -2 = No answer.

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_knowstatus_units_clean = case_when(
            as.character(hivct_knowstatus_units) %in%
                c("1", "Months", "Months (if < 1 year)") ~ "Months",
            as.character(hivct_knowstatus_units) %in%
                c("2", "Years") ~ "Years",
            TRUE ~ NA_character_
        )
    )

#========================================================
# HIV DIAGNOSIS DURATION NUMBER
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_knowstatus_num_clean = suppressWarnings(
            as.numeric(as.character(hivct_knowstatus_num))
        )
    )

# Duration in months: 0-11 months
lhiv_data <- lhiv_data %>%
    mutate(
        hivct_months_lhiv = case_when(
            hivct_knowstatus_knowdate_clean == "No" &
                hivct_knowstatus_units_clean == "Months" &
                between(hivct_knowstatus_num_clean, 0, 11) ~
                hivct_knowstatus_num_clean,
            TRUE ~ NA_real_
        )
    )

# Duration in years: positive values only.
# Exclude sentinel values and calendar years.
lhiv_data <- lhiv_data %>%
    mutate(
        hivct_years_lhiv = case_when(
            hivct_knowstatus_knowdate_clean == "No" &
                hivct_knowstatus_units_clean == "Years" &
                !is.na(hivct_knowstatus_num_clean) &
                hivct_knowstatus_num_clean > 0 &
                hivct_knowstatus_num_clean != 9999 &
                !between(
                    hivct_knowstatus_num_clean,
                    1900,
                    lubridate::year(Sys.Date())
                ) ~ hivct_knowstatus_num_clean,
            TRUE ~ NA_real_
        )
    )
#========================================================
# ESTIMATED HIV DIAGNOSIS DATE
#========================================================

# Estimate diagnosis date using participant enrollment date (clt_date)
# as the reference date for reported duration.
#
# Priority:
# 1. Known diagnosis year: use 30 June of the reported year.
# 2. Reported duration in months: subtract months from enrollment date.
# 3. Reported duration in years: subtract years from enrollment date.
# 4. Otherwise, retain missing.

lhiv_data <- lhiv_data %>%
    mutate(
        clt_date = as.Date(clt_date),
        
        hivct_diagnosis_estdate = case_when(
            
            # Known diagnosis year
            !is.na(hivct_diagnosis_year) &
                hivct_diagnosis_year != 9999 ~
                lubridate::make_date(
                    year = as.integer(hivct_diagnosis_year),
                    month = 6,
                    day = 30
                ),
            
            # Known duration in months
            !is.na(hivct_months_lhiv) &
                !is.na(clt_date) ~
                lubridate::add_with_rollback(
                    clt_date,
                    lubridate::period(
                        month = -round(hivct_months_lhiv)
                    )
                ),
            
            # Known duration in years
            !is.na(hivct_years_lhiv) &
                !is.na(clt_date) ~
                lubridate::add_with_rollback(
                    clt_date,
                    lubridate::period(
                        year = -round(hivct_years_lhiv)
                    )
                ),
            
            TRUE ~ as.Date(NA)
        )
    )


#========================================================
# FINAL HIV DIAGNOSIS DATE
#========================================================
# Prioritize the actual diagnosis date over the estimated date.
lhiv_data <- lhiv_data %>%
    group_by(clt_ptid) %>%
    mutate(
        hivct_diagnosis_known_est_date = coalesce(
            hivct_diagnosis_date,
            hivct_diagnosis_estdate
        )
    )

# Carry the available diagnosis date across visits
lhiv_data <- lhiv_data %>%
    arrange(clt_ptid, clt_date) %>%
    group_by(clt_ptid) %>%
    fill(
        hivct_diagnosis_known_est_date,
        .direction = "downup"
    ) %>%
    ungroup()

#========================================================
# ART VARIABLES----
#========================================================
#========================================================
# ART INITIATION BEFORE/DURING PREGNANCY
# 1 = Before pregnancy
# 2 = During pregnancy
# 3 = Have not started ART
# -2 = No answer
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_artstart_preg_clean = case_when(
            as.character(hivct_artstart_preg) %in%
                c("1", "Before pregnancy") ~ "Before pregnancy",
            as.character(hivct_artstart_preg) %in%
                c("2", "During pregnancy") ~ "During pregnancy",
            as.character(hivct_artstart_preg) %in%
                c("3", "Have not started ART") ~ "Have not started ART",
            TRUE ~ NA_character_
        )
    )

#========================================================
# KNOWLEDGE OF ART START DATE/YEAR
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_artstart_knowdate_clean = case_when(
            as.character(hivct_artstart_knowdate) %in%
                c("1", "Yes, knows date") ~ "Yes, knows date",
            as.character(hivct_artstart_knowdate) %in%
                c("2", "Yes, knows year") ~ "Yes, knows year",
            as.character(hivct_artstart_knowdate) %in%
                c("0", "No") ~ "No",
            TRUE ~ NA_character_
        )
    )

#========================================================
# REPORTED ART START DATE
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_artstart_date_clean = case_when(
            hivct_artstart_knowdate_clean == "Yes, knows date" ~
                suppressWarnings(lubridate::ymd(
                    as.character(hivct_artstart_date)
                )),
            TRUE ~ as.Date(NA)
        )
    )

#========================================================
# REPORTED ART START YEAR
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_artstart_year_numeric = suppressWarnings(
            as.numeric(as.character(hivct_artstart_year))
        )
    )

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_artstart_year_clean = case_when(
            hivct_artstart_knowdate_clean == "Yes, knows year" &
                between(
                    hivct_artstart_year_numeric,
                    1980,
                    lubridate::year(Sys.Date())
                ) &
                hivct_artstart_year_numeric != 9999 ~
                hivct_artstart_year_numeric,
            TRUE ~ NA_real_
        )
    )

#========================================================
# ART DURATION UNIT
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_artduration_unit_clean = case_when(
            as.character(hivct_artduration_unit) %in%
                c("1", "Months", "Months (if < 1 year)") ~ "Months",
            as.character(hivct_artduration_unit) %in%
                c("2", "Years") ~ "Years",
            TRUE ~ NA_character_
        )
    )

#========================================================
# ART DURATION NUMBER
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_artduration_num_clean = suppressWarnings(
            as.numeric(as.character(hivct_artduration_num))
        )
    )

# Duration in months
lhiv_data <- lhiv_data %>%
    mutate(
        hivct_artduration_months = case_when(
            hivct_artstart_knowdate_clean == "No" &
                hivct_artduration_unit_clean == "Months" &
                !is.na(hivct_artduration_num_clean) &
                hivct_artduration_num_clean >= 0 &
                hivct_artduration_num_clean != 9999 ~
                hivct_artduration_num_clean,
            TRUE ~ NA_real_
        )
    )

# Duration in years
lhiv_data <- lhiv_data %>%
    mutate(
        hivct_artduration_years = case_when(
            hivct_artstart_knowdate_clean == "No" &
                hivct_artduration_unit_clean == "Years" &
                !is.na(hivct_artduration_num_clean) &
                hivct_artduration_num_clean > 0 &
                hivct_artduration_num_clean != 9999 &
                !between(
                    hivct_artduration_num_clean,
                    1900,
                    lubridate::year(Sys.Date())
                ) ~ hivct_artduration_num_clean,
            TRUE ~ NA_real_
        )
    )

#========================================================
# ESTIMATED ART START DATE
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_artstart_estdate = case_when(
            !is.na(hivct_artstart_year_clean) ~
                lubridate::make_date(
                    year = as.integer(hivct_artstart_year_clean),
                    month = 6,
                    day = 30
                ),
            
            !is.na(hivct_artduration_months) &
                !is.na(enrollment_date) ~
                lubridate::add_with_rollback(
                    enrollment_date,
                    lubridate::period(
                        month = -round(hivct_artduration_months)
                    )
                ),
            
            !is.na(hivct_artduration_years) &
                !is.na(enrollment_date) ~
                lubridate::add_with_rollback(
                    enrollment_date,
                    lubridate::period(
                        year = -round(hivct_artduration_years)
                    )
                ),
            
            TRUE ~ as.Date(NA)
        )
    )

# Final ART start date: reported date takes priority
lhiv_data <- lhiv_data %>%
    mutate(
        hivct_artstart_known_est_date = coalesce(
            hivct_artstart_date_clean,
            hivct_artstart_estdate
        )
    )

# Carry the available ART start date across visits
lhiv_data <- lhiv_data %>%
    arrange(clt_ptid, clt_date) %>%
    group_by(clt_ptid) %>%
    fill(
        hivct_artstart_known_est_date,
        .direction = "downup"
    ) %>%
    ungroup()

#========================================================
# HIV CARE VARIABLES----
#========================================================

#========================================================
# CURRENT HIV CARE LOCATION
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_hivcare_clean = case_when(
            as.character(hivct_hivcare) %in% c("1", "CCC in this facility") ~
                "CCC in this facility",
            as.character(hivct_hivcare) %in% c("2", "CCC in a different facility") ~
                "CCC in a different facility",
            as.character(hivct_hivcare) %in% c("3", "ANC/MCH clinic in this facility") ~
                "ANC/MCH clinic in this facility",
            as.character(hivct_hivcare) %in% c("4", "ANC/MCH clinic in a different facility") ~
                "ANC/MCH clinic in a different facility",
            as.character(hivct_hivcare) %in% c("99", "Other") ~ "Other",
            TRUE ~ NA_character_
        )
    )

#========================================================
# HIV CARE FACILITY
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_hivcare_fac_clean = trimws(
            as.character(hivct_hivcare_fac)
        )
    )

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_hivcare_fac_clean = na_if(
            hivct_hivcare_fac_clean, ""
        )
    )

#========================================================
# OTHER HIV CARE LOCATION
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_hivcare_fac_other_clean = trimws(
            as.character(hivct_hivcare_fac_other)
        )
    )

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_hivcare_fac_other_clean = na_if(
            hivct_hivcare_fac_other_clean, ""
        )
    )

#========================================================
# ART DURATION CATEGORY
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_art_lngth_clean = case_when(
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_art_lngth) %in%
                c("1", "< 6mo") ~ "< 6mo",
            
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_art_lngth) %in%
                c("2", "6 mo to 1 yr") ~ "6 mo to 1 yr",
            
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_art_lngth) %in%
                c("3", ">1 yr") ~ ">1 yr",
            
            TRUE ~ NA_character_
        )
    )

#========================================================
# CURRENT ART REGIMEN
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        art_current_regimen = case_when(
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_artreg_curr) %in%
                c("1", "TDF/ 3TC/ DTG") ~ "TDF/ 3TC/ DTG",
            
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_artreg_curr) %in%
                c("2", "TDF/ 3TC/ EFV") ~ "TDF/ 3TC/ EFV",
            
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_artreg_curr) %in%
                c("3", "3TC/ TDF/ ATVr") ~ "3TC/ TDF/ ATVr",
            
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_artreg_curr) %in%
                c("4", "3TC/ TDF/ Kaletra") ~ "3TC/ TDF/ Kaletra",
            
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_artreg_curr) %in%
                c("5", "ABC/ 3TC/ ATVr") ~ "ABC/ 3TC/ ATVr",
            
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_artreg_curr) %in%
                c("6", "3TC/ AZT/ ATVr") ~ "3TC/ AZT/ ATVr",
            
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_artreg_curr) %in%
                c("99", "Other") ~ "Other",
            
            TRUE ~ NA_character_
        )
    )

#========================================================
# OTHER CURRENT ART REGIMEN
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        other_current_regimens = case_when(
            art_current_regimen == "Other" &
                !is.na(hivct_artreg_other_curr) ~
                trimws(as.character(hivct_artreg_other_curr)),
            TRUE ~ NA_character_
        )
    )

lhiv_data <- lhiv_data %>%
    mutate(
        other_current_regimens = na_if(
            other_current_regimens, ""
        )
    )

#========================================================
# ART SWITCH IN THE PAST YEAR
# 1 = Yes; 0 = No
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_art_switch_clean = case_when(
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_art_switch) %in% c("1", "Yes") ~ 1,
            hivct_artstart_preg_clean %in%
                c("Before pregnancy", "During pregnancy") &
                as.character(hivct_art_switch) %in% c("0", "No") ~ 0,
            TRUE ~ NA_real_
        )
    )

#========================================================
# DATE OF ART SWITCH
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_art_switch_date_clean = case_when(
            hivct_art_switch_clean == 1 ~
                suppressWarnings(lubridate::ymd(
                    as.character(hivct_art_switch_date)
                )),
            TRUE ~ as.Date(NA)
        )
    )

#========================================================
# REGIMEN CLASS SWITCHED TO
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_regimen_switchto_clean = case_when(
            hivct_art_switch_clean == 1 &
                as.character(hivct_artswit_regimen) %in%
                c("1", "NRTI") ~ "NRTI",
            hivct_art_switch_clean == 1 &
                as.character(hivct_artswit_regimen) %in%
                c("2", "INSTI") ~ "INSTI",
            hivct_art_switch_clean == 1 &
                as.character(hivct_artswit_regimen) %in%
                c("3", "NNRTI") ~ "NNRTI",
            hivct_art_switch_clean == 1 &
                as.character(hivct_artswit_regimen) %in%
                c("4", "PI") ~ "PI",
            hivct_art_switch_clean == 1 &
                as.character(hivct_artswit_regimen) %in%
                c("5", "DTG") ~ "DTG",
            TRUE ~ NA_character_
        )
    )

#========================================================
# REASON FOR ART REGIMEN SWITCH
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_art_switch_reason_clean = case_when(
            hivct_art_switch_clean == 1 &
                as.character(hivct_art_switch_reason) %in%
                c("1", "Drug resistance") ~ "Drug resistance",
            hivct_art_switch_clean == 1 &
                as.character(hivct_art_switch_reason) %in%
                c("2", "Recommendation in pregnancy") ~
                "Recommendation in pregnancy",
            hivct_art_switch_clean == 1 &
                as.character(hivct_art_switch_reason) %in%
                c("3", "Side effects") ~ "Side effects",
            hivct_art_switch_clean == 1 &
                as.character(hivct_art_switch_reason) %in%
                c("-7", "Don't know") ~ "Don't know",
            hivct_art_switch_clean == 1 &
                as.character(hivct_art_switch_reason) %in%
                c("-1", "Other") ~ "Other",
            TRUE ~ NA_character_
        )
    )

#========================================================
# OTHER REASON FOR ART REGIMEN SWITCH
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_swreasonsp_clean = case_when(
            hivct_art_switch_reason_clean == "Other" &
                !is.na(hivct_swreasonsp) ~
                trimws(as.character(hivct_swreasonsp)),
            TRUE ~ NA_character_
        )
    )

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_swreasonsp_clean = na_if(
            hivct_swreasonsp_clean, ""
        )
    )

#========================================================
# MOST RECENT VIRAL LOAD
# 99 = Missing
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_vl_numeric = suppressWarnings(
            as.numeric(as.character(hivct_vl))
        )
    )

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_vl_clean = case_when(
            !is.na(hivct_vl_numeric) &
                hivct_vl_numeric >= 0 &
                hivct_vl_numeric != 99 ~
                hivct_vl_numeric,
            TRUE ~ NA_real_
        )
    )

#========================================================
# VIRAL LOAD DATE
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_date_vl_clean = case_when(
            !is.na(hivct_vl_clean) ~
                suppressWarnings(lubridate::ymd(
                    as.character(hivct_date_vl)
                )),
            TRUE ~ as.Date(NA)
        )
    )

#========================================================
# HIV DISCLOSURE TO PARTNER
# 1 = Yes; 0 = No; -8 = Not applicable
#========================================================

lhiv_data <- lhiv_data %>%
    mutate(
        hivct_hiv_discl_partner_clean = case_when(
            as.character(hivct_hiv_discl_partner) %in%
                c("1", "Yes") ~ 1,
            as.character(hivct_hiv_discl_partner) %in%
                c("0", "No") ~ 0,
            as.character(hivct_hiv_discl_partner) %in%
                c("-8", "N/A, no partner") ~ -8,
            TRUE ~ NA_real_
        )
    )

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# FINAL HIV CARE AND TREATMENT ANALYSIS DATASET
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

hiv_care_treat_clean <- lhiv_data %>%
    arrange(clt_ptid, clt_date) %>%
    transmute(
        
        #====================================================
        # IDENTIFIERS AND VISIT INFORMATION
        #====================================================
        
        clt_ptid,
        clt_study_site,
        visit_type,
        clt_date,
        enrollment_date,
        baseline_hiv_status,
        
        #====================================================
        # HIV STATUS
        #====================================================
        
        hiv_status = hivct_status_clean,
        knew_hiv_status_at_pregnancy = hivct_knowstatus_preg_clean,
        
        #====================================================
        # HIV DIAGNOSIS INFORMATION
        #====================================================
        
        hiv_diagnosis_date = hivct_diagnosis_known_est_date,
        
        hiv_diagnosis_date_source = case_when(
            !is.na(hivct_diagnosis_date) ~ "Reported date",
            !is.na(hivct_diagnosis_estdate) ~ "Estimated",
            TRUE ~ NA_character_
        ),
        
        hiv_diagnosis_year = hivct_diagnosis_year,
        hiv_diagnosis_months = hivct_months_lhiv,
        hiv_diagnosis_years = hivct_years_lhiv,
        
        #====================================================
        # ART INITIATION
        #====================================================
        
        art_started_before_or_during_pregnancy =
            hivct_artstart_preg_clean,
        
        art_start_date = hivct_artstart_known_est_date,
        
        art_start_date_source = case_when(
            !is.na(hivct_artstart_date_clean) ~ "Reported date",
            !is.na(hivct_artstart_estdate) ~ "Estimated",
            TRUE ~ NA_character_
        ),
        
        art_start_year = hivct_artstart_year_clean,
        art_duration_months = hivct_artduration_months,
        art_duration_years = hivct_artduration_years,
        art_duration_category = hivct_art_lngth_clean,
        
        #====================================================
        # CURRENT ART REGIMEN
        #====================================================
        
        current_art_regimen = art_current_regimen,
        current_art_regimen_other = other_current_regimens,
        
        #====================================================
        # ART REGIMEN SWITCHING
        #====================================================
        
        art_switched_past_year = hivct_art_switch_clean,
        art_switch_date = hivct_art_switch_date_clean,
        art_regimen_class_switched_to =
            hivct_regimen_switchto_clean,
        art_switch_reason = hivct_art_switch_reason_clean,
        art_switch_reason_other = hivct_swreasonsp_clean,
        
        #====================================================
        # HIV CARE
        #====================================================
        
        hiv_care_location = hivct_hivcare_clean,
        hiv_care_facility = hivct_hivcare_fac_clean,
        hiv_care_facility_other = hivct_hivcare_fac_other_clean,
        
        #====================================================
        # VIRAL LOAD
        #====================================================
        
        viral_load = hivct_vl_clean,
        viral_load_date = hivct_date_vl_clean,
        
        #====================================================
        # HIV DISCLOSURE
        #====================================================
        
        hiv_disclosed_partner = hivct_hiv_discl_partner_clean
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# QUALITY CONTROL----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#========================================================
# A. HIV STATUS AND DIAGNOSIS CONSISTENCY
#========================================================

# Check participants with conflicting HIV status responses
# A change may be legitimate where a participant was newly diagnosed.
status_qc <- lhiv_data %>%
    group_by(clt_ptid) %>%
    summarise(
        n_status = n_distinct(hivct_status, na.rm = TRUE),
        n_newdiag = n_distinct(hivct_newdiag, na.rm = TRUE),
        .groups = "drop"
    ) %>%
    filter(n_status > 1 | n_newdiag > 1)

status_qc_records <- lhiv_data %>%
    filter(clt_ptid %in% status_qc$clt_ptid) %>%
    select(
        clt_ptid, visit_type, clt_date,
        hivct_status, hivct_status,
        hivct_newdiag, hivct_newdiag
    ) %>%
    arrange(clt_ptid, clt_date)

#========================================================
# B. HIV DIAGNOSIS DATE QC
#========================================================

# Reported diagnosis dates after enrollment
diagnosis_future_date_qc <- lhiv_data %>%
    filter(
        !is.na(hivct_diagnosis_date),
        !is.na(enrollment_date),
        hivct_diagnosis_date > enrollment_date
    ) %>%
    select(
        clt_ptid, visit_type, enrollment_date,
        hivct_knowstatus_date, hivct_diagnosis_date
    )

# Estimated diagnosis dates after enrollment or before 1980
diagnosis_estdate_qc <- lhiv_data %>%
    filter(
        !is.na(hivct_diagnosis_estdate),
        !is.na(enrollment_date),
        hivct_diagnosis_estdate > enrollment_date |
            hivct_diagnosis_estdate < as.Date("1980-01-01")
    ) %>%
    select(
        clt_ptid, enrollment_date,
        hivct_knowstatus_knowdate,
        hivct_knowstatus_year,
        hivct_knowstatus_units,
        hivct_knowstatus_num,
        hivct_months_lhiv,
        hivct_years_lhiv,
        hivct_diagnosis_estdate
    )

# Diagnosis year after enrollment year
diagnosis_future_year_qc <- lhiv_data %>%
    filter(
        !is.na(hivct_diagnosis_year),
        !is.na(enrollment_date),
        hivct_diagnosis_year > lubridate::year(enrollment_date)
    ) %>%
    select(
        clt_ptid, enrollment_date,
        hivct_diagnosis_year
    )

# Diagnosis date missing despite reported date knowledge
diagnosis_missing_date_qc <- lhiv_data %>%
    filter(
        hivct_knowstatus_knowdate_clean == "Yes, knows date",
        is.na(hivct_diagnosis_date)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_knowstatus_knowdate,
        hivct_knowstatus_date, 
        hivct_diagnosis_date
    )

# Diagnosis year missing despite reported year knowledge
diagnosis_missing_year_qc <- lhiv_data %>%
    filter(
        hivct_knowstatus_knowdate_clean == "Yes, knows year",
        is.na(hivct_diagnosis_year)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_knowstatus_knowdate,
        hivct_knowstatus_year,
        hivct_knowstatus_num
    )

# Invalid or unusually long diagnosis durations
diagnosis_duration_qc <- lhiv_data %>%
    filter(
        (!is.na(hivct_months_lhiv) &
             !between(hivct_months_lhiv, 0, 11)) |
            (!is.na(hivct_years_lhiv) &
                 hivct_years_lhiv > 60)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_knowstatus_units,
        hivct_knowstatus_num,
        hivct_months_lhiv,
        hivct_years_lhiv
    )

#========================================================
# C. ART INITIATION QC
#========================================================

# ART initiation status distribution
lhiv_data %>%
    tabyl(hivct_artstart_preg_clean)

# ART start date after enrollment
art_future_date_qc <- lhiv_data %>%
    filter(
        !is.na(hivct_artstart_date_clean),
        !is.na(enrollment_date),
        hivct_artstart_date_clean > enrollment_date
    ) %>%
    select(
        clt_ptid, visit_type, enrollment_date,
        hivct_artstart_date,
        hivct_artstart_date_clean
    )

# Estimated ART start date after enrollment or before 1980
art_estdate_qc <- lhiv_data %>%
    filter(
        !is.na(hivct_artstart_estdate),
        !is.na(enrollment_date),
        hivct_artstart_estdate > enrollment_date |
            hivct_artstart_estdate < as.Date("1980-01-01")
    ) %>%
    select(
        clt_ptid, enrollment_date,
        hivct_artstart_knowdate,
        hivct_artstart_year,
        hivct_artduration_unit,
        hivct_artduration_num,
        hivct_artduration_months,
        hivct_artduration_years,
        hivct_artstart_estdate
    )

# ART start year after enrollment year
art_future_year_qc <- lhiv_data %>%
    filter(
        !is.na(hivct_artstart_year_clean),
        !is.na(enrollment_date),
        hivct_artstart_year_clean > lubridate::year(enrollment_date)
    ) %>%
    select(
        clt_ptid, enrollment_date,
        hivct_artstart_year_clean
    )

# ART start date missing despite reported date knowledge
art_missing_date_qc <- lhiv_data %>%
    filter(
        hivct_artstart_knowdate_clean == "Yes, knows date",
        is.na(hivct_artstart_date_clean)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_artstart_knowdate,
        hivct_artstart_date
    )

# ART start year missing despite reported year knowledge
art_missing_year_qc <- lhiv_data %>%
    filter(
        hivct_artstart_knowdate_clean == "Yes, knows year",
        is.na(hivct_artstart_year_clean)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_artstart_knowdate,
        hivct_artstart_year
    )

# ART started before HIV diagnosis
art_before_diagnosis_qc <- lhiv_data %>%
    filter(
        !is.na(hivct_artstart_known_est_date),
        !is.na(hivct_diagnosis_known_est_date),
        hivct_artstart_known_est_date <
            hivct_diagnosis_known_est_date
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_diagnosis_known_est_date,
        hivct_artstart_known_est_date
    )

#========================================================
# D. ART SWITCHING QC
#========================================================

# Participants reporting ART switch but missing switch date
art_switch_missing_date_qc <- lhiv_data %>%
    filter(
        hivct_art_switch_clean == 1,
        is.na(hivct_art_switch_date_clean)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_art_switch,
        hivct_art_switch_date
    )

# Participants reporting ART switch but missing regimen class
art_switch_missing_regimen_qc <- lhiv_data %>%
    filter(
        hivct_art_switch_clean == 1,
        is.na(hivct_regimen_switchto_clean)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_art_switch,
        hivct_artswit_regimen
    )

# Participants reporting ART switch but missing reason
art_switch_missing_reason_qc <- lhiv_data %>%
    filter(
        hivct_art_switch_clean == 1,
        is.na(hivct_art_switch_reason_clean)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_art_switch,
        hivct_art_switch_reason
    )

# Other reason selected but specification missing
art_switch_other_missing_qc <- lhiv_data %>%
    filter(
        hivct_art_switch_reason_clean == "Other",
        is.na(hivct_swreasonsp_clean)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_art_switch_reason,
        hivct_swreasonsp
    )

#========================================================
# E. HIV CARE LOCATION QC
#========================================================

# Different facility selected but facility name missing
hivcare_missing_facility_qc <- lhiv_data %>%
    filter(
        hivct_hivcare_clean %in%
            c(
                "CCC in a different facility",
                "ANC/MCH clinic in a different facility"
            ),
        is.na(hivct_hivcare_fac_clean)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_hivcare,
        hivct_hivcare_fac
    )

# Other facility location selected but specification missing
hivcare_other_missing_qc <- lhiv_data %>%
    filter(
        as.character(hivct_hivcare) %in% c("99", "Other"),
        is.na(hivct_hivcare_fac_other_clean)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_hivcare,
        hivct_hivcare_fac_other
    )

#========================================================
# F. VIRAL LOAD QC
#========================================================

# Viral load recorded but date missing
vl_missing_date_qc <- lhiv_data %>%
    filter(
        !is.na(hivct_vl_clean),
        is.na(hivct_date_vl_clean)
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_vl, hivct_date_vl
    )

# Viral load date after the visit date
vl_future_date_qc <- lhiv_data %>%
    filter(
        !is.na(hivct_date_vl_clean),
        !is.na(clt_date),
        hivct_date_vl_clean > clt_date
    ) %>%
    select(
        clt_ptid, visit_type, clt_date,
        hivct_vl_clean, hivct_date_vl_clean
    )

# Viral load date before HIV diagnosis date
vl_before_diagnosis_qc <- lhiv_data %>%
    filter(
        !is.na(hivct_date_vl_clean),
        !is.na(hivct_diagnosis_known_est_date),
        hivct_date_vl_clean < hivct_diagnosis_known_est_date
    ) %>%
    select(
        clt_ptid, visit_type,
        hivct_diagnosis_known_est_date,
        hivct_date_vl_clean
    )

#========================================================
# G. HIV DISCLOSURE QC
#========================================================

# Review disclosure status
lhiv_data %>%
    tabyl(hivct_hiv_discl_partner_clean)

# Check inconsistent disclosure responses across visits
disclosure_status_qc <- lhiv_data %>%
    group_by(clt_ptid) %>%
    summarise(
        n_disclosure = n_distinct(
            hivct_hiv_discl_partner_clean,
            na.rm = TRUE
        ),
        .groups = "drop"
    ) %>%
    filter(n_disclosure > 1)

disclosure_status_qc_records <- lhiv_data %>%
    filter(clt_ptid %in% disclosure_status_qc$clt_ptid) %>%
    select(
        clt_ptid, visit_type, clt_date,
        hivct_hiv_discl_partner,
        hivct_hiv_discl_partner_clean
    ) %>%
    arrange(clt_ptid, clt_date)

#========================================================
# H. DUPLICATE AND COMPLETENESS QC
#========================================================

# Check duplicate participant-visit records
duplicate_visit_qc <- lhiv_data %>%
    count(clt_ptid, visit_type) %>%
    filter(n > 1)

# Check missing participant identifiers
missing_id_qc <- lhiv_data %>%
    filter(is.na(clt_ptid) | trimws(as.character(clt_ptid)) == "")



# Review missingness in key cleaned variables
hivct_missingness_qc <- lhiv_data %>%
    summarise(
        across(
            c(
                hivct_status_clean,
                hivct_knowstatus_preg_clean,
                hivct_diagnosis_known_est_date,
                hivct_artstart_preg_clean,
                hivct_artstart_known_est_date,
                hivct_hivcare_clean,
                art_current_regimen,
                hivct_vl_clean,
                hivct_hiv_discl_partner_clean
            ),
            ~ sum(is.na(.x))
        )
    )
