# Header -----------------------------------------------------------------------

# Author(s): Dowaga
# Date: December 04, 2026
# This is a script to prepare a cleaned RCT WHO Quality of Life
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
        )) %>% 
    filter(!is.na(visit_type)) %>% 
    # Set visit order
    mutate(
        visit_type = factor(
            visit_type,
            levels = c(
                "Enrollment",
                "6 Weeks",
                "14 Weeks",
                "6 Months"
            )
        )
    )


#===============================================================================
# WHOQOL-BREF: DATA CLEANING, QUALITY CONTROL AND SCORING----
#===============================================================================

#-------------------------------------------------------------------------------
# 1. SELECT WHOQOL-BREF VARIABLES
#-------------------------------------------------------------------------------

whoqol_df <- ppw_rct_df %>%
    select(
        clt_ptid,
        clt_study_site,
        clt_date,
        visit_type,
        starts_with("qol_"),
        who_quality_of_life_complete
    )

# WHOQOL-BREF consists of 26 items:
# Q1-Q2: General quality of life and satisfaction with health.
# Q3-Q26: Four domains (physical, psychological, social and environment).

qol_items <- c(
    "qol_rate", "qol_sat",
    "qol_pain", "qol_medtreat",
    "qol_enjoy", "qol_mean", "qol_conc",
    "qol_safe", "qol_env",
    "qol_energy", "qol_bod", "qol_money",
    "qol_info", "qol_leis", "qol_get",
    "qol_sleep", "qol_perf", "qol_cap",
    "qol_self", "qol_rel", "qol_sex",
    "qol_sup", "qol_con", "qol_serv",
    "qol_trans", "qol_blue"
)

# Check that all expected items are available in the dataset.
missing_qol_variables <- setdiff(qol_items, names(whoqol_df))

#-------------------------------------------------------------------------------
# 2. INSPECT ORIGINAL ITEM RESPONSES
#-------------------------------------------------------------------------------

# Review the response categories recorded for each WHOQOL-BREF item.
qol_response_distribution <- whoqol_df %>%
    select(all_of(qol_items)) %>%
    pivot_longer(
        cols = everything(),
        names_to = "variable",
        values_to = "response"
    ) %>%
    mutate(response = as.character(response)) %>%
    count(variable, response, name = "frequency") %>%
    arrange(variable, response)

qol_response_distribution


#-------------------------------------------------------------------------------
# 3. CLEAN AND NUMERICALLY CODE INDIVIDUAL ITEMS
#-------------------------------------------------------------------------------

# All items are coded from 1 to 5.
# Higher scores consistently indicate better perceived quality of life.
#
# Pain, need for medical treatment and negative feelings are reverse-oriented
# in the questionnaire. Their mappings below already reverse the direction.
# Do not reverse these items again during domain scoring.

whoqol_df <- whoqol_df %>%
    mutate(
        # Q1: Overall quality of life
        qol_rate_number = case_when(
            qol_rate == "Very poor" ~ 1,
            qol_rate == "Poor" ~ 2,
            qol_rate == "Neither poor nor good" ~ 3,
            qol_rate == "Good" ~ 4,
            qol_rate == "Very good" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q2: Satisfaction with health
        qol_sat_number = case_when(
            qol_sat == "Very dissatisfied" ~ 1,
            qol_sat == "Dissatisfied" ~ 2,
            qol_sat == "Neither satisfied nor dissatisfied" ~ 3,
            qol_sat == "Satisfied" ~ 4,
            qol_sat == "Very satisfied" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q3: Pain (reverse-oriented)
        qol_pain_number = case_when(
            qol_pain == "Not at all" ~ 5,
            qol_pain == "A little" ~ 4,
            qol_pain == "A moderate amount" ~ 3,
            qol_pain == "Very much" ~ 2,
            qol_pain == "An extreme amount" ~ 1,
            TRUE ~ NA_real_
        ),
        
        # Q4: Need for medical treatment (reverse-oriented)
        qol_medtreat_number = case_when(
            qol_medtreat == "Not at all" ~ 5,
            qol_medtreat == "A little" ~ 4,
            qol_medtreat == "A moderate amount" ~ 3,
            qol_medtreat == "Very much" ~ 2,
            qol_medtreat == "An extreme amount" ~ 1,
            TRUE ~ NA_real_
        ),
        
        # Q5: Enjoyment of life
        qol_enjoy_number = case_when(
            qol_enjoy == "Not at all" ~ 1,
            qol_enjoy == "A little" ~ 2,
            qol_enjoy == "A moderate amount" ~ 3,
            qol_enjoy == "Very much" ~ 4,
            qol_enjoy == "An extreme amount" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q6: Meaningfulness of life
        qol_mean_number = case_when(
            qol_mean == "Not at all" ~ 1,
            qol_mean == "A little" ~ 2,
            qol_mean == "A moderate amount" ~ 3,
            qol_mean == "Very much" ~ 4,
            qol_mean == "An extreme amount" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q7: Concentration
        qol_conc_number = case_when(
            qol_conc == "Not at all" ~ 1,
            qol_conc == "A little" ~ 2,
            qol_conc == "A moderate amount" ~ 3,
            qol_conc == "Very much" ~ 4,
            qol_conc == "Extremely" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q8: Feeling safe
        qol_safe_number = case_when(
            qol_safe == "Not at all" ~ 1,
            qol_safe == "A little" ~ 2,
            qol_safe == "A moderate amount" ~ 3,
            qol_safe == "Very much" ~ 4,
            qol_safe == "Extremely" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q9: Physical environment
        qol_env_number = case_when(
            qol_env == "Not at all" ~ 1,
            qol_env == "A little" ~ 2,
            qol_env == "A moderate amount" ~ 3,
            qol_env == "Very much" ~ 4,
            qol_env == "Extremely" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q10: Energy for everyday life
        qol_energy_number = case_when(
            qol_energy == "Not at all" ~ 1,
            qol_energy == "A little" ~ 2,
            qol_energy == "Moderately" ~ 3,
            qol_energy == "Mostly" ~ 4,
            qol_energy == "Completely" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q11: Acceptance of bodily appearance
        qol_bod_number = case_when(
            qol_bod == "Not at all" ~ 1,
            qol_bod == "A little" ~ 2,
            qol_bod == "Moderately" ~ 3,
            qol_bod == "Mostly" ~ 4,
            qol_bod == "Completely" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q12: Financial resources
        qol_money_number = case_when(
            qol_money == "Not at all" ~ 1,
            qol_money == "A little" ~ 2,
            qol_money == "Moderately" ~ 3,
            qol_money == "Mostly" ~ 4,
            qol_money == "Completely" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q13: Availability of information
        qol_info_number = case_when(
            qol_info == "Not at all" ~ 1,
            qol_info == "A little" ~ 2,
            qol_info == "Moderately" ~ 3,
            qol_info == "Mostly" ~ 4,
            qol_info == "Completely" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q14: Opportunity for leisure activities
        qol_leis_number = case_when(
            qol_leis == "Not at all" ~ 1,
            qol_leis == "A little" ~ 2,
            qol_leis == "Moderately" ~ 3,
            qol_leis == "Mostly" ~ 4,
            qol_leis == "Completely" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q15: Ability to get around
        qol_get_number = case_when(
            qol_get == "Very poor" ~ 1,
            qol_get == "Poor" ~ 2,
            qol_get == "Neither poor nor good" ~ 3,
            qol_get == "Good" ~ 4,
            qol_get == "Very good" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q16: Satisfaction with sleep
        qol_sleep_number = case_when(
            qol_sleep == "Very dissatisfied" ~ 1,
            qol_sleep == "Dissatisfied" ~ 2,
            qol_sleep == "Neither satisfied nor dissatisfied" ~ 3,
            qol_sleep == "Satisfied" ~ 4,
            qol_sleep == "Very satisfied" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q17: Satisfaction with daily living activities
        qol_perf_number = case_when(
            qol_perf == "Very dissatisfied" ~ 1,
            qol_perf == "Dissatisfied" ~ 2,
            qol_perf == "Neither satisfied nor dissatisfied" ~ 3,
            qol_perf == "Satisfied" ~ 4,
            qol_perf == "Very satisfied" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q18: Satisfaction with capacity for work
        qol_cap_number = case_when(
            qol_cap == "Very dissatisfied" ~ 1,
            qol_cap == "Dissatisfied" ~ 2,
            qol_cap == "Neither satisfied nor dissatisfied" ~ 3,
            qol_cap == "Satisfied" ~ 4,
            qol_cap == "Very satisfied" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q19: Satisfaction with self
        qol_self_number = case_when(
            qol_self == "Very dissatisfied" ~ 1,
            qol_self == "Dissatisfied" ~ 2,
            qol_self == "Neither satisfied nor dissatisfied" ~ 3,
            qol_self == "Satisfied" ~ 4,
            qol_self == "Very satisfied" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q20: Satisfaction with personal relationships
        qol_rel_number = case_when(
            qol_rel == "Very dissatisfied" ~ 1,
            qol_rel == "Dissatisfied" ~ 2,
            qol_rel == "Neither satisfied nor dissatisfied" ~ 3,
            qol_rel == "Satisfied" ~ 4,
            qol_rel == "Very satisfied" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q21: Satisfaction with sex life
        qol_sex_number = case_when(
            qol_sex == "Very dissatisfied" ~ 1,
            qol_sex == "Dissatisfied" ~ 2,
            qol_sex == "Neither satisfied nor dissatisfied" ~ 3,
            qol_sex == "Satisfied" ~ 4,
            qol_sex == "Very satisfied" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q22: Satisfaction with support from friends
        qol_sup_number = case_when(
            qol_sup == "Very dissatisfied" ~ 1,
            qol_sup == "Dissatisfied" ~ 2,
            qol_sup == "Neither satisfied nor dissatisfied" ~ 3,
            qol_sup == "Satisfied" ~ 4,
            qol_sup == "Very satisfied" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q23: Satisfaction with living conditions
        qol_con_number = case_when(
            qol_con == "Very dissatisfied" ~ 1,
            qol_con == "Dissatisfied" ~ 2,
            qol_con == "Neither satisfied nor dissatisfied" ~ 3,
            qol_con == "Satisfied" ~ 4,
            qol_con == "Very satisfied" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q24: Satisfaction with access to health services
        qol_serv_number = case_when(
            qol_serv == "Very dissatisfied" ~ 1,
            qol_serv == "Dissatisfied" ~ 2,
            qol_serv == "Neither satisfied nor dissatisfied" ~ 3,
            qol_serv == "Satisfied" ~ 4,
            qol_serv == "Very satisfied" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q25: Satisfaction with transport
        qol_trans_number = case_when(
            qol_trans == "Very dissatisfied" ~ 1,
            qol_trans == "Dissatisfied" ~ 2,
            qol_trans == "Neither satisfied nor dissatisfied" ~ 3,
            qol_trans == "Satisfied" ~ 4,
            qol_trans == "Very satisfied" ~ 5,
            TRUE ~ NA_real_
        ),
        
        # Q26: Frequency of negative feelings (reverse-oriented)
        qol_blue_number = case_when(
            qol_blue == "Never" ~ 5,
            qol_blue == "Seldom" ~ 4,
            qol_blue == "Quite often" ~ 3,
            qol_blue == "Very often" ~ 2,
            qol_blue == "Always" ~ 1,
            TRUE ~ NA_real_
        )
    )


#-------------------------------------------------------------------------------
# 4. ITEM-LEVEL QUALITY CONTROL
#-------------------------------------------------------------------------------



# Check numeric coding for each item.
whoqol_df %>%
    summarise(
        across(
            ends_with("_number"),
            list(
                n = ~ sum(!is.na(.)),
                missing = ~ sum(is.na(.)),
                invalid = ~ sum(!is.na(.) & !(. %in% 1:5))
            )
        )
    )

# Review the response-to-score mapping item by item.
whoqol_df %>% count(qol_rate, qol_rate_number)
whoqol_df %>% count(qol_sat, qol_sat_number)
whoqol_df %>% count(qol_pain, qol_pain_number)
whoqol_df %>% count(qol_medtreat, qol_medtreat_number)
whoqol_df %>% count(qol_enjoy, qol_enjoy_number)
whoqol_df %>% count(qol_mean, qol_mean_number)
whoqol_df %>% count(qol_conc, qol_conc_number)
whoqol_df %>% count(qol_safe, qol_safe_number)
whoqol_df %>% count(qol_env, qol_env_number)
whoqol_df %>% count(qol_energy, qol_energy_number)
whoqol_df %>% count(qol_bod, qol_bod_number)
whoqol_df %>% count(qol_money, qol_money_number)
whoqol_df %>% count(qol_info, qol_info_number)
whoqol_df %>% count(qol_leis, qol_leis_number)
whoqol_df %>% count(qol_get, qol_get_number)
whoqol_df %>% count(qol_sleep, qol_sleep_number)
whoqol_df %>% count(qol_perf, qol_perf_number)
whoqol_df %>% count(qol_cap, qol_cap_number)
whoqol_df %>% count(qol_self, qol_self_number)
whoqol_df %>% count(qol_rel, qol_rel_number)
whoqol_df %>% count(qol_sex, qol_sex_number)
whoqol_df %>% count(qol_sup, qol_sup_number)
whoqol_df %>% count(qol_con, qol_con_number)
whoqol_df %>% count(qol_serv, qol_serv_number)
whoqol_df %>% count(qol_trans, qol_trans_number)
whoqol_df %>% count(qol_blue, qol_blue_number)


#-------------------------------------------------------------------------------
# 5. DEFINE DOMAIN ITEM VECTORS
#-------------------------------------------------------------------------------

# Physical health domain: 7 items.
physical_items <- c(
    "qol_pain_number",
    "qol_medtreat_number",
    "qol_energy_number",
    "qol_get_number",
    "qol_sleep_number",
    "qol_perf_number",
    "qol_cap_number"
)

# Psychological domain: 6 items.
psych_items <- c(
    "qol_enjoy_number",
    "qol_mean_number",
    "qol_conc_number",
    "qol_bod_number",
    "qol_self_number",
    "qol_blue_number"
)

# Social relationships domain: 3 items.
social_items <- c(
    "qol_rel_number",
    "qol_sex_number",
    "qol_sup_number"
)

# Environment domain: 8 items.
env_items <- c(
    "qol_safe_number",
    "qol_env_number",
    "qol_money_number",
    "qol_info_number",
    "qol_leis_number",
    "qol_con_number",
    "qol_serv_number",
    "qol_trans_number"
)


#-------------------------------------------------------------------------------
# 6. ASSESS ITEM COMPLETENESS
#-------------------------------------------------------------------------------

# Count missing responses across all 26 WHOQOL-BREF items.
whoqol_df <- whoqol_df %>%
    mutate(
        qol_items_missing = rowSums(
            is.na(pick(all_of(qol_items)))
        )
    )

# WHOQOL-BREF guidance: discard an assessment from domain scoring when
# more than 20% of the 26 items are missing (6 or more missing items).
whoqol_df <- whoqol_df %>%
    mutate(
        qol_assessment_valid = qol_items_missing <= 5
    )

# Summarise completeness by visit.
qol_completeness_qc <- whoqol_df %>%
    group_by(visit_type) %>%
    summarise(
        participants = n(),
        mean_missing_items = round(mean(qol_items_missing), 2),
        assessments_valid = sum(qol_assessment_valid, na.rm = TRUE),
        assessments_excluded = sum(!qol_assessment_valid, na.rm = TRUE),
        .groups = "drop"
    )

qol_completeness_qc


#-------------------------------------------------------------------------------
# 7. CALCULATE DOMAIN RAW SCORES
#-------------------------------------------------------------------------------

# Domain scoring approach:
# - Physical: calculate if at least 5 of 7 items are available.
# - Psychological: calculate if at least 4 of 6 items are available.
# - Social: calculate only if all 3 items are available.
# - Environment: calculate if at least 6 of 8 items are available.
#
# For an eligible domain, missing item(s) are replaced by the participant's
# mean score across the completed items in that same domain.
#
# Domain scores are not calculated for assessments with 6 or more missing
# responses across the 26 WHOQOL-BREF items.

# Physical health domain.
whoqol_df <- whoqol_df %>%
    rowwise() %>%
    mutate(
        physical_non_missing = sum(
            !is.na(c_across(all_of(physical_items)))
        ),
        
        qol_physical = if (
            qol_assessment_valid && physical_non_missing >= 5
        ) {
            sum(
                replace(
                    c_across(all_of(physical_items)),
                    is.na(c_across(all_of(physical_items))),
                    mean(
                        c_across(all_of(physical_items)),
                        na.rm = TRUE
                    )
                )
            )
        } else {
            NA_real_
        }
    ) %>%
    ungroup()

# Psychological domain.
whoqol_df <- whoqol_df %>%
    rowwise() %>%
    mutate(
        psych_non_missing = sum(
            !is.na(c_across(all_of(psych_items)))
        ),
        
        qol_psycho = if (
            qol_assessment_valid && psych_non_missing >= 4
        ) {
            sum(
                replace(
                    c_across(all_of(psych_items)),
                    is.na(c_across(all_of(psych_items))),
                    mean(
                        c_across(all_of(psych_items)),
                        na.rm = TRUE
                    )
                )
            )
        } else {
            NA_real_
        }
    ) %>%
    ungroup()

# Social relationships domain.
whoqol_df <- whoqol_df %>%
    rowwise() %>%
    mutate(
        social_non_missing = sum(
            !is.na(c_across(all_of(social_items)))
        ),
        
        qol_social = if (
            qol_assessment_valid && social_non_missing == 3
        ) {
            sum(c_across(all_of(social_items)))
        } else {
            NA_real_
        }
    ) %>%
    ungroup()

# Environment domain.
whoqol_df <- whoqol_df %>%
    rowwise() %>%
    mutate(
        env_non_missing = sum(
            !is.na(c_across(all_of(env_items)))
        ),
        
        qol_environ = if (
            qol_assessment_valid && env_non_missing >= 6
        ) {
            sum(
                replace(
                    c_across(all_of(env_items)),
                    is.na(c_across(all_of(env_items))),
                    mean(
                        c_across(all_of(env_items)),
                        na.rm = TRUE
                    )
                )
            )
        } else {
            NA_real_
        }
    ) %>%
    ungroup()


#-------------------------------------------------------------------------------
# 8. TRANSFORM DOMAIN SCORES TO 4-20 SCALE
#-------------------------------------------------------------------------------

# The mean item score for each domain is multiplied by 4.
# Higher scores indicate better perceived quality of life.

whoqol_df <- whoqol_df %>%
    mutate(
        qol_physical_4_20 = (qol_physical / 7) * 4
    )

whoqol_df <- whoqol_df %>%
    mutate(
        qol_psycho_4_20 = (qol_psycho / 6) * 4
    )

whoqol_df <- whoqol_df %>%
    mutate(
        qol_social_4_20 = (qol_social / 3) * 4
    )

whoqol_df <- whoqol_df %>%
    mutate(
        qol_environ_4_20 = (qol_environ / 8) * 4
    )


#-------------------------------------------------------------------------------
# 9. TRANSFORM DOMAIN SCORES TO 0-100 SCALE
#-------------------------------------------------------------------------------

# Transformation formula:
# ((Domain score on 4-20 scale - 4) / 16) * 100
#
# A score of 0 represents the lowest possible quality-of-life score,
# while 100 represents the highest possible score.

whoqol_df <- whoqol_df %>%
    mutate(
        qol_physical_scaled = ((qol_physical_4_20 - 4) / 16) * 100
    )

whoqol_df <- whoqol_df %>%
    mutate(
        qol_psycho_scaled = ((qol_psycho_4_20 - 4) / 16) * 100
    )

whoqol_df <- whoqol_df %>%
    mutate(
        qol_social_scaled = ((qol_social_4_20 - 4) / 16) * 100
    )

whoqol_df <- whoqol_df %>%
    mutate(
        qol_environ_scaled = ((qol_environ_4_20 - 4) / 16) * 100
    )


#-------------------------------------------------------------------------------
# 10. SCALE THE TWO GENERAL WHOQOL-BREF ITEMS
#-------------------------------------------------------------------------------

# Q1: Overall quality of life.
# Q2: Satisfaction with health.
#
# These two items are analysed separately and are not included in the
# calculation of the four domain scores.

whoqol_df <- whoqol_df %>%
    mutate(
        qol_rate_scaled = ((qol_rate_number - 1) / 4) * 100
    )

whoqol_df <- whoqol_df %>%
    mutate(
        qol_sat_scaled = ((qol_sat_number - 1) / 4) * 100
    )


#-------------------------------------------------------------------------------
# 11. QUALITY CONTROL: DOMAIN SCORE RANGES
#-------------------------------------------------------------------------------

# Expected raw domain score ranges:
# Physical:      7-35
# Psychological: 6-30
# Social:        3-15
# Environment:   8-40

domain_score_ranges <- whoqol_df %>%
    summarise(
        physical_min = min(qol_physical, na.rm = TRUE),
        physical_max = max(qol_physical, na.rm = TRUE),
        
        psycho_min = min(qol_psycho, na.rm = TRUE),
        psycho_max = max(qol_psycho, na.rm = TRUE),
        
        social_min = min(qol_social, na.rm = TRUE),
        social_max = max(qol_social, na.rm = TRUE),
        
        environment_min = min(qol_environ, na.rm = TRUE),
        environment_max = max(qol_environ, na.rm = TRUE)
    )

domain_score_ranges


# Check that transformed domain and general-item scores are within 0-100.
scaled_score_qc <- whoqol_df %>%
    summarise(
        across(
            c(
                qol_physical_scaled,
                qol_psycho_scaled,
                qol_social_scaled,
                qol_environ_scaled,
                qol_rate_scaled,
                qol_sat_scaled
            ),
            list(
                n = ~ sum(!is.na(.)),
                mean = ~ round(mean(., na.rm = TRUE), 2),
                sd = ~ round(sd(., na.rm = TRUE), 2),
                min = ~ min(., na.rm = TRUE),
                max = ~ max(., na.rm = TRUE),
                out_of_range = ~ sum(
                    !is.na(.) & (. < 0 | . > 100)
                )
            )
        )
    )

scaled_score_qc


#-------------------------------------------------------------------------------
# 12. QUALITY CONTROL: MISSINGNESS BY ITEM AND VISIT
#-------------------------------------------------------------------------------

# Number of missing responses for each cleaned item, by visit.
qol_item_missingness <- whoqol_df %>%
    group_by(visit_type) %>%
    summarise(
        participants = n(),
        across(
            ends_with("_number"),
            ~ sum(is.na(.)),
            .names = "{.col}_missing"
        ),
        .groups = "drop"
    )


# Number of participants with valid scores for each domain, by visit.
qol_domain_completeness <- whoqol_df %>%
    group_by(visit_type) %>%
    summarise(
        participants = n(),
        physical_scored = sum(!is.na(qol_physical_scaled)),
        psychological_scored = sum(!is.na(qol_psycho_scaled)),
        social_scored = sum(!is.na(qol_social_scaled)),
        environment_scored = sum(!is.na(qol_environ_scaled)),
        overall_qol_scored = sum(!is.na(qol_rate_scaled)),
        health_satisfaction_scored = sum(!is.na(qol_sat_scaled)),
        .groups = "drop"
    )

qol_domain_completeness


#-------------------------------------------------------------------------------
# 13. QUALITY CONTROL: DUPLICATE PARTICIPANT-VISIT RECORDS
#-------------------------------------------------------------------------------

# Each participant should have no more than one WHOQOL-BREF record per visit.
duplicate_qol_records <- whoqol_df %>%
    count(clt_ptid, visit_type, name = "records") %>%
    filter(records > 1)


#-------------------------------------------------------------------------------
# 14. QUALITY CONTROL: SUMMARY OF TRANSFORMED SCORES
#-------------------------------------------------------------------------------

# Descriptive statistics for all transformed WHOQOL-BREF scores.
qol_score_summary <- whoqol_df %>%
    group_by(visit_type) %>%
    summarise(
        across(
            c(
                qol_physical_scaled,
                qol_psycho_scaled,
                qol_social_scaled,
                qol_environ_scaled,
                qol_rate_scaled,
                qol_sat_scaled
            ),
            list(
                n = ~ sum(!is.na(.)),
                mean = ~ round(mean(., na.rm = TRUE), 2),
                sd = ~ round(sd(., na.rm = TRUE), 2),
                median = ~ round(median(., na.rm = TRUE), 2),
                min = ~ min(., na.rm = TRUE),
                max = ~ max(., na.rm = TRUE)
            ),
            .names = "{.col}_{.fn}"
        ),
        .groups = "drop"
    )


#-------------------------------------------------------------------------------
# 15. CREATE FINAL WHOQOL-BREF ANALYSIS DATASET
#-------------------------------------------------------------------------------

# Retain participant identifiers, visit information, form completion status,
# cleaned numeric item scores, domain scores and transformed scores.

whoqol_clean_df <- whoqol_df %>%
    select(
        clt_ptid,
        clt_study_site,
        clt_date,
        visit_type,
        
        # Cleaned general items
        qol_rate_number,
        qol_sat_number,
        
        # Cleaned physical-domain items
        all_of(physical_items),
        
        # Cleaned psychological-domain items
        all_of(psych_items),
        
        # Cleaned social-domain items
        all_of(social_items),
        
        # Cleaned environment-domain items
        all_of(env_items),
        
        # Raw domain scores
        qol_physical,
        qol_psycho,
        qol_social,
        qol_environ,
        
        # Domain scores transformed to 4-20
        qol_physical_4_20,
        qol_psycho_4_20,
        qol_social_4_20,
        qol_environ_4_20,
        
        # Domain scores transformed to 0-100
        qol_physical_scaled,
        qol_psycho_scaled,
        qol_social_scaled,
        qol_environ_scaled,
        
        # General items transformed to 0-100
        qol_rate_scaled,
        qol_sat_scaled
    )

# Inspect final dataset.
glimpse(whoqol_clean_df)

# Confirm number of records and variables.
dim(whoqol_clean_df)

# Check participant and visit records.
whoqol_clean_df %>%
    count(visit_type)

# Confirm missingness in final scores.
whoqol_clean_df %>%
    summarise(
        across(
            c(
                qol_physical_scaled,
                qol_psycho_scaled,
                qol_social_scaled,
                qol_environ_scaled,
                qol_rate_scaled,
                qol_sat_scaled
            ),
            ~ sum(is.na(.))
        )
    )

# 


