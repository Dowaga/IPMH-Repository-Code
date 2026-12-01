# Header -----------------------------------------------------------------------

# Author(s): Dowaga
# Date: December 04, 2026
# This is a script to prepare a cleaned Generalized Anxiety Disorder 7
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
# 3. Select varibales for the GAD 7----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
gad7_df  <- ppw_rct_df %>% 
    select(clt_ptid, clt_study_site, clt_date, visit_type,
           starts_with("gad7_"), generalized_anxiety_disorder_7_complete) %>% 
    rename(
        gad7_crf_completed = generalized_anxiety_disorder_7_complete
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 3. Recode GAD_7 items to numeric (0-3)----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Select the nine GAD_7 questionnaire items
gad_items <- names(gad7_df)[5:11]

gad7_lookup <- c(
    "not at all" = 0,
    "several days" = 1,
    "over half the days" = 2,
    "nearly every day" = 3
)

gad7_df <- gad7_df %>%
    mutate(
        across(
            all_of(gad_items),
            ~ {
                x <- trimws(tolower(as.character(.x)))
                numeric_value <- suppressWarnings(as.numeric(x))
                
                case_when(
                    !is.na(numeric_value) & numeric_value %in% 0:3 ~
                        numeric_value,
                    !is.na(x) ~
                        as.numeric(unname(gad7_lookup[x])),
                    TRUE ~ NA_real_
                )
            }
        )
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 4. Calculate overall GAD_7 score per participant per visit----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

gad7_scored <- gad7_df %>%
    filter(!is.na(clt_ptid)) %>% 
    mutate(
        # Number of answered GAD_7 items
        gad7_n_answered = rowSums(
            !is.na(pick(all_of(gad_items)))
        ),
        
        # Number of missing GAD_7 items
        gad7_n_missing = length(gad_items) - gad7_n_answered,
        
        # Overall score: calculated only when all 9 items are answered
        gad7_total = if_else(
            gad7_n_answered == 7,
            rowSums(pick(all_of(gad_items)), na.rm = TRUE),
            NA_real_
        )
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        gad7_total,
        gad7_n_answered,
        gad7_n_missing
    )


# Set visit order
gad7_scored <- gad7_scored %>%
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

# Review scores by visit

# Set visit order
gad7_scored <- gad7_scored %>%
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

gad7_scored %>%
    group_by(visit_type) %>%
    summarise(
        participants = n(),
        complete_scores = sum(!is.na(gad7_total)),
        incomplete_scores = sum(is.na(gad7_total)),
        mean_score = round(mean(gad7_total, na.rm = TRUE), 2),
        median_score = median(gad7_total, na.rm = TRUE),
        .groups = "drop"
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 5. Check duplicate participant records per visit----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

gad7_duplicates <- gad7_scored %>%
    count(clt_ptid, visit_type) %>%
    filter(n > 1)

gad7_duplicates

# Resolve any duplicate participant-visit records before reshaping.


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 6. Reshape to wide format: one row per participant----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

gad7_wide <- gad7_scored %>%
    select(
        clt_ptid,
        clt_study_site,
        visit_type,
        gad7_total
    ) %>%
    pivot_wider(
        names_from = visit_type,
        values_from = gad7_total,
        names_prefix = "gad7_"
    ) %>%
    select(
        clt_ptid,
        clt_study_site,
        any_of(c(
            "gad7_Enrollment",
            "gad7_6 Weeks",
            "gad7_14 Weeks",
            "gad7_6 Months"
        ))
    )


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# 7. Calculate differences between visits----
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

gad7_clean_df <- gad7_wide %>%
    mutate(
        # Enrollment compared with 6 Weeks
        diff_enrollment_6w =
            gad7_Enrollment- `gad7_6 Weeks` ,
        
        # Enrollment compared with 14 Weeks
        diff_enrollment_14w =
            gad7_Enrollment - `gad7_14 Weeks`,
        
        # 6 Weeks compared with 6 Months
        diff_enrollment_6m =
            `gad7_Enrollment` - `gad7_6 Months`,
        
        #  6 Weeks compared with 14 Weeks
        diff_6w_14w =
            `gad7_6 Weeks` - `gad7_14 Weeks`,
        
        # 6 Weeks compared with 6 Months
        diff_6w_6m =
            `gad7_6 Weeks` - `gad7_6 Months`,
        
        # 14 Weeks compared with 6 Months
        diff_14w_6m =
            `gad7_14 Weeks` - `gad7_6 Months`,
        
        # Overall change from Enrollment to 6 Months
        diff_overall =
            gad7_Enrollment - `gad7_6 Months`
    )
