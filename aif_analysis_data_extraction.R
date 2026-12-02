# Header ------------------------------------------------------------------

# Author(s): Yuwei
# Date: Nov 29, 2026
# Extraction script: AIM / IAM / FIM provider dataset for analysis.
# Sources the HCW IS cleaning script (does not modify it) and builds
# one analysis dataset.
#
# Output: aif_analysis.rds / aif_analysis.csv in ipmh_filepath
#   One row per provider per wave.
#   Rows: intervention facilities (10); Pre-launch, 6-month, 12-month;
#         lay providers, facility in-charges, nurses/COs/medical officers.
#   No DOB, names or contacts.

# Setup ------------------------------------------------------------------------
source("IS variables_cleaning.R")  

## Objects used from the cleaning script:
##   hcw_is_df      REDCap HCW IS export (not modified by the cleaning script)
##   aif_clean      AIM/IAM/FIM items recoded 1 to 5; one row per HCW per visit (297)
##   aif_items      the 48 item names (package, _sc, _pm, _tp)
##   demog_master   cleaned HCW list (arm, facility, cadre, demographics)
##   event_to_wave  REDCap event label to wave (0, 6, 12)

stopifnot(exists("aif_clean"), exists("demog_master"), exists("hcw_is_df"))
stopifnot(nrow(aif_clean) == 297)   # 101 / 100 / 96

# 1. Admin fields from REDCap: one row per HCW per visit -----------------------
## part_id, event name, facility_id, pt_type and collect_time sit on the
## admin_info form; collapse to one row per HCW per visit.
admin_fields <- hcw_is_df %>%
    mutate(pt_id = as.numeric(pt_id),
           wave  = event_to_wave(redcap_event_name),
           across(c(facility_id, pt_type, collect_time),
                  ~ na_if(str_trim(as.character(.x)), ""))) %>%
    filter(!is.na(pt_id), !is.na(wave)) %>%
    group_by(pt_id, wave) %>%
    summarise(across(c(redcap_event_name, facility_id, pt_type, collect_time),
                     ~ first(na.omit(.x))),
              n_rows = n(),
              .groups = "drop")

admin_fields %>% count(n_rows)   # expect all 1

# 2. Demographics from the cleaned HCW list (no DOB) ---------------------------
demog_vars <- demog_master %>%
    select(pt_id, final_cadre, final_sex, final_age, final_education,
           final_terms, final_monthsjob)

# 3. Assemble ------------------------------------------------------------------
pkg_items  <- c(paste0("aim_", 1:4), paste0("iam_", 1:4), paste0("fim_", 1:4))
comp_items <- setdiff(aif_items, pkg_items)   # screening, PM+, telepsychiatry (12 months only)

aif_analysis <- aif_clean %>%
    left_join(admin_fields %>% select(-n_rows), by = c("pt_id", "wave")) %>%
    left_join(demog_vars, by = "pt_id") %>%
    filter(condition == "Intervention",             # arm from demog_master
           cadre_code %in% c(22, 23, 24)) %>%       # lay, in-charge, nurse/CO/MO
    mutate(
        wave_label = factor(wave, levels = c(0, 6, 12),
                            labels = c("Pre-launch", "6-month", "12-month")),
        collect_dt = parse_date_time(collect_time,
                                     orders = c("Ymd HMS", "Ymd HM", "dmY HMS", "dmY HM",
                                                "mdY HMS", "mdY HM", "Ymd"),
                                     tz = "Africa/Nairobi")
    )

# 4. Scale scores --------------------------------------------------------------
## Mean of the 4 items if at least 3 answered (CHECK: team rule).
## Component scores (_sc, _pm, _tp) are NA at Pre-launch and 6 months by design.
aif_score <- function(df, items, min_n = 3) {
    m <- as.matrix(df[, items])
    ifelse(rowSums(!is.na(m)) >= min_n, rowMeans(m, na.rm = TRUE), NA_real_)
}

for (sc in c("aim", "iam", "fim")) {
    aif_analysis[[paste0(sc, "_pkg")]] <- aif_score(aif_analysis, paste0(sc, "_", 1:4))
    for (cp in c("sc", "pm", "tp")) {
        aif_analysis[[paste0(sc, "_", cp)]] <-
            aif_score(aif_analysis, paste0(sc, "_", cp, "_", 1:4))
    }
}

# 5. Column order --------------------------------------------------------------
aif_analysis <- aif_analysis %>%
    select(part_id, pt_id, redcap_event_name, wave, wave_label,
           facility_id, facility_code, facility_name, condition,
           pt_type, cadre_code, final_cadre,
           collect_time, collect_dt,
           all_of(pkg_items),
           aim_pkg, iam_pkg, fim_pkg,
           aim_sc, iam_sc, fim_sc, aim_pm, iam_pm, fim_pm, aim_tp, iam_tp, fim_tp,
           final_sex, final_age, final_education, final_terms, final_monthsjob,
           flag_swap_suspect,
           all_of(comp_items)) %>%
    arrange(pt_id, wave)

# 6. Checks --------------------------------------------------------------------
## Rows: expect 101 / 100 / 96
aif_analysis %>% count(wave_label)

## One row per provider per wave: expect 0 rows
aif_analysis %>% count(pt_id, wave) %>% filter(n > 1)

## Provider types per wave
aif_analysis %>% count(wave_label, pt_type)

## Facilities: expect 10
n_distinct(aif_analysis$facility_code)

## REDCap admin fields linked: expect 0
sum(is.na(aif_analysis$redcap_event_name))

## pt_type agrees with cadre from the ID: expect 0 rows
aif_analysis %>%
    filter(as.integer(str_extract(pt_type, "\\d+")) != cadre_code) %>%
    select(pt_id, wave_label, pt_type, cadre_code)

## REDCap facility agrees with facility from the ID: expect 0 rows
aif_analysis %>%
    filter(as.integer(str_extract(facility_id, "^\\d+")) != facility_code) %>%
    select(pt_id, wave_label, facility_id, facility_code, flag_swap_suspect)

## Survey date-time: missing or not parsed, by wave
aif_analysis %>%
    group_by(wave_label) %>%
    summarise(n            = n(),
              time_missing = sum(is.na(collect_time)),
              not_parsed   = sum(!is.na(collect_time) & is.na(collect_dt)),
              first_date   = min(as_date(collect_dt), na.rm = TRUE),
              last_date    = max(as_date(collect_dt), na.rm = TRUE),
              .groups = "drop")

## Examples of unparsed times (if any)
aif_analysis %>%
    filter(!is.na(collect_time), is.na(collect_dt)) %>%
    distinct(collect_time) %>%
    head(10)

## Missing package items and scores, by wave
aif_analysis %>%
    group_by(wave_label) %>%
    summarise(across(c(all_of(pkg_items), aim_pkg, iam_pkg, fim_pkg),
                     ~ sum(is.na(.x))),
              .groups = "drop") %>%
    pivot_longer(-wave_label, names_to = "variable", values_to = "n_missing") %>%
    filter(n_missing > 0)

## No DOB or personal fields: expect TRUE
!any(str_detect(names(aif_analysis), "dob|signature|phone|contact|initial"))

# 7. Save ----------------------------------------------------------------------
saveRDS(aif_analysis, file.path("~/Desktop", "aif_analysis.rds"))  
