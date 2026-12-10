# Load necessary libraries
library(readxl)     # reading Excel files
library(tidyverse)      # data manipulation
library(labelled)   # labeling columns 
library(here) # file paths
library(haven)
library(lubridate)
library(purrr)

# Importing Birth Time Data 
delivery_date <- read_csv(here("data", "GRAPHS_datdeliv_vname.csv"))

# Load Annual Stress Data
annual_stress_raw <- read_csv(here("data", "Mother_Stress_Form.csv")) %>%
  rename(
    e3a1a_msf = e3a_1_msf, #adjust these 3 so pattern matches
    e3a1b_msf = e3b_1_msf,
    e29a_msf = e29_msf
  ) %>%
  mutate(
    year = recode(
      redcap_event_name,
      "enrollment_arm_1" = 2018,
      "month_12__year_1_arm_1" = 2019,
      "month_24__year_2_arm_1" = 2020,
      "month_36__year_3_arm_1" = 2021,
      "month_48__year_4_arm_1" = 2022,
      "month_60__year_5_arm_1" = 2023
    ))

select <- dplyr::select


# PSS CLEANING ----
annual_pss_clean <- annual_stress_raw %>% select(record_id, 
                                                 redcap_event_name, 
                                                 mstudyid_msf,
                                                 vname_msf, 
                                                 visitdate_msf,
                                                 i1_msf:i4_msf) %>%
  
  mutate(
    visitdate_msf = mdy(visitdate_msf), # format date
    
    # reverse code scores
    pss_q1 = recode(i1_msf, "1" = 0, "2" = 1, "3" = 2, "4" = 3, "5" = 4),
    pss_q2 = recode(i2_msf, "1" = 4, "2" = 3, "3" = 2, "4" = 1, "5" = 0),
    pss_q3 = recode(i3_msf, "1" = 4, "2" = 3, "3" = 2, "4" = 1, "5" = 0),
    pss_q4 = recode(i4_msf, "1" = 0, "2" = 1, "3" = 2, "4" = 3, "5" = 4),
    
    # Sum PSS score, setting to NA if >1 missing
    pss_score = if_else(
      rowSums(is.na(across(pss_q1:pss_q4))) > 0, NA_real_, 
      rowSums(across(pss_q1:pss_q4), na.rm = TRUE)),
    
    # add pss thresholds 
    pss_mod_threshold = ifelse(pss_score >= 5, 1, 0),
    pss_high_threshold = ifelse(pss_score >= 9, 1, 0)
    ) %>%
  
  # add in delivery date
  left_join(delivery_date, by = c("record_id" = "mstudyid")) 




# CRYSIS CLEANING ----
a_vars <- names(annual_stress_raw)[str_detect(names(annual_stress_raw), "^e.*a_msf$")]
b_vars <- names(annual_stress_raw)[str_detect(names(annual_stress_raw), "^e.*b_msf$")] %>%
  setdiff(c("onjob_msf", "moneyprob_msf"))

length(a_vars) == length(b_vars)

# RECODE THE A COLUMNS (event happened 1/0)
annual_crysis_recode <- annual_stress_raw %>%
  
  mutate(visitdate_msf = mdy(visitdate_msf)) %>% #reformat date

  mutate(across(all_of(a_vars),
                ~ recode(., "1" = 1, "2" = 0, .default = NA_real_),
                .names = "crysis_a_q{.col}"))


# RECODE THE B COLUMNS
make_b_recode <- function(a_var, b_var) {
  a_new <- paste0("crysis_a_q", a_var)
  b_pos <- paste0("crysis_pos_b_q", b_var)
  b_neg <- paste0("crysis_neg_b_q", b_var)
  
  tibble(
    !!b_pos := case_when(
      annual_crysis_recode[[a_new]] == 0 ~ NA_real_,
      annual_crysis_recode[[b_var]] == 1 ~ 1,
      annual_crysis_recode[[b_var]] %in% c(2, 3) ~ 0,
      TRUE ~ NA_real_
    ),
    !!b_neg := case_when(
      annual_crysis_recode[[a_new]] == 0 ~ NA_real_,
      annual_crysis_recode[[b_var]] == 2 ~ 1,
      annual_crysis_recode[[b_var]] %in% c(1, 3) ~ 0,
      TRUE ~ NA_real_
    )
  )
}


# Apply to all (a,b) pairs
b_all_recoded <- map2_dfc(a_vars, b_vars, make_b_recode)

# Add to main dataset
annual_crysis_recode <- bind_cols(annual_crysis_recode, b_all_recoded) %>% 
  select(
    record_id, 
    redcap_event_name, 
    mstudyid_msf,
    vname_msf, 
    visitdate_msf,
    starts_with("crysis_a_q"),
    starts_with("crysis_pos_b_q"),
    starts_with("crysis_neg_b_q")
  )


## Add in domain calculations ----

# event happen y/n by domain
domain_map <- list(
  fin = c("crysis_a_qe2a_msf", "crysis_a_qe3a_msf", "crysis_a_qe3a1a_msf", "crysis_a_qe4a_msf", "crysis_a_qe5a_msf", "crysis_a_qe6a_msf", "crysis_a_qe7a_msf", "crysis_a_qe8a_msf", "crysis_a_qe9a_msf", "crysis_a_qe10a_msf", "crysis_a_qe12a_msf"),
  leg = c("crysis_a_qe13a_msf", "crysis_a_qe13_2a_msf", "crysis_a_qe13_3a_msf", "crysis_a_qe13_4a_msf", "crysis_a_qe14a_msf", "crysis_a_qe15a1a_msf"),
  car = c("crysis_a_qe18a_msf", "crysis_a_qe62a_msf", "crysis_a_qe64a_msf"),
  rel = c("crysis_a_qe15a2a_msf", "crysis_a_qe15a3a_msf", "crysis_a_qe15a4a_msf", "crysis_a_qe16a2a_msf", "crysis_a_qe20a_msf", "crysis_a_qe21a1a_msf", "crysis_a_qe21a2a_msf", "crysis_a_qe21a3a_msf", "crysis_a_qe21a4a_msf", "crysis_a_qe22a_msf", "crysis_a_qe23a_msf", "crysis_a_qe24a_msf", "crysis_a_qe25a_msf"),
  homesf = c("crysis_a_qe27a_msf", "crysis_a_qe28a_msf", "crysis_a_qe29a_msf"),
  neighsf = c("crysis_a_qe30a_msf", "crysis_a_qe31a_msf", "crysis_a_qe32a_msf", "crysis_a_qe33a_msf", "crysis_a_qe34a_msf", "crysis_a_qe35a_msf", "crysis_a_qe36a_msf", "crysis_a_qe26a_msf"),
  medself = c("crysis_a_qe42a_msf", "crysis_a_qe43a2a_msf", "crysis_a_qe44a_msf"),
  medoth = c("crysis_a_qe43a1a_msf", "crysis_a_qe45a_msf", "crysis_a_qe46a_msf", "crysis_a_qe47a_msf"),
  home = c("crysis_a_qe48a_msf", "crysis_a_qe49a_msf", "crysis_a_qe50a_msf", "crysis_a_qe51a_msf", "crysis_a_qe52a_msf", "crysis_a_qe53a_msf", "crysis_a_qe11a_msf"),
  prej = c("crysis_a_qe56a_msf", "crysis_a_qe57a_msf", "crysis_a_qe58a_msf", "crysis_a_qe59a1a_msf", "crysis_a_qe59a2a_msf"),
  auth = c("crysis_a_qe63a_msf", "crysis_a_qe19a_msf", "crysis_a_qe55a_msf"),
  oth = c("crysis_a_qe17a1a_msf", "crysis_a_qe17a2a_msf", "crysis_a_qe41a1a_msf", "crysis_a_qe41a2a_msf", "crysis_a_qe16a1a_msf")
)

for (domain in names(domain_map)) {
  event_cols <- domain_map[[domain]]
  
  annual_crysis_recode <- annual_crysis_recode %>%
    mutate(
      !!paste0(domain, "_events") := rowSums(select(., all_of(event_cols)) == 1, na.rm = TRUE),
      !!paste0("experienced_", domain) := ifelse(get(paste0(domain, "_events")) > 0, 1, 0)
    )
}

# Event negative by domain ----

neg_domain_map <- lapply(domain_map, function(vars) {
  str_replace_all(vars, c(
    "^crysis_a_q" = "crysis_neg_b_q", 
    "a_msf$" = "b_msf"
  ))
})

pos_domain_map <- lapply(domain_map, function(vars) {
  str_replace_all(vars, c(
    "^crysis_a_q" = "crysis_pos_b_q", 
    "a_msf$" = "b_msf"
  ))
})



for (domain in names(neg_domain_map)) {
  neg_cols <- neg_domain_map[[domain]]
  pos_cols <- pos_domain_map[[domain]]
  
  annual_crysis_recode <- annual_crysis_recode %>%
    mutate(
      !!paste0("cri", domain, "neg") := rowSums(select(., all_of(neg_cols)) == 1, na.rm = TRUE),
      !!paste0("cri", domain, "pos") := rowSums(select(., all_of(pos_cols)) == 1, na.rm = TRUE),
      !!paste0(domain, "_nds") := ifelse(get(paste0("cri", domain, "neg")) > 0, 1, 0)
    )
}

annual_crysis_clean <- annual_crysis_recode %>%
  
  # Summing across all domain scores
  mutate(
    total_events = rowSums(select(., fin_events, leg_events, car_events, rel_events, homesf_events, neighsf_events, 
                                  medself_events, medoth_events, home_events, prej_events, auth_events, oth_events), 
                           na.rm = TRUE),
    
    total_negative_responses = rowSums(select(., crifinneg, crilegneg, cricarneg, crirelneg, crihomesfneg, crineighsfneg, 
                                              crimedselfneg, crimedothneg, crihomeneg, criprejneg, criauthneg, criothneg), 
                                       na.rm = TRUE),
    
    total_positive_responses = rowSums(select(., crifinpos, crilegpos, cricarpos, crirelpos, crihomesfpos, crineighsfpos, 
                                              crimedselfpos, crimedothpos, crihomepos, criprejpos, criauthpos, criothpos), 
                                       na.rm = TRUE),
    
    sum_nds = rowSums(select(., fin_nds, leg_nds, car_nds, rel_nds, homesf_nds, neighsf_nds, 
                             medself_nds, medoth_nds, home_nds, prej_nds, auth_nds, oth_nds), 
                      na.rm = TRUE)
  ) %>%
  
  mutate(
    # Resilience score based on total events and total negative responses
    resilience_score = ifelse(total_events > 0, 1 - (total_negative_responses / total_events), NA)
  ) %>%
  
  #recateogrize NDS to low, moderate, high
  mutate(sum_nds_category = factor(
    case_when(sum_nds <= 2 ~ "low",
              sum_nds >= 3 & sum_nds <= 5 ~ "moderate",
              sum_nds >= 6 ~ "high"),
    levels = c("low", "moderate", "high"),
    ordered = TRUE
  )) %>%
  
  # calculate positive events minus negative events 
  mutate(total_events_valence = total_positive_responses - total_negative_responses)

# pull out high level key variables 
annual_crysis_simple <- annual_crysis_clean %>%
  select(record_id, 
         redcap_event_name, 
         mstudyid_msf,
         vname_msf, 
         visitdate_msf,
         total_events,
         total_negative_responses,
         total_positive_responses,
         total_events_valence,
         sum_nds,
         sum_nds_category)



# EDINBURGH DEPRESSION SCALE ----

# List of reverse-coded question names
reverse_coded <- c("c3_msf", "c5_msf", "c6_msf", "c7_msf", "c8_msf", "c9_msf", "c10_msf")

annual_depression_clean <- annual_stress_raw %>%
  select(record_id, redcap_event_name, mstudyid_msf, vname_msf, visitdate_msf, c1_msf:c10_msf) %>%
  mutate(visitdate_msf = mdy(visitdate_msf)) %>% # format visit date
  mutate(across(
    .cols = all_of(reverse_coded), # specify reverse coded columns 
    .fns = ~ recode(., "1" = 3, "2" = 2, "3" = 1, "4" = 0),
    .names = "epds_q{.col}" # name new variable according to question number 
  )) %>%
  mutate(across(
    .cols = setdiff(names(select(., c1_msf:c10_msf)), reverse_coded), #recode all columns not specified as reverse coded
    .fns = ~ recode(., "1" = 0, "2" = 1, "3" = 2, "4" = 3),
    .names = "epds_q{.col}" # name new variable according to question number 
  )) %>%
  mutate(
    epds_score = rowSums(across(starts_with("epds_q")), na.rm = TRUE), # calc full depression score for all 
    epds_threshold = ifelse(epds_score >= 12, 1, 0) # add depression binary, with score of 12 or 13 indicating likely suffering from depression
  ) %>%
  select(-c(c1_msf:c10_msf)) # remove old column names 



# PTSD SCORES ----

annual_ptsd_clean <- annual_stress_raw %>%
 mutate(visitdate_msf = mdy(visitdate_msf), #reformat date
        
        # sum up score
        pclc_score = rowSums(across(c(b1_msf:b17_msf)), na.rm = TRUE),
        
        # add mod PTSD threshold
        pclc_mod_threshold = ifelse(pclc_score >= 30, 1, 0)) %>%
  
  select(record_id, 
         redcap_event_name, 
         mstudyid_msf,
         vname_msf, 
         visitdate_msf,
         b1_msf:b17_msf,
         pclc_score,
         pclc_mod_threshold)


# LSC-R CLEANING ----

# List of LSC-R variables and their corresponding new names
lscr_vars <- c(
  "disaster_msf", "onjob_msf", "onjob1_msf", "jail_msf", "jail2_msf", 
  "divorced_msf", "moneyprob_msf", "pyhmen_msf", "emoabuse_msf", 
  "phyneg_msf", "miscarriage_msf", "childsep_msf", "mentdef_msf", 
  "menthad_msf", "diesud_msf", "diesud1_msf", "robmug_msf", 
  "robmug1_msf", "phyattack_msf", "harassed_msf", "sexway_msf", 
  "sex_msf", "events_msf", "events1_msf"
)

# Create corresponding output names (lscr_a_q1, lscr_a_q2, etc.)
lscr_output_names <- paste0("lscr_a_q", seq_along(lscr_vars))

annual_life_stressor_clean <- annual_stress_raw %>%
  
  # Format the visit date properly
  mutate(
    visitdate_msf = mdy(visitdate_msf),
    
    # Recode each LSC-R item: 1 (Yes) becomes 1, 2 (No) becomes 0, Anything else (missing, etc.) becomes NA
    across(all_of(lscr_vars), 
           ~ recode(., "1" = 1, "2" = 0, .default = NA_real_), 
           .names = "{lscr_output_names[which(lscr_vars == .col)]}"),
    
    # Calculate the total LSC-R score by summing across all recoded questions
    lscr_a_total = rowSums(across(starts_with("lscr_a_q")), na.rm = TRUE),
    
    # Create a high-risk threshold variable: 1 if total score ≥ 5, else 0
    lscr_high_threshold = if_else(lscr_a_total >= 5, 1, 0, missing = NA_real_)
  ) %>%
  
  # Keep only the relevant columns for analysis
  select(
    record_id, 
    redcap_event_name, 
    mstudyid_msf, 
    vname_msf, 
    visitdate_msf,
    starts_with("lscr_a_q"), # all individual question recodes
    lscr_a_total,            # total score
    lscr_high_threshold      # threshold flag
  )


## CHECK OUT FINAL DATASETS ----
head(annual_pss_clean)
head(annual_crysis_clean)
head(annual_crysis_simple)
head(annual_depression_clean)
head(annual_ptsd_clean)
head(annual_life_stressor_clean)


# JOIN CLEANED DATASET TOGETHER ----
annual_stress_full_clean <- left_join(annual_pss_clean, annual_crysis_clean, by = c("record_id", "redcap_event_name", "mstudyid_msf", "vname_msf", "visitdate_msf")) %>%
  left_join(annual_depression_clean, by = c("record_id", "redcap_event_name", "mstudyid_msf", "vname_msf", "visitdate_msf")) %>%
  left_join(annual_ptsd_clean, by = c("record_id", "redcap_event_name", "mstudyid_msf", "vname_msf", "visitdate_msf")) %>% 
  left_join(annual_life_stressor_clean, by = c("record_id", "redcap_event_name", "mstudyid_msf", "vname_msf", "visitdate_msf")) 

glimpse(annual_stress_full_clean)


## SIMPLIFIED DATA WITH JUST SUMMARY INFO ----
annual_stress_simple_clean <- annual_stress_full_clean %>%
  select(record_id:visitdate_msf, 
         datdeliv:vname, 
         pss_score, pss_mod_threshold, pss_high_threshold, 
         fin_events:total_events_valence, 
         epds_score, epds_threshold, 
         pclc_score, pclc_mod_threshold, 
         lscr_a_total, lscr_high_threshold)



 