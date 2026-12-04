# Author: Selene Banuelos
# Date: 11/19/2026
# Description: Create analysis ready dataset for lead x asthma analysis

# setup 
library(dplyr)
library(janitor)

# import data ------------------------------------------------------------------
# # blood lead level data
edxrf <- read.csv('data-processed/PEARLS-blood-edxrf.csv')

# PEARLS survey data
survey <- read.csv('data-raw/pearls_dataset_2025-09-25.csv')

# list of asthma-related variable names
asthma_vars <- read.csv('datasets/asthma-vars.csv', col.names ='vars')

# distance to major road
road <- read.csv('data-raw/majorroad-2017-PEARLS.csv')

# proportion of structures built before 1980 at block group level
structures <- read.csv('data-raw/structure-age-2017-PEARLS.csv')

# clean blood lead data --------------------------------------------------------
# clean up blood lead data
lead <- edxrf %>%
    # filter for lead data and concentrations
    filter(element == 'Pb' & measure == 'C') %>%
    # keep rows of samples that were measured more than once
    group_by(specimenid) %>%
    # take average of duplicate measures, typical of other ICP-MS measures
    # convert units from ug/L to ug/dL
    mutate(avg_value_ugdL = mean(value) * 1/10,
           # evaluate if averaged values are above LOD for lead (1.414 ug/dL)
           avg_lod = ifelse(avg_value_ugdL >= 1.414, 1, 0),
           # evaluate if averaged values are above CDC 2021 threshold (3.5 ug/dL)
           above_3.5 = ifelse(avg_value_ugdL >= 3.5, 1, 0)
           ) %>%
    ungroup() %>%
    select(pearls_id, avg_value_ugdL, avg_lod, above_3.5) %>%
    # remove duplicate rows
    distinct()

# create current asthma indicator ----------------------------------------------
# create vector of variable names that correspond to ISAAC questions about
# asthma-related symptoms in the past 12 months
sym_vars <- c('wheezing_past_12_months',
              'wheezing_attacks',
              'wheezing_and_sleep',
              'severe_wheezing',
              'exercise_wheezing',
              'night_dry_cough')

# caregiver reported asthma-related medications child is currently using
med_vars <- c('saba', 'sama', 'ics', 'montelukast', 'ics_laba')

# get asthma-related data from PEARLS survey
asthma <- select(survey, pearls_id, specimen, visitnum, asthma_vars$vars) %>%
    # include only baseline measures
    #filter(visitnum == 1) %>%
    # # include baseline and follow-up
    # filter(visitnum==1 | visitnum==4) %>%
    # remove variables with no data across participants
    #remove_empty('cols') %>%
    # indicate if child has complete ISAAC questionnaire
    mutate(#complete_isaac = complete.cases(across(-c(pearls_id, visitnum))),
           # indicate if child has experienced asthma symptoms in past 12 months
           curr_asthma_sym = case_when(if_all(all_of(sym_vars), is.na) ~ NA,
                                       if_any(all_of(sym_vars), ~ .x == 1) ~ 1,
                                       .default = 0),
           # indicate if caretaker reported child asthma-related med use
           curr_asthma_med = case_when(if_all(all_of(med_vars), is.na) ~ NA,
                                       if_any(all_of(med_vars), ~ .x == 1) ~ 1,
                                       .default = 0),
           # indicate if child currently has asthma (requires asthma diagnosis)
           curr_asthma = case_when(asthma_ever == 1 & curr_asthma_sym == 1 ~ 1,
                                   asthma_ever == 1 & curr_asthma_med == 1 ~ 1,
                                   asthma_ever == 0 ~ 0, 
                                   is.na(asthma_ever) ~ NA)) %>%
    # keep only baseline current asthma indicator
    filter(visitnum == 1) %>%
    # keep only current asthma variable for downstream merging
    select(pearls_id, curr_asthma_sym, curr_asthma_med, curr_asthma)


# clean covariate data ---------------------------------------------------------
# child age data collected at visit 1 (all 555 participants have age data at T1)
age <- survey %>%
    select(pearls_id, 
           visitnum, 
           child_age_years_exam) %>%
    filter(visitnum == 1) %>%
    select(-visitnum)

# household income data collected at visit 2
income <- survey %>%
    filter(visitnum == 2) %>%
    select(pearls_id, income_FPL_100, income_tert)

# unhealthy living environment (exposure to mold, rodents, cockroach, etc...)s
unhealthy_env <- survey %>%
    # collected at visits 1, 3, 4
    filter(visitnum == 1) %>%
    select(pearls_id, issued_experienced_last_12___6)

# also double check allergies to dustmite, cockroach, rodent, cat, dog, mold
allergies <- survey %>%
    select(pearls_id, 
           visitnum, 
           allergy_testing_results,
           dustmite,
           cockroach,
           rodent,
           cat,
           dog,
           mold) %>%
    filter(allergy_testing_results == 1)
# only 12 people have allergy test results, don't use

# merge all data ---------------------------------------------------------------
final_data <- full_join(structures, road, by = 'pearls_id') %>%
    full_join(., asthma, by = 'pearls_id') %>%
    full_join(., age, by = 'pearls_id') %>%
    full_join(., income, by = 'pearls_id') %>%
    full_join(., unhealthy_env, by = 'pearls_id') %>%
    full_join(., lead, by = 'pearls_id')

# output -----------------------------------------------------------------------
write.csv(final_data,
          'data-processed/lead-asthma-analysisready.csv',
          row.names = FALSE)