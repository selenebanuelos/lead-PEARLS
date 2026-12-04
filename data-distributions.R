# Author: Selene Banuelos
# Date: 10/5/2026
# Description: Check distributions of blood lead level, CalEnviroScreen lead
# risk from housing index, and asthma data in PEARLS

# setup
library(dplyr)
# library(tidyr)
# library(janitor)
library(ggplot2)
library(gtsummary)

# import data ------------------------------------------------------------------
# # blood lead level data
# lead <- read.csv('data-processed/lead-threshold.csv')
# 

# lead-asthma analysis dataset
lead_asthma <- read.csv('data-processed/lead-asthma-analysisready.csv')

# CalEnviroScreen 4.0 lead risk from housing index
calenvscn_4 <- read.csv('data-raw/calenviro4-2017-PEARLS.csv')
# 
# # PEARLS survey data
# survey <- read.csv('data-raw/pearls_dataset_2025-09-25.csv')
# 
# # list of asthma-related variable names
# asthma_vars <- read.csv('datasets/asthma-vars.csv', col.names ='vars')
# 
# # distance to major road
# road <- read.csv('data-raw/majorroad-2017-PEARLS.csv')

# ignore code chunk below for now ----------------------------------------------
# data wrangling ---------------------------------------------------------------
# remove duplicate measures of some samples from blood lead data (visitnum == 2)
no_duplicate_lead <- lead %>%
    # keep rows of samples that were measured more than once
    group_by(specimenid) %>%
    # for now, only keep 1st measure. will figure out how to handle these later
    filter(row_number()==1) %>%
    ungroup() %>%
    select(pearls_id, pb_ugdL, cdc_3.5)

# get lead risk data from CalEnviroScreen 4.0
lead_risk <- calenvscn_4 %>%
    select(pearls_id, 
           city_sub, 
           California.County, 
           Approximate.Location, 
           Lead, 
           Lead.Pctl)

# create long format data for density plots of lead data
# long <- lead_risk %>%
#     # remove BLL outliers to visualize data better
#     filter(pb_ugdL < 10) %>%
#     select(pearls_id, Lead, Lead.Pctl, pb_ugdL) %>%
#     pivot_longer(cols = !pearls_id,
#                  names_to = 'var',
#                  values_to = 'value')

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
    remove_empty('cols') %>%
    # indicate if child has complete ISAAC questionnaire
    mutate(complete_isaac = complete.cases(across(-c(pearls_id, visitnum))),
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
    # keep only current asthma variable for downstream merging
    select(pearls_id, visitnum, curr_asthma)

# vector of hypothesized confounders
confounders <- c('child_age_years_exam',
                 'child_gender', # actually child sex, can check biospecimen data
                 'income_FPL_100',
                 #'income_tert', # not sure about range of tertiles
                 #'total_combined_income' #12 groups is too many
                 #'caregiver_edu', # 6 groups is too many
                 #'caregiver_edu_binary', # not enough info
                 #'caregiver_edu_4groups' # don't think I really need education
                 )

# caregiver education data collected at visit 1
conf_T1 <- survey %>%
    filter(visitnum == 1) %>%
    select(pearls_id, visitnum, all_of(confounders)) %>%
    # remove any variables that had no data collected at visit 1
    remove_empty('cols') %>%
    # will use age at visit 2 since that is when blood was collected
    select(-c(child_age_years_exam, visitnum))

# household income data collected at visit 2
conf_T2 <- survey %>%
    filter(visitnum == 2) %>%
    select(pearls_id, specimen, visitnum, all_of(confounders)) %>%
    # remove any variables that had no data collected at visit 2
    remove_empty('cols')

conf_df <- full_join(conf_T1, conf_T2, by = c('pearls_id', 'child_gender')) %>%
    # drop visit number since will be using only baseline covariates for analysis
    select(-c(visitnum, specimen))

# merge everything 
baseline <- asthma %>%
    filter(visitnum == 1) %>%
    full_join(., no_duplicate_lead, by = 'pearls_id') %>%
    full_join(., conf_df, by = 'pearls_id') %>%
    full_join(., road, by = 'pearls_id') %>%
    # remove anyone missing exposure (lead)
    filter(!is.na(pb_ugdL))
    
t4 <- asthma %>%
    filter(visitnum == 4) %>%
    filter(!is.na(curr_asthma)) %>%
    left_join(., no_duplicate_lead, by = 'pearls_id') %>%
    left_join(., conf_df, by = 'pearls_id') %>%
    left_join(., road, by = 'pearls_id') %>%
    # remove anyone missing exposure (lead)
    filter(!is.na(pb_ugdL))

baseline_t4 <- rbind(baseline, t4)

# can probably remove chunk above ----------------------------------------------
# start with code below --------------------------------------------------------


# density plots ----------------------------------------------------------------
long %>%
    ggplot(aes(x = value)) +
    geom_histogram() +
    facet_wrap(~var, scales = 'free')

# table ------------------------------------------------------------------------
# data availability, stratified by time of asthma measure
# only showing participants with BLL data
# baseline_t4 %>%
#     tbl_summary(by = visitnum,
#                 include = c(
#                     child_age_years_exam,
#                     income_FPL_100,
#                     distance_majorroad_m,
#                     pb_ugdL, 
#                     cdc_3.5, 
#                     curr_asthma),
#                 # add labels to table
#                 label = list(
#                     child_age_years_exam = 'Child age',
#                     income_FPL_100 = 'Household income below poverty threshold',
#                     distance_majorroad_m = 'Distance to major road (m)',
#                     pb_ugdL = 'Blood lead concentration (ug/dL)',
#                     cdc_3.5 = 'Blood lead above CDC threshold',
#                     curr_asthma = 'Current asthma'
#                 ),
#         statistic = list(
#             all_continuous() ~ '{mean} ({min}, {max})'
#         ),
#         missing_text='Missing'
#     ) %>%
#     modify_header(stat_1 ~ "**Using baseline asthma** <br> N = {n}",
#                   stat_2 ~ "**Using follow-up asthma** <br> N = {n}") %>%
#     modify_caption('**Baseline characteristics by time of asthma status evaluation**')

# table 1
lead_asthma %>%
    tbl_summary(include = c(
        child_age_years_exam, 
        income_FPL_100,
        income_tert,
        distance_majorroad_m,
        issued_experienced_last_12___6,
        avg_value_ugdL,
        above_3.5,
        curr_asthma),
        # add labels to table
        label = list(child_age_years_exam = 'Child age',
                     income_FPL_100 = 'Household income below poverty threshold',
                     income_tert = 'Household income (tertiles)',
                     distance_majorroad_m = 'Distance to closest major road',
                     issued_experienced_last_12___6 = 'Mold, insects, rats or mice, or excess trash in living environment',
                     avg_value_ugdL = 'Blood lead concentration (ug/dL)',
                     above_3.5 = 'Blood lead above 3.5 ug/dL threshold',
                     curr_asthma = 'Current asthma'
        ),
        statistic = list(
            all_continuous() ~ '{mean} ({min}, {max})'
            ), 
        missing_text = 'Missing'
    )

# table 1 only among those with BLL data
lead_asthma %>%
    filter(!is.na(above_3.5)) %>%
    tbl_summary(by = above_3.5, 
                include = c(
        child_age_years_exam, 
        income_FPL_100,
        income_tert,
        distance_majorroad_m,
        issued_experienced_last_12___6,
        avg_value_ugdL,
        curr_asthma),
        # add labels to table
        label = list(child_age_years_exam = 'Child age',
                     income_FPL_100 = 'Household income below poverty threshold',
                     income_tert = 'Household income (tertiles)',
                     distance_majorroad_m = 'Distance to closest major road',
                     issued_experienced_last_12___6 = 'Mold, insects, rats or mice, or excess trash in living environment',
                     avg_value_ugdL = 'Blood lead concentration (ug/dL)',
                     curr_asthma = 'Current asthma'
        ),
        statistic = list(
            all_continuous() ~ '{mean} ({min}, {max})'
        ), 
        missing_text = 'Missing'
    )

# asthma data among those with BLL data
asthma_lead %>%
    filter(!is.na(pb_ugdL)) %>%
    tbl_summary(
        include = c(cdc_3.5, 
                    curr_asthma_sym,
                    curr_asthma_med,
                    curr_asthma,
                    asthma_ever,
                    confounders),
        statistic = list(
            all_continuous() ~ '{mean} ({min}, {max})'
        ),
        missing_text='Missing'
    )

# asthma data
asthma %>%
    tbl_summary(
        include = c(curr_asthma_sym,
                    curr_asthma_med,
                    asthma_ever,
                    curr_asthma
                    ),
        statistic = list(
            all_continuous() ~ '{mean} ({min}, {max})'
        ),
        missing_text='Missing'
    )
    
    