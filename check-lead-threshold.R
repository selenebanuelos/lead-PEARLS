# Author: Selene Banuelos
# Date: 9/8/2026
# Description: Identify participants with blood lead levels at or above the CDC 
# action threshold of 3.5 ug/dl

# setup
library(dplyr)
library(stringr)

# import data ------------------------------------------------------------------
# x-ray fluorescence data from dried blood spots
edxrf <- read.csv('data-processed/PEARLS-blood-edxrf.csv')

# data wrangling ---------------------------------------------------------------
# separate and clean lead concentration data 
lead <- edxrf %>%
    # keep only lead data
    filter(element == 'Pb',
           # keep only concentrations, don't need intensity data
           measure == 'C') %>%
    # convert concentrations to ug/dL (1 ug/L = 0.1 ug/dL)
    mutate(pb_ugdL = value / 10) %>%
    # remove unnecessary columns
    select(-c(element, unit, measure, value)) %>%
    # indicate if at or above CDC threshold of 3.5 ug/dL
    mutate(cdc_3.5 = ifelse(pb_ugdL>=3.5, 1, 0),
           cdc_5 = ifelse(pb_ugdL >= 5, 1, 0),
           hud_3.5 = ifelse(pb_ugdL >= 3.5, 1, 0),
           hud_5 = ifelse(pb_ugdL >= 5, 1, 0),
           hud_20 = ifelse(pb_ugdL >= 20, 1, 0)
           )

# take a look at samples run in duplicate
duplicates <- lead %>%
    # keep rows of samples that were measured more than once
    group_by(specimenid) %>%
    filter(n()>1) %>%
    # calculate difference between duplicate measures
    mutate(diff = abs(pb_ugdL - lag(pb_ugdL)),
           # check if both measures per sample >= CDC threshold
           threshold_response = length(unique(threshold))) %>%
    ungroup()

# summary of absolute difference in concentrations between duplicates
summary(duplicates$diff)

# identify participants with 1 measure below and other measure at or above threshold
diff_response <- duplicates %>% 
    filter(threshold_response>1)

# number of participants: 6
length(unique(diff_response$pearls_id))

# summary of absolute differenced in concentrations for 6 participants
summary(diff_response$diff)

# output -----------------------------------------------------------------------
write.csv(lead, 'data-processed/lead-threshold.csv', row.names = FALSE)