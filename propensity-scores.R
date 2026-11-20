# Author: Selene Banuelos
# Date: 11/20/2026
# Description: Calculate propensity scores and check distributions

# setup
library(dplyr)

# import data ------------------------------------------------------------------
data <- read.csv('data-processed/lead-asthma-analysisready.csv')

# data wrangling ---------------------------------------------------------------
# change negative lead values to 0 and those below LOD as 1/2 LOD
lead_mod <- data %>%
    mutate(lead_mod <- case_when())