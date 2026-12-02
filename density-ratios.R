# Author: Selene Banuelos
# Date: 12/1/2026
# Description: Estimate density ratios under various interventions
# Note: following instructions and adapting code from:
# https://www.beyondtheate.com/03_info_estimators.html

# setup
library(dplyr)
library(SuperLearner)

# import data ------------------------------------------------------------------
data <- read.csv('data-processed/lead-asthma-analysisready.csv')

# data wrangling ---------------------------------------------------------------
# limit of detection (LOD) for lead with EDXRF in ug/dL
lod <- 1.414

# change negative lead values to 0 and those below LOD as 1/2 LOD
lead_lod <- data %>%
    mutate(lead_mod = case_when(avg_lod == 1 ~ avg_value_ugdL,
                                avg_lod == 0 & avg_value_ugdL > 0 ~ lod/2,
                                avg_value_ugdL < 0 ~ 0,
                                is.na(avg_value_ugdL) ~ NA)) 

# “SL requires that this dataset does not contain any missing values.” ([Phillips et al., 2023, p. 1280](zotero://select/library/items/F53D273R)) ([pdf](zotero://open-pdf/library/items/2WI2QMVN?page=5&annotation=SR54R968))
# complete cases
data_complete <- lead_lod %>%
    # SL requires that there is no missing data
    filter(complete.cases(above_3.5, 
                          curr_asthma,
                          child_age_years_exam,
                          income_FPL_100,
                          distance_majorroad_m,
                          issued_experienced_last_12___6))

# superlearner and helper functions --------------------------------------------
# specify library of candidate algorithms
library <- c('SL.mean',
             'SL.glm', # main terms logistic regression
             'SL.earth', # MARS (continuous covariate),
             'SL.ksvm', # support vector machines (continuous covariate),
             'SL.ranger' # random forests (continuous covariate)
             # maybe add gradient boost thing
)

# define multiplicative intervention as a function
d <- function(a){
    
    epsilon <- 
        
}