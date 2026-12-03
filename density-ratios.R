# Author: Selene Banuelos
# Date: 12/1/2026
# Description: Estimate density ratios under various interventions
# Note: following instructions and adapting code from:
# https://www.beyondtheate.com/03_info_estimators.html

# setup
library(dplyr)
library(SuperLearner)
options(scipen = 999)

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
d <- function(a, b){
    
    # define a simple intervention for now: 
    # y = x*0.9 if x > 0, 0 else
    ifelse(a > 0, a*b, 0)
    
}

# duplicate the data
shifted <- data_complete

# in the duplicated data, modify treatment according to intervention, d
shifted[['lead_mod']] <- d(shifted[['lead_mod']], 0.5)

# set the values of lambda? (guide says delta) in the original and modified data
data_complete$lambda <- 0
shifted$lambda <- 1

# stack the original and modified data
density_ratio_data <- rbind(data_complete, shifted)

# regress lambda_t on A_t, H_t (I think here, we only have t=1)
density_ratio_model <- glm(lambda ~ lead_mod + child_age_years_exam + income_FPL_100 + distance_majorroad_m + issued_experienced_last_12___6,
                           data = density_ratio_data,
                           family = binomial)

# calculate estimated odds
prob_lambda_1 <- predict(density_ratio_model, data_complete, type = 'response')
density_ratio <- prob_lambda_1 / (1 - prob_lambda_1)
summary(density_ratio)
# looking for the largest shift that yields estimated density ratio < 10