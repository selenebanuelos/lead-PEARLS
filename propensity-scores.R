# Author: Selene Banuelos
# Date: 11/20/2026
# Description: Calculate propensity scores and check distributions

# setup
library(dplyr)
library(SuperLearner)
library(gtsummary)
library(tidyr)

# import data ------------------------------------------------------------------
data <- read.csv('data-processed/lead-asthma-analysisready.csv')

# data wrangling ---------------------------------------------------------------
# limit of detection (LOD) for lead with EDXRF in ug/dL
lod <- 1.414

# change negative lead values to 0 and those below LOD as 1/2 LOD
lead_mod <- data %>%
    mutate(lead_mod = case_when(avg_lod == 1 ~ avg_value_ugdL,
                                 avg_lod == 0 & avg_value_ugdL > 0 ~ lod/2,
                                 avg_value_ugdL < 0 ~ 0,
                                 is.na(avg_value_ugdL) ~ NA)) %>%
    # SL requires that there is no missing data
    filter(complete.cases(above_3.5, 
                          curr_asthma,
                          child_age_years_exam,
                          income_FPL_100,
                          distance_majorroad_m,
                          pre_1980_prop))

# “SL requires that this dataset does not contain any missing values.” ([Phillips et al., 2023, p. 1280](zotero://select/library/items/F53D273R)) ([pdf](zotero://open-pdf/library/items/2WI2QMVN?page=5&annotation=SR54R968))

# estimate propensity scores (lab 5 Q.10-13) ------------------------------------
# specify library of candidate algorithms
library <- c('SL.mean',
             'SL.glm',
             #'main terms logistic regression',
             # interactions?
             'SL.earth', # MARS (continuous covariate),
             'SL.ksvm', # support vector machines (continuous covariate),
             'SL.ranger' # random forests (continuous covariate)
             )

# exposure
A <- lead_mod$above_3.5

# covariates
W_a <- lead_mod[, c('child_age_years_exam', 
              'income_FPL_100', 
              'distance_majorroad_m', 
              'pre_1980_prop')] 

set.seed(627)
# estimate P_0(A=1|W) with Super Learner
sl_exposure <- SuperLearner(Y = A, # predicting outcome
                            X = W_a, # given covariates
                            method = 'method.NNloglik', # mean negative log-likelihood loss
                            family = 'binomial', # binary outcome
                            SL.library = library,
                            cvControl = list(V = 20, # 20 folds (neff = 371)
                                             stratifyCV = TRUE # stratify on Y
                                             # should shuffle = TRUE?
                                             ))
# risk function: mean negative log-likelihood loss
# “When Y is binary, the prevalence of Y in each training set should match the overall prevalence.” ([Phillips et al., 2023, p. 1282](zotero://select/library/items/F53D273R)) ([pdf](zotero://open-pdf/library/items/2WI2QMVN?page=7&annotation=9HLJQZK6))

# create function to show summaries and plots to explore positivity violations
evaluate <- function(sl_fit){
    # show weights for each candidate learner
    print(sl_fit)

    # estimate propensity score for all participants
    ps_exposed <- sl_fit$SL.predict
    
    # calculate predicted probability of not being exposed
    ps_unexposed <- 1-ps_exposed
    
    # look at probabilities for evidence of practical positivity violations
    print(summary(ps_exposed))
    print(summary(ps_unexposed))

    # show exposed/unexposed distributions in one plot
    # P_0(A=1|W)
    # hist(qlogis(ps_exposed), 
    #      col = 'pink', 
    #      #xlim = c(0, 1), 
    #      main = 'Propensity score distributions',
    #      xlab = 'logit(propensity score)')
    # # P_0(A=0|W)
    # hist(qlogis(ps_unexposed), col = 'lightblue', add = TRUE)
    # 
    # # add legend
    # legend('topright', c('A=1', 'A=0'), fill = c('pink', 'lightblue'))
    
    ps_exp <- data.frame(p_score = qlogis(ps_exposed), A = '1')
    ps_unexp <- data.frame(p_score = qlogis(ps_unexposed), A = '0')
    
    df <- rbind(ps_exp, ps_unexp)
    
    df %>%
        ggplot(., aes(x = p_score, group = A, fill = A)) +
        geom_histogram(position = 'dodge') +
        theme_minimal()
}

evaluate(sl_exposure)

# show covariate distributions, stratified by exposure status
# table 1
lead_mod %>%
    tbl_summary(
        by = above_3.5,
        include = c(
            child_age_years_exam, 
            income_FPL_100,
            distance_majorroad_m,
            pre_1980_prop),
            # add labels to table
            label = list(child_age_years_exam = 'Child age',
                         income_FPL_100 = 'Household income below poverty threshold',
                         distance_majorroad_m = 'Distance to closest major road',
                         pre_1980_prop = 'Proportion of houses built before 1980 (Block group)'
            ),
        statistic = list(all_continuous() ~ '{mean} ({min}, {max})'), 
        type = all_dichotomous() ~ 'categorical',
        missing_text = 'Missing'
        ) %>%
    modify_header(stat_1 ~ "**BLL<3.5 ug/dL** <br> N = {n}",
                  stat_2 ~ "**BLL>=3.5 ug/dL** <br> N = {n}")

# histograms by exposure status
lead_mod %>%
    select(above_3.5, child_age_years_exam, distance_majorroad_m, pre_1980_prop) %>%
    mutate(above_3.5 = as.character(above_3.5)) %>%
    pivot_longer(cols = c(child_age_years_exam, 
                          distance_majorroad_m, 
                          pre_1980_prop),
                 names_to = 'var',
                 values_to = 'value') %>%
    ggplot(., aes(x = value, group = above_3.5, fill = above_3.5)) +
    geom_histogram(position = 'dodge') +
    facet_wrap(~ var, nrow = 3, scales = 'free') +
    theme_minimal()
# distance to major road has some outliers, who don't have BLL >= 3.5 ug/dL

# try restricting to people that live within 1500 m of major road
within_m <- filter(lead_mod, distance_majorroad_m < 1500)

# histograms by exposure status
within_m %>%
    select(above_3.5, child_age_years_exam, distance_majorroad_m) %>%
    mutate(above_3.5 = as.character(above_3.5)) %>%
    pivot_longer(cols = c(child_age_years_exam, 
                          distance_majorroad_m),
                 names_to = 'var',
                 values_to = 'value') %>%
    ggplot(., aes(x = value, group = above_3.5, fill = above_3.5)) +
    geom_histogram(position = 'dodge') +
    facet_wrap(~ var, nrow = 3, scales = 'free') +
    theme_minimal()

A_c <- within_m$above_3.5
W_c <- within_m[, c('child_age_years_exam', 
                    'income_FPL_100', 
                    'distance_majorroad_m', 
                    'pre_1980_prop')]

set.seed(627)
# estimate P_0(A=1|W) with Super Learner
sl_exposure_c <- SuperLearner(Y = A_c, # predicting outcome
                              X = W_c, # given covariates
                              method = 'method.NNloglik', # mean negative log-likelihood loss
                              family = 'binomial', # binary outcome
                              SL.library = library,
                              cvControl = list(V = 20, # 20 folds (neff = 371)
                                               stratifyCV = TRUE # stratify on Y
                                               # should shuffle = TRUE?
                              ))

evaluate(sl_exposure_c) # better

# troubleshooting --------------------------------------------------------------
# suspecting that the issue may be near-deterministic covariates 
# or covariate may actually be instrument variable
# maybe proportion of structures built before 1980 is an instrument variable, so
# try dropping it and see if things improve
W_b <- lead_mod[, c('child_age_years_exam', 
                    'income_FPL_100', 
                    'distance_majorroad_m')] 

set.seed(627)
# estimate P_0(A=1|W) with Super Learner
sl_exposure_b <- SuperLearner(Y = A, # predicting outcome
                            X = W_b, # given covariates
                            method = 'method.NNloglik', # mean negative log-likelihood loss
                            family = 'binomial', # binary outcome
                            SL.library = library,
                            cvControl = list(V = 20, # 20 folds (neff = 371)
                                             stratifyCV = TRUE # stratify on Y
                                             # should shuffle = TRUE?
                            ))

evaluate(sl_exposure_b)


# try adding prop of structures built before 1980 back in
W_d <- within_m[, c('child_age_years_exam', 
                    'income_FPL_100', 
                    'distance_majorroad_m',
                    'pre_1980_prop')] 

set.seed(627)
# estimate P_0(A=1|W) with Super Learner
sl_exposure_d <- SuperLearner(Y = A_c, # predicting outcome
                              X = W_d, # given covariates
                              method = 'method.NNloglik', # mean negative log-likelihood loss
                              family = 'binomial', # binary outcome
                              SL.library = library,
                              cvControl = list(V = 20, # 20 folds (neff = 371)
                                               stratifyCV = TRUE # stratify on Y
                                               # should shuffle = TRUE?
                              ))

evaluate(sl_exposure_d) # makes it worse

# try dropping income
W_e <- lead_mod[, c('child_age_years_exam', 
                    #'income_FPL_100', 
                    'distance_majorroad_m' 
                    )] 

set.seed(627)
# estimate P_0(A=1|W) with Super Learner
sl_exposure_e <- SuperLearner(Y = A, # predicting outcome
                            X = W_e, # given covariates
                            method = 'method.NNloglik', # mean negative log-likelihood loss
                            family = 'binomial', # binary outcome
                            SL.library = library,
                            cvControl = list(V = 20, # 20 folds (neff = 371)
                                             stratifyCV = TRUE # stratify on Y
                                             # should shuffle = TRUE?
                            ))

evaluate(sl_exposure_e)