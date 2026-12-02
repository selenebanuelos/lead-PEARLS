# Author: Selene Banuelos
# Date: 11/20/2026
# Description: Estimate propensity scores and check distributions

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
lead_lod <- data %>%
    mutate(lead_mod = case_when(avg_lod == 1 ~ avg_value_ugdL,
                                 avg_lod == 0 & avg_value_ugdL > 0 ~ lod/2,
                                 avg_value_ugdL < 0 ~ 0,
                                 is.na(avg_value_ugdL) ~ NA)) 

# “SL requires that this dataset does not contain any missing values.” ([Phillips et al., 2023, p. 1280](zotero://select/library/items/F53D273R)) ([pdf](zotero://open-pdf/library/items/2WI2QMVN?page=5&annotation=SR54R968))
# complete cases (including prop of structures built before 1980)
data_structure <- lead_lod %>%
    # SL requires that there is no missing data
    filter(complete.cases(above_3.5, 
                          curr_asthma,
                          child_age_years_exam,
                          income_FPL_100,
                          income_tert,
                          distance_majorroad_m,
                          pre_1980_prop))

# complete cases (including exposure to mold, insects, rodents, excess trash)
data_unhealthy <- lead_lod %>%
    # SL requires that there is no missing data
    filter(complete.cases(above_3.5, 
                          curr_asthma,
                          child_age_years_exam,
                          income_FPL_100,
                          income_tert,
                          distance_majorroad_m,
                          issued_experienced_last_12___6))

# superlearner and helper functions --------------------------------------------
# specify library of candidate algorithms
library <- c('SL.mean',
             'SL.glm', # main terms logistic regression
             'SL.earth', # MARS (continuous covariate),
             'SL.ksvm', # support vector machines (continuous covariate),
             'SL.ranger' # random forests (continuous covariate)
             )

# create function to show summaries and plots to explore positivity violations
evaluate <- function(sl_fit, df){
    # show weights for each candidate learner
    print(sl_fit)
    
    # estimate propensity score for all participants
    ps_exposed <- sl_fit$SL.predict
    
    # calculate predicted probability of not being exposed
    ps_unexposed <- 1-ps_exposed
    
    # look at probabilities for evidence of practical positivity violations
    print(summary(ps_exposed))
    print(summary(ps_unexposed))

    # calculate weights
    weight_exp <- as.numeric(df$above_3.5==1)/ps_exposed
    weight_unexp <- as.numeric(df$above_3.5==0)/ps_unexposed
    
    # look at weights for evidence of practical positivity violations
    print(summary(weight_exp))
    print(summary(weight_unexp))
    
    ps_exp <- data.frame(p_score = qlogis(ps_exposed), A = '1')
    ps_unexp <- data.frame(p_score = qlogis(ps_unexposed), A = '0')
    
    df <- rbind(ps_exp, ps_unexp)
    
    df %>%
        ggplot(., aes(x = p_score, group = A, fill = A)) +
        geom_histogram(position = 'dodge') +
        theme_minimal()
}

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

# PS: pre-1980 structures & binary income --------------------------------------
# histograms by exposure status
data_structure %>%
    select(above_3.5, child_age_years_exam, distance_majorroad_m, pre_1980_prop) %>%
    mutate(above_3.5 = as.character(above_3.5)) %>%
    pivot_longer(cols = c(child_age_years_exam, 
                          distance_majorroad_m, 
                          pre_1980_prop),
                 names_to = 'var',
                 values_to = 'value') %>%
    ggplot(., aes(x = value, group = above_3.5, fill = above_3.5)) +
    geom_histogram(aes(y = after_stat(density * width)), position = 'dodge') +
    facet_wrap(~ var, nrow = 3, scales = 'free') +
    theme_minimal()
# distance to major road has some outliers, who don't have BLL >= 3.5 ug/dL

# exposure
A_a <- data_structure$above_3.5

# covariates
W_a <- data_structure[, c('child_age_years_exam', 
              'income_FPL_100', 
              'distance_majorroad_m', 
              'pre_1980_prop')] 

set.seed(627)
# estimate P_0(A=1|W) with Super Learner
sl_exp_a <- SuperLearner(Y = A_a, # predicting outcome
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

# PS: pre-1980 structures, binary income, restricted distance ------------------
# try restricting to people that live within 1500 m of major road
within_m <- filter(data_structure, distance_majorroad_m < 1500)

# histograms by exposure status
within_m %>%
    select(above_3.5, child_age_years_exam, , pre_1980_prop, distance_majorroad_m) %>%
    mutate(above_3.5 = as.character(above_3.5)) %>%
    pivot_longer(cols = c(child_age_years_exam, 
                          distance_majorroad_m,
                          pre_1980_prop),
                 names_to = 'var',
                 values_to = 'value') %>%
    ggplot(., aes(x = value, group = above_3.5, fill = above_3.5)) +
    geom_histogram(aes(y = after_stat(density * width)), position = 'dodge') +
    facet_wrap(~ var, nrow = 3, scales = 'free') +
    theme_minimal()

A_b <- within_m$above_3.5
W_b <- within_m[, c('child_age_years_exam', 
                    'income_FPL_100', 
                    'distance_majorroad_m', 
                    'pre_1980_prop')]

set.seed(627)
sl_exp_b <- SuperLearner(Y = A_b, 
                              X = W_b,
                              method = 'method.NNloglik', 
                              family = 'binomial',
                              SL.library = library,
                              cvControl = list(V = 20,
                                               stratifyCV = TRUE
                              ))

# PS: pre-1980 structures & tert income ----------------------------------------
A_c <- data_structure$above_3.5
W_c <- data_structure[, c('child_age_years_exam', 
                          'income_tert', 
                          'distance_majorroad_m', 
                          'pre_1980_prop')] 

set.seed(627)
sl_exp_c <- SuperLearner(Y = A_c, # predicting outcome
                         X = W_c, # given covariates
                         method = 'method.NNloglik',  
                         family = 'binomial',
                         SL.library = library,
                         cvControl = list(V = 20,
                                          stratifyCV = TRUE
                         ))

# PS: pre-1980 structures, tert income, restricted distance --------------------
A_d <- within_m$above_3.5
W_d <- within_m[, c('child_age_years_exam', 
                    'income_tert', 
                    'distance_majorroad_m', 
                    'pre_1980_prop')]

set.seed(627)
sl_exp_d <- SuperLearner(Y = A_d, 
                         X = W_d, 
                         method = 'method.NNloglik', 
                         family = 'binomial', 
                         SL.library = library,
                         cvControl = list(V = 20,
                                          stratifyCV = TRUE 
                         ))

# suspecting that the issue may be near-deterministic covariates 
# or covariate may actually be instrument variable... nah it probably isn't
# maybe proportion of structures built before 1980 is an instrument variable, so
# try dropping it and see if things improve

# PS: unhealthy environment & binary income ------------------------------------
# histograms by exposure status
data_unhealthy %>%
    select(above_3.5, child_age_years_exam, distance_majorroad_m, issued_experienced_last_12___6) %>%
    mutate(above_3.5 = as.character(above_3.5)) %>%
    pivot_longer(cols = c(child_age_years_exam, 
                          distance_majorroad_m, 
                          issued_experienced_last_12___6),
                 names_to = 'var',
                 values_to = 'value') %>%
    ggplot(., aes(x = value, group = above_3.5, fill = above_3.5)) +
    geom_histogram(aes(y = after_stat(density * width)), position = 'dodge') +
    facet_wrap(~ var, nrow = 3, scales = 'free') +
    theme_minimal()
# distance to major road has some outliers, who don't have BLL >= 3.5 ug/dL

A_e <- data_unhealthy$above_3.5
W_e <- data_unhealthy[, c('child_age_years_exam', 
                          'income_FPL_100', 
                          'distance_majorroad_m', 
                          'issued_experienced_last_12___6')] 

set.seed(627)
sl_exp_e <- SuperLearner(Y = A_e,
                         X = W_e, 
                         method = 'method.NNloglik',
                         family = 'binomial',
                         SL.library = library,
                         cvControl = list(V = 20,
                                          stratifyCV = TRUE
                         ))

# PS: unhealthy environment, binary income, restricted distance ----------------
# try restricting to people that live within 1500 m of major road
within_m_2 <- filter(data_unhealthy, distance_majorroad_m < 1500)

# histograms by exposure status
within_m_2 %>%
    select(above_3.5, child_age_years_exam, issued_experienced_last_12___6, distance_majorroad_m) %>%
    mutate(above_3.5 = as.character(above_3.5)) %>%
    pivot_longer(cols = c(child_age_years_exam, 
                          distance_majorroad_m,
                          issued_experienced_last_12___6),
                 names_to = 'var',
                 values_to = 'value') %>%
    ggplot(., aes(x = value, group = above_3.5, fill = above_3.5)) +
    geom_histogram(aes(y = after_stat(density * width)), position = 'dodge') +
    facet_wrap(~ var, nrow = 3, scales = 'free') +
    theme_minimal()

A_f <- within_m_2$above_3.5
W_f <- within_m_2[, c('child_age_years_exam', 
                    'income_FPL_100', 
                    'distance_majorroad_m', 
                    'issued_experienced_last_12___6')]

set.seed(627)
sl_exp_f <- SuperLearner(Y = A_f, 
                         X = W_f,
                         method = 'method.NNloglik', 
                         family = 'binomial',
                         SL.library = library,
                         cvControl = list(V = 20,
                                          stratifyCV = TRUE
                         ))

# PS: unhealthy environment & tert income --------------------------------------
A_g <- data_unhealthy$above_3.5
W_g <- data_unhealthy[, c('child_age_years_exam', 
                          'income_tert', 
                          'distance_majorroad_m', 
                          'issued_experienced_last_12___6')] 

set.seed(627)
sl_exp_g <- SuperLearner(Y = A_g, 
                         X = W_g, 
                         method = 'method.NNloglik',  
                         family = 'binomial',
                         SL.library = library,
                         cvControl = list(V = 20,
                                          stratifyCV = TRUE
                         ))

# PS: unhealthy environment, tert income, restricted distance ------------------
A_h <- within_m_2$above_3.5
W_h <- within_m_2[, c('child_age_years_exam', 
                    'income_tert', 
                    'distance_majorroad_m', 
                    'issued_experienced_last_12___6')]

set.seed(627)
sl_exp_h <- SuperLearner(Y = A_h, 
                         X = W_h, 
                         method = 'method.NNloglik', 
                         family = 'binomial', 
                         SL.library = library,
                         cvControl = list(V = 20,
                                          stratifyCV = TRUE 
                         ))

# compare propensity score distributions ---------------------------------------
evaluate(sl_exp_a, data_structure)
evaluate(sl_exp_b, within_m) # some overlap in distributions
evaluate(sl_exp_c, data_structure)
evaluate(sl_exp_d, within_m)
evaluate(sl_exp_e, data_unhealthy) # this is the simplest. Go with this.
evaluate(sl_exp_f, within_m_2) # dominated by one PS
evaluate(sl_exp_g, data_unhealthy) # extreme PS
evaluate(sl_exp_h, within_m_2)
# they all look reasonable?