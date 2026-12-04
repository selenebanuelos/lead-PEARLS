# Author: Selene Banuelos
# Date: 11/30/2026
# Description: Primary analysis using binary exposure and complete cases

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
# complete cases (including exposure to mold, insects, rodents, excess trash)
complete_data <- lead_lod %>%
    # SL requires that there is no missing data
    filter(complete.cases(above_3.5, 
                          curr_asthma,
                          child_age_years_exam,
                          income_FPL_100,
                          distance_majorroad_m,
                          issued_experienced_last_12___6))

# estimation -------------------------------------------------------------------
# specify library of candidate algorithms for the SuperLearner
library <- c('SL.mean',
             'SL.glm', # main terms logistic regression
             'SL.earth', # MARS (continuous covariate),
             'SL.ksvm', # support vector machines (continuous covariate),
             'SL.ranger' # random forests (continuous covariate)
)

# create dataframe with exposure and covariates
A_W <- select(complete_data, 
              above_3.5, 
              child_age_years_exam, 
              income_FPL_100,
              distance_majorroad_m,
              issued_experienced_last_12___6)

# estimate conditional mean outcome E_0(Y|A,W) with Super Learner
set.seed(627)
outcome <- SuperLearner(Y = complete_data$curr_asthma, # predict outcome
                        X = A_W, # using exposure and covariates
                        SL.library = library,
                        family = 'binomial' # binary outcome
                        )

# predict expected outcome for each participant i:
# given their observed exposure and observed covariates: E ˆ(Y |Ai,Wi)
Qbar_AW <- predict(outcome, newdata = A_W)$pred
# isn't this the same as just taking the mean? or what am I missing here?

# given exposure and observed covariates: E ˆ(Y |A =1,Wi)
A1_W <- mutate(A_W, above_3.5 = 1)
Qbar_1W <- predict(outcome, newdata = A1_W)$pred
    
# given no exposure and observed covariates: E ˆ(Y |A =0,Wi)
A0_W <- mutate(A_W, above_3.5 = 0)
Qbar_0W <- predict(outcome, newdata = A0_W)$pred

# create dataframe with covariates only (no exposure)
W <- select(complete_data, 
            child_age_years_exam, 
            income_FPL_100,
            distance_majorroad_m,
            issued_experienced_last_12___6)

# estimate propensity score P_0(A=1|W) with Super Learner
set.seed(627)
ps_score <- SuperLearner(Y = complete_data$above_3.5, # predict exposure
                         X = W, # using covariates
                         SL.library = library,
                         family = 'binomial' # binary exposure
                         )

# predicted probability of being exposed
ps_1 <- ps_score$SL.predict

# predicted probability of not being exposed
ps_0 <- 1 - ps_1

# create clever covariate H(A,W) for each participant, using observed exposure
H_AW <- as.numeric(complete_data$above_3.5 == 1)/ps_1 - as.numeric(complete_data$above_3.5 == 0)/ps_0

# evaluate clever covariate, with everyone's exposure set to 1
H_1W <- 1/ps_1

# evaluate clever covariate, with everyone's exposure set to 0
H_0W <- -1/ps_0

# estimate coefficient (epsilon) of clever covariate (cc)
logit_update <- glm(
    complete_data$curr_asthma ~ -1 + offset(qlogis(Qbar_AW)) + H_AW,
    family = 'binomial'
    )
epsilon <- logit_update$coef

# use epsilon and cc to target predictions given observed exposure and covariates
Qbar_AW_star <- plogis(qlogis(Qbar_AW) + epsilon*H_AW)

# use epsilon and cc to target predictions given covariates and exposure set to 1
Qbar_1W_star <- plogis(qlogis(Qbar_1W) + epsilon*H_1W)

# use epsilon and cc to target predictions given covariates and exposure set to 0
Qbar_0W_star <- plogis(qlogis(Qbar_0W) + epsilon*H_0W)

# use targeted predictions to obtain point estimate with TMLE (substution estimator)
TMLE <- mean(Qbar_1W_star - Qbar_0W_star)

# inference --------------------------------------------------------------------
# calculate TMLE's influence curve for all observations
IC <- H_AW * (complete_data$curr_asthma - Qbar_AW_star) + Qbar_1W_star - Qbar_0W_star - TMLE
# IC mean should be close to 0. If not, something may be wrong
summary(IC) # mean = 0

# obtain variance estimate using sample variance of estimated ICs
n <- nrow(complete_data)
varHat.IC <- var(IC)/n # sample variance / n
varHat.IC

# calculate 95% CIs based on the standard normal distribution
se <- sqrt(varHat.IC)
# significance level
alpha <- 0.05

# another way to get 1.96 (qnorm())
ci_95 <- c(TMLE+qnorm(alpha/2, lower.tail=T)*se,
  TMLE+qnorm(alpha/2, lower.tail=F)*se)