# Estimate multinomial logit (MNL) models

# Load libraries
library(logitr)
library(tidyverse)
library(fastDummies)
library(janitor)
library(here)
library(kableExtra)
library(webshot2)
options(dplyr.width = Inf) # So you can see all of the columns

# -----------------------------------------------------------------------------
# Load the data set:
data <- read_csv(here("data", "compiledData.csv"))
head(data)

#### Estimate Simple Logit Model ####

# Create some dummy coded variables for categorical variables
data <- dummy_cols(data, c('Functionality'))

# Clean up names of created variables
data <- clean_names(data)

# Preview the data
glimpse(data)

# Estimate the model
model <- logitr(
    data    = data,
    outcome = "choice",
    obsID   = "obs_id",
    pars = c(
        "price", "question_limit", 
        "functionality_medium","functionality_high"
        )
)

# View summary of results
summary(model)

# save coefficients
simple_coefs <- coef(model)

simple_coefs <- c(Model = "Simple Logit", simple_coefs)

# Check the 1st order condition: Is the gradient at the solution zero?
model$gradient

# 2nd order condition: Is the hessian negative definite?
# (If all the eigenvalues are negative, the hessian is negative definite)
eigen(model$hessian)$values

#### Estimate Mixed Logit Model ####

# Estimate the model
# model continuous values with log-normal distribution as preferences should be
# strictly positive

mxl_pref <- logitr(
    data    = data,
    outcome = "choice",
    obsID   = "obs_id",
    pars    = c(
        "price", "question_limit", 
        "functionality_medium","functionality_high"
    ),
    randPars = c(price = 'ln', question_limit = 'ln')
)

# View summary of results
summary(mxl_pref)

# save coefficients
mxl_coefs <- coef(mxl_pref)

mxl_coefs <- c(Model = "Mixed Logit", mxl_coefs)

# Check the 1st order condition: Is the gradient at the solution zero?
mxl_pref$gradient

# 2nd order condition: Is the hessian negative definite?
# (If all the eigenvalues are negative, the hessian is negative definite)
eigen(mxl_pref$hessian)$values

#### Estimate Sub-Group Analysis ####

# create dummy columns for group
data <- dummy_cols(data, c('group'))

# Create interactions of each variable with older (group B)
data_groups <- data %>%
    mutate(
        price_Older       = price*group_Older,
        question_limit_Older = question_limit*group_Older,
        functionality_medium_Older = functionality_medium*group_Older,
        functionality_high_Older = functionality_high*group_Older,
    )


head(data_groups)

# Estimate the model
mnl_groups <- logitr(
    data    = data_groups,
    outcome = "choice",
    obsID   = "obs_id",
    pars = c(
        "price", "question_limit", 
        "functionality_medium","functionality_high",
        "price_Older", "question_limit_Older",
        "functionality_medium_Older", "functionality_high_Older"
    )
)

# View summary of results
summary(mnl_groups)

# save coefficients
mnl_coefs <- coef(mnl_groups)
    
mnl_coefs <- c(Model = "Sub-group Logit", mnl_coefs)



# Check the 1st order condition: Is the gradient at the solution zero?
mnl_groups$gradient

# 2nd order condition: Is the hessian negative definite?
# (If all the eigenvalues are negative, the hessian is negative definite)
eigen(mnl_groups$hessian)$values

## Create coefficient table summary

coef_summary <- as.data.frame(bind_rows(simple_coefs, mnl_coefs, mxl_coefs)) %>% 
    mutate_at(c(2:11), as.numeric) %>% 
    mutate(across(where(is.numeric), ~round(., 3))) %>% 
    replace(is.na(.), '-') %>% 
    rename('Parameter' = 'Model')


coef_summary <- t(coef_summary) %>% kbl() %>% kable_styling() 

save(coef_summary,
     file = here("objects", "modeling.RData")
)
        