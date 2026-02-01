library(cbcTools)
library(tidyverse)
library(readr)
library(conjoint)

profiles <- cbc_profiles(
  Price         = c(5, 10, 25, 50),
  Functionality = c('Low', 'Medium', 'High'),
  QuestionLimit = c(50,250, 'Unlimited')
)

design_rand <- cbc_design(
  profiles = profiles,
  n_resp   = 2000, # Number of respondents
  n_alts   = 3,    # Number of alternatives per question
  n_q      = 6     # Number of questions per respondent
)

head(design_rand)

cbc_balance(design_rand)
cbc_overlap(design_rand)

data_rand <- cbc_choices(
  design = design_rand,
  obsID = "obsID"
)

power_rand <- cbc_power(
  nbreaks = 10,
  n_q     = 6,
  data    = data_rand,
  pars    = c("Price", "Functionality", "QuestionLimit"),
  outcome = "choice",
  obsID   = "obsID"
)

head(power_rand)
tail(power_rand)

ggplot(power_rand) +
  geom_hline(yintercept = 0.05, color = "red", linetype = 2) +
  geom_point(aes(x = sampleSize, y = se, color = coef)) +
  expand_limits(y = 0) +
  scale_y_continuous(limits = c(0, 0.125)) +
  theme_bw() +
  labs(
    x = "Sample size",
    y = "Standard error",
    color = "Coefficient"
  )

priors <- list(Price = -0.2 , Functionality = c(0.1, 0.1), QuestionLimit = c(-0.1, 0.1))
priors

design_db_eff <- cbc_design(
  profiles  = profiles,
  n_resp    = 250, # Number of respondents
  n_alts    = 3,   # Number of alternatives per question
  n_q       = 6,   # Number of questions per respondent
  n_start   = 10,
  n_blocks  = 1,
  priors = priors
)

head(design_db_eff)

data_db_eff <- cbc_choices(
  design = design_db_eff,
  obsID  = "obsID",
  priors = priors
)

head(data_db_eff)

cbc_balance(design_db_eff)
cbc_overlap(design_db_eff)

power_db_eff <- cbc_power(
  nbreaks = 10,
  n_q     = 6,
  data    = data_db_eff,
  pars    = c("Price", "Functionality", "QuestionLimit"),
  outcome = "choice",
  obsID   = "obsID"
)

head(power_db_eff)
tail(power_db_eff)

ggplot(power_db_eff) +
  geom_hline(yintercept = 0.05, color = "red", linetype = 2) +
  geom_point(aes(x = sampleSize, y = se, color = coef)) +
  expand_limits(y = 0) +
  scale_y_continuous(limits = c(0, 0.125)) +
  theme_bw() +
  labs(
    x = "Sample size",
    y = "Standard error",
    color = "Coefficient"
  )
