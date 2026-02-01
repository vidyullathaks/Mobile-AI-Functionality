# Make conjoint surveys using the cbcTools package

#Install packages
install.packages("remotes")
install.packages("readr")
install.packages("tidyverse")
remotes::install_github("jhelvy/cbcTools")
install.packages("conjoint")


# Load libraries
library(cbcTools)
library(tidyverse)
library(readr)
library(conjoint)

# create profiles with attributes
profiles <- cbc_profiles(
  Price         = c(5, 10, 15, 25),
  Functionality = c('Low', 'Medium', 'High'),
  QuestionLimit = c(50,250,500)
)

# Make a basic survey using the full factorial of all profiles
design <- cbc_design(
  profiles = profiles,
  n_resp   = 2000, # Number of respondents
  n_alts   = 3,    # Number of alternatives per question
  n_q      = 6     # Number of questions per respondent
)

# Save design
write_csv(design, 'choice_questions.csv')


