# Load libraries
library(fastDummies)
library(here)
library(lubridate)
library(tidyverse)

# Change dplyr settings so I can view all columns
options(dplyr.widtkh = Inf)

# Import raw data

data_raw_path <- here("data", "data_raw.csv")

data_raw <- read_csv(data_raw_path)

# Format and join the three surveys -------

# Some special variables:
# session_id = a unique ID for the Run - should be the same across all surveys
# time_start = time stamp when survey was started
# time_end   = time stamp when survey ended
# time_p_*** = Time page *** was reached
# time_q_*** = Time question *** was last answered

# Compute time values for each page
data <- data_raw %>%
  mutate(
    # Compute time through whole survey
    time_start = ymd_hms(time_start, tz = "EST"),
    time_end =  ymd_hms(time_end, tz = "EST"),
    time_total = as.numeric(time_end - time_start, units = "secs"),
    # Compute time through just the cbc questions
    time_p_cbc_q1 =  ymd_hms(time_p_cbc_q1, tz = "EST"),
    time_p_cbc_q6 =  ymd_hms(time_p_cbc_q6, tz = "EST"),
    time_cbc_total = as.numeric(time_p_cbc_q6 - time_p_cbc_q1, units = "secs")
  ) %>%
  # Select important columns
  select(
    session_id, time_total, time_cbc_total, respID, starts_with("cbc")
  )

head(data)

# Filter out bad responses ---------

nrow(data)

# Filter out respondents that did not complete the survey

data <- data %>% filter(!is.na(time_total))

nrow(data)

# Drop anyone who didn't complete all choice questions
data <- data %>%
  filter(!is.na(cbc_q1)) %>%
  filter(!is.na(cbc_q2)) %>%
  filter(!is.na(cbc_q3)) %>%
  filter(!is.na(cbc_q4)) %>%
  filter(!is.na(cbc_q5)) %>%
  filter(!is.na(cbc_q6))
nrow(data)

# Drop anyone who answered the same question for all choice questions
data <- data %>%
  mutate(cbc_all_same =
           (cbc_q1 == cbc_q2) &
           (cbc_q2 == cbc_q3) &
           (cbc_q3 == cbc_q4) &
           (cbc_q4 == cbc_q5) &
           (cbc_q5 == cbc_q6)
  ) %>%
  filter(!cbc_all_same) %>%
  select(-cbc_all_same)
nrow(data)

# Drop respondents who went too fast
data <- data %>%
  mutate(
    # Convert time to minutes
    time_min_total = time_total / 60,
    time_min_cbc = time_cbc_total / 60
  )

# Look at summary of completion times
summary(data$time_min_total)
summary(data$time_min_cbc)

# Drop anyone who finished in under the 10th percentile of completion times

percentile = 0.1 # percentile to remove responses

time_10 <- quantile(data$time_min_total, 0.1)
nrow(data)
data <- data %>%
  filter(time_min_total >= time_10)
nrow(data)


# Create choice data ---------

# First convert the data to long format
surveyResponse <- data %>%
  pivot_longer(
    cols = cbc_q1:cbc_q6,
    names_to = "qID",
    values_to = "choice") %>%
  # Convert the qID variable and choice column to a number
  mutate(
    qID = parse_number(qID),
    choice = parse_number(choice)
  )

head(surveyResponse)

# Read in choice questions and join it to the surveyResponse

choice_questions_path <- here("data", "choice_questions.csv")

choice_questions <- read_csv(choice_questions_path)

compiledData <- left_join(surveyResponse, choice_questions, by = c("respID", "qID"))

# Convert choice column to 1 or 0 based on if the alternative was chosen
compiledData <- compiledData %>%
  mutate(choice = ifelse(choice == altID, 1, 0))

head(compiledData)

# Create new values for respID & obsID
nRespondents <- length(unique(compiledData$session_id))
nAlts <- max(compiledData$altID)
nQuestions <- max(compiledData$qID)
compiledData$respID <- rep(seq(nRespondents), each = nAlts*nQuestions)
compiledData$obsID <- rep(seq(nRespondents*nQuestions), each = nAlts)

# Reorder columns - it's nice to have the "ID" variables first
compiledData <- compiledData %>%
  select(ends_with("ID"), "choice", everything())

head(compiledData)

# Save cleaned data for modeling
write_csv(compiledData, here("data", "compiledData.csv"))
