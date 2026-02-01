# Load libraries
library(fastDummies)
library(here)
library(lubridate)
library(tidyverse)
library(kableExtra)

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
    session_id, time_total, time_cbc_total, respID, starts_with("cbc"),
    age, gender, gender_other, income, race, job, job_other, literate, 
    smartphone, smartphone_other, `function`
  )

head(data)

# Parse numeric values from function field

data <- data %>% mutate(literate = parse_number(`literate`))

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

# Create groups --------

## Explore gender distribution

data <- data %>% mutate(gender=recode(gender, 
                                      'male'='Male', 
                                      'prefer_not_to_say'='Prefer not to say'))

gender_bar <- ggplot(data, aes(x = gender)) +
    geom_bar() + theme_bw() + labs(title = "Respondent gender") + 
    xlab("Gender") + ylab("Number of respondents")

gender_bar

ggsave("gender_bar.jpg", gender_bar, width = 1400, height = 900, units = "px")

## Explore income distribution

data <- data %>% mutate(income=recode(income, 
                                      'less_than_10k' = '<=$10K',
                                      '10k_to_24k'='$10K to $24K', 
                                      '25k_to_49k'= '$25K to $49K',
                                      '50k_to_74k'= '$50K to $74K',
                                      '75k_to_99k' = '$75K to $99K',
                                      '100k_to_14k' = '$100K to $149K',
                                      '150k_or_more'='>=$150K',
                                      'prefer_not_to_say' = 'Prefer not to say'
                                      ))

data$income <- factor(data$income, levels = c('<=$10K','$10K to $24K', 
                                              '$25K to $49K','$50K to $74K' ,
                                              '$75K to $99K', '$100K to $149K',
                                              '>=$150K', 'Prefer not to say'))

income_bar <- ggplot(data, aes(x = income)) +
    geom_bar() + theme_bw() + labs(title = "Respondent income level") + 
    xlab("Income level") + ylab("Number of respondents") + 
    theme(axis.text.x = element_text(angle = 45,  hjust = 1))

income_bar

ggsave("income_bar.jpg", income_bar, width = 1400, height = 900, units = "px")

# explore self-reported literacy distribution

literacy_bar <- ggplot(data, aes(x = literate)) +
    geom_bar() + theme_bw() + labs(title = "Respondent self-reported literacy") + 
    xlab("Literacy level") + ylab("Number of respondents")

literacy_bar

ggsave("literacy_bar.jpg", literacy_bar, width = 1400, height = 900, units = "px")

# explore age distribution

data <- data %>% mutate(age=recode(age, 
                                      '65_and_above' = '65 and above',
                                      'prefer_not_to_say'='Prefer not to say'
))

age_bar <- ggplot(data, aes(x = age)) +
    geom_bar() + theme_bw() + labs(title = "Respondent age") + 
    xlab("Age bracket") + ylab("Number of respondents") + 
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

age_bar

ggsave("age_bar.jpg", age_bar, width = 1400, height = 900, units = "px",
       path = here("demographics"))

# Create age groups

data <- data %>% mutate(group = ifelse(age == '18-24' |
                                         age == '25-34' |
                                         age == '35-44'  , "Younger",
                                       ifelse(age == 'Prefer not to say', 'excl', 'Older')))

count(data, group)

# clean function data to dummy coding

data <- data %>% mutate(
    `Text messaging` = str_detect(`function`, "text_messaging"),
    `Email` = str_detect(`function`, "email"),
    `Voice calling` = str_detect(`function`, "voice_calling"),
    `Managing your calendar` = str_detect(`function`, "calendar"),
    `Browsing social media` = str_detect(`function`, "instagram"),
    `Listening to music` = str_detect(`function`, "spotify"),
    `Online shopping` = str_detect(`function`, "amazon"),
    `Ordering food delivery` = str_detect(`function`, "grubhub"),
    `Requesting rides` = str_detect(`function`, "lyft"),
    `Productivity` = str_detect(`function`, "productivity")
)

cleaned_data <- data


# summarize dummy coding function data for graphing / tables
function_tbl <- data %>% 
    select(`Text messaging`:`Productivity`) %>% 
    summarise(across(everything(), list(
        True = ~sum(. == TRUE),
        False = ~sum(. == FALSE)
    ))) %>%
    pivot_longer(everything(),
                 names_to = c("Function", "type"),
                 names_sep = "_",
                 values_to = "count"
    ) %>%
    pivot_wider(
        names_from = type,
        values_from = count
    ) %>% 
    mutate(`Percent of total` =  round((True/ (True + False))*100)) %>% 
    arrange(-`Percent of total`) %>% 
    select(Function, True, `Percent of total`) %>% 
    rename('n' = 'True') %>% 
    kbl() %>% 
    kable_styling()

function_tbl
    
# summarize race data
cleaned_data <- cleaned_data %>%
    mutate(across(race, str_split, pattern = ", ")) %>%
    unnest(race) %>%
    mutate(value = TRUE) %>%
    pivot_wider(
        names_from = race,
        values_from = value,
        values_fill = FALSE
        )

# reformat race column names
cleaned_data <- cleaned_data %>% rename(
    'Hispanic / Latino' = 'hispanic/latino',
    'Asian' = 'asian', 
    'White' = 'white', 
    'African Amerian' = 'african_american',
    'American Indian / Alaska Native' = "american indian/alaska native",
    'Prefer not to say' = 'prefer_not_to_say',
    'Native Hawaiian / Pacific Islander' = 'native hawaiian/pacific_islander'
)

# race table summary

# create two or more race column
cleaned_data$sum <- cleaned_data %>% select(`Hispanic / Latino`:`Native Hawaiian / Pacific Islander`, 
                                            -`Prefer not to say`) %>% rowSums()

cleaned_data <- cleaned_data %>% rename('Two or more' = 'sum') %>% mutate(`Two or more` = ifelse(`Two or more` >1, TRUE, FALSE))


race_tbl <- cleaned_data %>% 
    select(`Hispanic / Latino`:`Two or more`, -`Prefer not to say`) %>% 
    summarise(across(everything(), list(
        True = ~sum(. == TRUE),
        False = ~sum(. == FALSE)
    ))) %>%
    pivot_longer(everything(),
                 names_to = c("Race", "type"),
                 names_sep = "_",
                 values_to = "count"
    ) %>%
    pivot_wider(
        names_from = type,
        values_from = count
    ) %>% 
    mutate(`Percent of total` =  round((True/ (True + False))*100)) %>% 
    arrange(-`Percent of total`) %>% 
    select(Race, True, `Percent of total`) %>% 
    rename('n' = 'True') %>% 
    kbl() %>% 
    kable_styling()

race_tbl

# Summary tables

age_cleaned <- count(cleaned_data, age) %>% arrange(-n) %>% 
    rename('Age' = "age") %>%
    kbl() %>% 
    kable_styling()

gender_cleaned <- count(cleaned_data, gender) %>% arrange(-n) %>%
    rename('Gender' = "gender") %>% 
    kbl() %>% 
    kable_styling()

literate_cleaned <- count(cleaned_data, literate) %>% arrange(-n) %>%
    rename('Literacy level' = "literate") %>% 
    arrange(`Literacy level`) %>% 
    kbl(align = "lr") %>% 
    kable_styling()


# Save cleaned data ---------

write_csv(cleaned_data, here("data", "cleaned_data.csv"))

data <- cleaned_data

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

# save model objects for report

# Save model objects 

save(age_cleaned,
     gender_cleaned,
     literate_cleaned,
     gender_bar,
     income_bar,
     literacy_bar,
     age_bar,
     function_tbl,
     race_tbl,
    file = here("objects", "clean-data.RData")
)

