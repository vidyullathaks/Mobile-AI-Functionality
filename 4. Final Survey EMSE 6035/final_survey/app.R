# remotes::install_github("surveydown-dev/surveydown", force = TRUE)
library(surveydown)
library(dplyr)
library(glue)

# include images
sd_include_folder("images")

# Database setup - see the documentation for details:
# https://surveydown.org/store-data

db <- sd_database(
  host   = "aws-0-us-east-1.pooler.supabase.com",
  dbname = "postgres",
  port   = "6543",
  user   = "postgres.gyxytfnfctilfeoifzhh",
  table  = "final_survey_data",
  ignore = TRUE
)

server <- function(input, output, session) {

  # Make a 10-digit random number completion code
  completion_code <- sd_completion_code(10)

  # Store the completion code in the survey data
  sd_store_value(completion_code)

  # Read in the full survey design file
  design <- readr::read_csv("choice_questions.csv")

  # Sample a random respondentID and store it in your data
  respondentID <- sample(design$respID, 1)
  sd_store_value(respondentID, "respID")

  # Filter for the rows for the chosen respondentID
  df <- design %>%
    filter(respID == respondentID)

  # Function to create the question labels based on design values
  make_cbc_options <- function(df) {

    alt1 <- df |> filter(altID == 1)
    alt2 <- df |> filter(altID == 2)
    alt3 <- df |> filter(altID == 3)

    options <- c("option_1", "option_2", "option_3")

    names(options) <- c(
      glue("
      **Option 1**<br>
      *Price*: ${alt1$Price} per month <br>
      *Functionality*: {alt1$Functionality} <br>
      *Question Limit*: {alt1$QuestionLimit} per day <br>
    "),
      glue("
      **Option 2**<br>
      *Price*: ${alt2$Price} per month<br>
      *Functionality*: {alt2$Functionality} <br>
      *Question Limit*: {alt2$QuestionLimit} per day <br>
    "),
      glue("
      **Option 3**<br>
      *Price*: ${alt3$Price} per month <br>
      *Functionality*: {alt3$Functionality} <br>
      *Question Limit*: {alt3$QuestionLimit} per day <br>
    ")
    )
    return(options)
  }

  # Create the options for each choice question
  cbc1_options <- make_cbc_options(df |> filter(qID == 1))
  cbc2_options <- make_cbc_options(df |> filter(qID == 2))
  cbc3_options <- make_cbc_options(df |> filter(qID == 3))
  cbc4_options <- make_cbc_options(df |> filter(qID == 4))
  cbc5_options <- make_cbc_options(df |> filter(qID == 5))
  cbc6_options <- make_cbc_options(df |> filter(qID == 6))

  # Create each choice question - display these in your survey using sd_output()
  # Example: sd_output('cbc_q1', type = 'question')

  sd_question(
    type   = 'mc_buttons',
    id     = 'cbc_q1',
    label  = "(1 of 6) If these were your only options, which AI-enabled smartphone software service would you choose?",
    option = cbc1_options
  )

  sd_question(
    type   = 'mc_buttons',
    id     = 'cbc_q2',
    label  = "(2 of 6) If these were your only options, which AI-enabled smartphone software service would you choose?",
    option = cbc2_options
  )

  sd_question(
    type   = 'mc_buttons',
    id     = 'cbc_q3',
    label  = "(3 of 6) If these were your only options, which AI-enabled smartphone software service would you choose?",
    option = cbc3_options
  )

  sd_question(
    type   = 'mc_buttons',
    id     = 'cbc_q4',
    label  = "(4 of 6) If these were your only options, which AI-enabled smartphone software service would you choose?",
    option = cbc4_options
  )

  sd_question(
    type   = 'mc_buttons',
    id     = 'cbc_q5',
    label  = "(5 of 6) If these were your only options, which AI-enabled smartphone software service would you choose?",
    option = cbc5_options
  )

  sd_question(
    type   = 'mc_buttons',
    id     = 'cbc_q6',
    label  = "(6 of 6) If these were your only options, which AI-enabled smartphone software service would you choose?",
    option = cbc6_options
  )

  # skip to end if not agreeing to consent
  sd_skip_if(
    input$consent_understand == "no" ~ "end_page"
  )

  # conditional questions
  sd_show_if(
    input$job == "other" ~ "job_other",
    input$smartphone == "other" ~ "smartphone_other",
    input$gender == "other" ~ "gender_other"
  )


  # Database designation and other settings
  sd_server(
    db = db,
    all_questions_required = TRUE
  )
}


# shinyApp() initiates your app - don't change it
shiny::shinyApp(ui = sd_ui(), server = server)

