# Load necessary libraries
library(dplyr)
library(knitr)
library(kableExtra)
library(tidyr)

# Load your data (replace 'data_raw.csv' with the actual file path)
data <- read.csv("data/data_raw.csv")

# Filter relevant demographic columns
relevant_columns <- c("age", "gender", "income", "literate", "job")
demographic_data <- data %>%
    select(all_of(relevant_columns))

# Create a summary table with frequency counts for each column
summary_table <- demographic_data %>%
    pivot_longer(cols = everything(), names_to = "Variable", values_to = "Category") %>%
    group_by(Variable, Category) %>%
    summarise(Frequency = n(), .groups = "drop") %>%
    arrange(Variable, desc(Frequency))

# Format the table using kable
summary_table %>%
    kable(format = "html", caption = "Demographic Summary Table") %>%
    kable_styling(full_width = FALSE, bootstrap_options = c("striped", "hover"))

summary_table

summary_table <- summary_table %>% group_by(Variable) %>% mutate(count = sum(Frequency), 
                                                unique = length(unique(Category))) %>% 
    filter(Frequency == max(Frequency)) %>% 
    select(Variable, count, unique, Category, Frequency) %>% 
    rename('Attribute' = 'Variable',
           'Total n' = 'count',
           '# of unique responses' = 'unique',
           'Most common response' = 'Category',
           '# of most common response' = 'Frequency')  %>% 
    mutate(Attribute = str_to_title((Attribute))) %>% 
    kbl(align = 'lrrrr') %>% 
    kable_styling()

save(summary_table,
     file = here("objects", "demographs.RData")
)


