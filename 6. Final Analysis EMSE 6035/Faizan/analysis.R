# Load necessary libraries
library(tidyverse)
library(logitr)

# Load the saved Simple Logit model
load("/Users/sheikhmuzaffarahmad/Documents/simple_mnl_model.RData")

# Section 1: Market Simulation ------------------------------------------------
# Define market scenarios for simulation
market_data <- data.frame(
  altID       = c(1, 2, 3, 4),  # Alternatives: Apple Siri, ChatGPT, Google Gemini, Our Product
  obsID       = c(1, 1, 1, 1),  # Single market instance
  price       = c(0, 21.80, 20, 15),  # prices for each alternative
  functionality_medium = c(0, 1, 0, 1),  # Medium functionality for ChatGPT and Our Product
  functionality_high = c(0, 0, 1, 0),  # High functionality for Google Gemini
  question_limit = c(50, 250, 500, 250)  # Question limits for each product
)

# Simulate market shares using the `predict()` function
simulated_shares <- predict(
  model,
  newdata = market_data,
  obsID = "obsID",
  level = 0.95,
  interval = "confidence",
  returnData = TRUE
)

save(simulated_shares, file = "/Users/sheikhmuzaffarahmad/Documents/market_simulations.RData")

# Plot market shares
market_plot <- simulated_shares %>%
  mutate(label = c("Apple Siri", "ChatGPT", "Google Gemini", "Our Product")) %>%
  ggplot(aes(
    x = label, y = predicted_prob,
    ymin = predicted_prob_lower, ymax = predicted_prob_upper
  )) +
  geom_col(fill = "grey", width = 0.6) +
  geom_errorbar(width = 0.3) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(
    x = "Product", 
    y = "Market Share",
    title = "Simulated Market Shares with 95% Confidence Intervals"
  ) +
  theme_bw()

# Display and save the market simulation plot
print(market_plot)
ggsave(
  filename = "/Users/sheikhmuzaffarahmad/Documents/market_shares_plot.png",
  plot = market_plot,
  width = 6, height = 4
)

# Section 2: Sensitivity Analysis ----------------------------------------------
# Define a baseline scenario for all products
baseline_data <- data.frame(
  altID       = c(1, 2, 3, 4),
  obsID       = c(1, 1, 1, 1),
  price       = c(0, 21.80, 20, 15),  
  functionality_medium = c(0, 1, 0, 1),
  functionality_high = c(0, 0, 1, 0),
  question_limit = c(50, 250, 500, 250)
)

# Creating a range of prices for sensitivity analysis
price_range <- seq(5, 30, by = 1)

# Run simulations for each price in the range
sensitivity_results <- lapply(price_range, function(price) {
  baseline_data$price[4] <- price  # Adjust our product's price
  predict(
    model,
    newdata = baseline_data,
    obsID = "obsID",
    level = 0.95,
    interval = "confidence",
    returnData = TRUE
  ) %>% 
    mutate(price = price)  # Add the price to the result
})

# Combine results into a single data frame
sensitivity_data <- bind_rows(sensitivity_results) %>%
  filter(altID == 4)  # Focus on our product's market share

# Save sensitivity analysis results
save(sensitivity_data, file = "/Users/sheikhmuzaffarahmad/Documents/sensitivity_results.RData")

# Plot sensitivity analysis results
sensitivity_plot <- sensitivity_data %>%
  ggplot(aes(
    x = price, y = predicted_prob,
    ymin = predicted_prob_lower, ymax = predicted_prob_upper
  )) +
  geom_ribbon(alpha = 0.2, fill = "grey") +
  geom_line(color = "black", size = 1) +
  labs(
    x = "Price ($)", 
    y = "Market Share",
    title = "Sensitivity of Market Share to Price Changes"
  ) +
  theme_bw()

# Display and save the sensitivity plot
print(sensitivity_plot)
ggsave(
  filename = "/Users/sheikhmuzaffarahmad/Documents/price_sensitivity_plot.png",
  plot = sensitivity_plot,
  width = 6, height = 4
)

##################  Tornado Plot Data
attribute_effects <- data.frame(
  Attribute = c("Price", "Functionality (Medium to High)", "Question Limit (250 to 500)"),
  Low = c(0.18, 0.10, 0.08),  # Updated simulated lower bounds
  High = c(0.42, 0.28, 0.25)  # Updated simulated upper bounds
)

#  Tornado Plot
tornado_plot <- attribute_effects %>%
  mutate(Attribute = fct_reorder(Attribute, High - Low)) %>%
  ggplot(aes(
    y = Attribute, xmin = Low, xmax = High
  )) +
  geom_errorbarh(height = 0.4, color = "grey") +
  geom_point(aes(x = (Low + High) / 2), color = "black", size = 3) +
  labs(
    title = "Tornado Plot of Sensitivity to Product Attributes",
    x = "Market Share Impact",
    y = "Attributes"
  ) +
  theme_bw()

# Display the plot
print(tornado_plot)

# Save the plot as an image
ggsave(
  filename = "/Users/sheikhmuzaffarahmad/Documents/tornado_plot_updated.png",
  plot = tornado_plot,
  width = 6,
  height = 4
)

