# ==========================================
# EXERCISE 1 - PDP 1D BIKE RENTALS
# ==========================================

# ------------------------------------------
# Load libraries
# ------------------------------------------

library(tidyverse)
library(randomForest)
library(pdp)
library(ggplot2)

# ------------------------------------------
# Load data
# ------------------------------------------

bike_data <- read.csv("day.csv")

# Check structure
str(bike_data)

# ------------------------------------------
# Prepare data
# ------------------------------------------

# Select required variables
bike_model_data <- bike_data %>%
  select(dteday, temp, hum, windspeed, cnt)

# Convert date to days since 2011
bike_model_data$dteday <- as.Date(bike_model_data$dteday)

bike_model_data$days_since_2011 <- as.numeric(
  bike_model_data$dteday -
    min(bike_model_data$dteday)
)

# Remove original date column
bike_model_data <- bike_model_data %>%
  select(-dteday)

# Check final dataset
head(bike_model_data)

# ------------------------------------------
# Train Random Forest model
# ------------------------------------------

set.seed(123)

rf_model <- randomForest(
  cnt ~ .,
  data = bike_model_data,
  ntree = 300
)

# Model summary
print(rf_model)

# ------------------------------------------
# Generate PDPs
# ------------------------------------------

pdp_days <- partial(
  rf_model,
  pred.var = "days_since_2011"
)

pdp_temp <- partial(
  rf_model,
  pred.var = "temp"
)

pdp_hum <- partial(
  rf_model,
  pred.var = "hum"
)

pdp_wind <- partial(
  rf_model,
  pred.var = "windspeed"
)

# ------------------------------------------
# Create plots
# ------------------------------------------

plot_days <- ggplot(
  pdp_days,
  aes(x = days_since_2011, y = yhat)
) +
  geom_line() +
  labs(
    title = "PDP - Days Since 2011",
    x = "Days Since 2011",
    y = "Predicted Bike Count"
  ) +
  theme_minimal()

plot_temp <- ggplot(
  pdp_temp,
  aes(x = temp, y = yhat)
) +
  geom_line() +
  labs(
    title = "PDP - Temperature",
    x = "Temperature",
    y = "Predicted Bike Count"
  ) +
  theme_minimal()

plot_hum <- ggplot(
  pdp_hum,
  aes(x = hum, y = yhat)
) +
  geom_line() +
  labs(
    title = "PDP - Humidity",
    x = "Humidity",
    y = "Predicted Bike Count"
  ) +
  theme_minimal()

plot_wind <- ggplot(
  pdp_wind,
  aes(x = windspeed, y = yhat)
) +
  geom_line() +
  labs(
    title = "PDP - Wind Speed",
    x = "Wind Speed",
    y = "Predicted Bike Count"
  ) +
  theme_minimal()

# ------------------------------------------
# Show plots
# ------------------------------------------

print(plot_days)
print(plot_temp)
print(plot_hum)
print(plot_wind)

# ------------------------------------------
# Save figures
# ------------------------------------------

ggsave(
  "figures/pdp_days.png",
  plot_days,
  width = 6,
  height = 4
)

ggsave(
  "figures/pdp_temp.png",
  plot_temp,
  width = 6,
  height = 4
)

ggsave(
  "figures/pdp_hum.png",
  plot_hum,
  width = 6,
  height = 4
)

ggsave(
  "figures/pdp_wind.png",
  plot_wind,
  width = 6,
  height = 4
)

cat("Exercise 1 completed successfully!\n")