# ==========================================
# EXERCISE 2 - 2D PDP BIKE RENTALS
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

# ------------------------------------------
# Prepare data
# ------------------------------------------

bike_model_data <- bike_data %>%
  select(
    season,
    yr,
    mnth,
    holiday,
    weekday,
    workingday,
    weathersit,
    temp,
    hum,
    windspeed,
    cnt
  )

# ------------------------------------------
# Train Random Forest model
# ------------------------------------------

set.seed(123)

rf_model <- randomForest(
  cnt ~ .,
  data = bike_model_data,
  ntree = 300
)

print(rf_model)

# ------------------------------------------
# Random sample (required by exercise)
# ------------------------------------------

set.seed(123)

sample_data <- bike_model_data %>%
  sample_n(300)

# ------------------------------------------
# Generate 2D Partial Dependence Plot
# humidity + temperature
# ------------------------------------------

pdp_2d <- partial(
  rf_model,
  pred.var = c("temp", "hum"),
  train = sample_data,
  grid.resolution = 30
)

# ------------------------------------------
# Main heatmap using geom_tile()
# ------------------------------------------

heatmap_plot <- ggplot(
  pdp_2d,
  aes(
    x = temp,
    y = hum,
    fill = yhat
  )
) +
  geom_tile(
    width = 0.03,
    height = 0.03
  ) +
  labs(
    title = "2D PDP: Temperature and Humidity",
    x = "Temperature",
    y = "Humidity",
    fill = "Predicted\nBike Count"
  ) +
  theme_minimal()

# ------------------------------------------
# Density distribution
# ------------------------------------------

density_temp <- ggplot(
  sample_data,
  aes(x = temp)
) +
  geom_density() +
  labs(
    title = "Temperature Density"
  ) +
  theme_minimal()

density_hum <- ggplot(
  sample_data,
  aes(x = hum)
) +
  geom_density() +
  labs(
    title = "Humidity Density"
  ) +
  theme_minimal()

# ------------------------------------------
# Show plots
# ------------------------------------------

print(heatmap_plot)
print(density_temp)
print(density_hum)

# ------------------------------------------
# Save figures
# ------------------------------------------

ggsave(
  "figures/exercise2_heatmap.png",
  heatmap_plot,
  width = 8,
  height = 6
)

ggsave(
  "figures/exercise2_density_temp.png",
  density_temp,
  width = 6,
  height = 4
)

ggsave(
  "figures/exercise2_density_hum.png",
  density_hum,
  width = 6,
  height = 4
)
