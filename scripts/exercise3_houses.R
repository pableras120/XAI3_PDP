# ==========================================
# EXERCISE 3 - HOUSE PRICE PDP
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

house_data <- read.csv("kc_house_data.csv")

# Check structure
str(house_data)

# ------------------------------------------
# Select required variables
# ------------------------------------------

house_model_data <- house_data %>%
  select(
    price,
    bedrooms,
    bathrooms,
    sqft_living,
    sqft_lot,
    floors,
    yr_built
  )

# Remove missing values
house_model_data <- na.omit(house_model_data)

# ------------------------------------------
# Train Random Forest model
# ------------------------------------------

set.seed(123)

rf_house_model <- randomForest(
  price ~ .,
  data = house_model_data,
  ntree = 300
)

print(rf_house_model)

# ------------------------------------------
# Random sample for PDP
# (required by exercise)
# ------------------------------------------

set.seed(123)

sample_house <- house_model_data %>%
  sample_n(1000)

# ------------------------------------------
# Generate PDPs
# ------------------------------------------

pdp_bedrooms <- partial(
  rf_house_model,
  pred.var = "bedrooms",
  train = sample_house
)

pdp_bathrooms <- partial(
  rf_house_model,
  pred.var = "bathrooms",
  train = sample_house
)

pdp_sqft <- partial(
  rf_house_model,
  pred.var = "sqft_living",
  train = sample_house
)

pdp_floors <- partial(
  rf_house_model,
  pred.var = "floors",
  train = sample_house
)

# ------------------------------------------
# Create plots
# ------------------------------------------

plot_bedrooms <- ggplot(
  pdp_bedrooms,
  aes(x = bedrooms, y = yhat)
) +
  geom_line() +
  labs(
    title = "PDP - Bedrooms",
    x = "Bedrooms",
    y = "Predicted House Price"
  ) +
  theme_minimal()

plot_bathrooms <- ggplot(
  pdp_bathrooms,
  aes(x = bathrooms, y = yhat)
) +
  geom_line() +
  labs(
    title = "PDP - Bathrooms",
    x = "Bathrooms",
    y = "Predicted House Price"
  ) +
  theme_minimal()

plot_sqft <- ggplot(
  pdp_sqft,
  aes(x = sqft_living, y = yhat)
) +
  geom_line() +
  labs(
    title = "PDP - Sqft Living",
    x = "Sqft Living",
    y = "Predicted House Price"
  ) +
  theme_minimal()

plot_floors <- ggplot(
  pdp_floors,
  aes(x = floors, y = yhat)
) +
  geom_line() +
  labs(
    title = "PDP - Floors",
    x = "Floors",
    y = "Predicted House Price"
  ) +
  theme_minimal()

# ------------------------------------------
# Show plots
# ------------------------------------------

print(plot_bedrooms)
print(plot_bathrooms)
print(plot_sqft)
print(plot_floors)

# ------------------------------------------
# Save figures
# ------------------------------------------

ggsave(
  "figures/pdp_bedrooms.png",
  plot_bedrooms,
  width = 6,
  height = 4
)

ggsave(
  "figures/pdp_bathrooms.png",
  plot_bathrooms,
  width = 6,
  height = 4
)

ggsave(
  "figures/pdp_sqft_living.png",
  plot_sqft,
  width = 6,
  height = 4
)

ggsave(
  "figures/pdp_floors.png",
  plot_floors,
  width = 6,
  height = 4
)

cat("Exercise 3 completed successfully!\n")