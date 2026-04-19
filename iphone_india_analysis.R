# =============================================================================
# iPhone India Market Analysis
# Author : Muhammad Shafay Rafqiue
# Description: End-to-end analysis of iPhone pricing and sales patterns in
#              India — covering data cleaning, exploratory analysis,
#              regression modelling, and classification modelling.
# =============================================================================


# ── 0. Install & Load Packages ───────────────────────────────────────────────

packages <- c(
  "janitor", "openxlsx",
  "tidyverse", "lubridate", "ggplot2",
  "caret", "glmnet", "lmtest", "car",
  "rpart", "rpart.plot",
  "randomForest", "pROC"
)

installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed])

library(janitor)
library(openxlsx)
library(tidyverse)
library(lubridate)
library(ggplot2)
library(caret)
library(glmnet)
library(lmtest)
library(car)
library(rpart)
library(rpart.plot)
library(randomForest)
library(pROC)


# ── 1. Data Loading ──────────────────────────────────────────────────────────

df <- read.csv("iphone_india_full.csv")


# ── 2. Data Cleaning ─────────────────────────────────────────────────────────

# Standardise column names
df <- clean_names(df)

# Overview
nrow(df); ncol(df)
names(df)
str(df)

# Check missing values
colSums(is.na(df))

# Remove duplicate rows
df <- df[!duplicated(df), ]

# Handle missing values
df$units_sold[is.na(df$units_sold)] <- mean(df$units_sold, na.rm = TRUE)

# Fix data types — numeric
df$price_inr  <- as.numeric(df$price_inr)
df$rating     <- as.numeric(df$rating)
df$ram_gb     <- as.numeric(df$ram_gb)

# Fix data types — factors
df$variant_name <- as.factor(df$variant_name)
df$chipset      <- as.factor(df$chipset)
df$os_version   <- as.factor(df$os_version)

# Quick summary statistics
mean(df$price_inr,                       na.rm = TRUE)
median(df$profit_margin_percent,         na.rm = TRUE)
mean(df$reviews_count,                   na.rm = TRUE)
median(df$customer_satisfaction_percent, na.rm = TRUE)

# Save cleaned dataset
write.csv(df, "iphone1.0_cleaned.csv", row.names = FALSE)


# ── 3. Exploratory Data Analysis & Visualisation ─────────────────────────────

iphone <- read.csv("iphone1.0_cleaned.csv")

# Parse dates and extract time features
iphone <- iphone |>
  mutate(
    sale_date = ym(sale_date),
    year      = year(sale_date),
    month     = month(sale_date, label = TRUE)
  )

# Price distribution
ggplot(iphone, aes(x = price_inr)) +
  geom_histogram(binwidth = 5000, color = "black", fill = "steelblue") +
  labs(title = "Distribution of iPhone Prices", x = "Price (INR)", y = "Count") +
  theme_minimal()

# Units sold distribution
ggplot(iphone, aes(x = units_sold)) +
  geom_histogram(binwidth = 10, color = "yellow", fill = "purple") +
  labs(title = "Distribution of Units Sold", x = "Quantity Sold", y = "Count") +
  theme_minimal()

# Price by region
ggplot(iphone, aes(x = region, y = price_inr, fill = region)) +
  geom_boxplot(alpha = 0.9, outlier.alpha = 0.65) +
  labs(title = "iPhone Price Distribution Across Regions", x = "Region", y = "Price (INR)") +
  theme_minimal() +
  theme(legend.position = "none")

# Price by model
ggplot(iphone, aes(x = model_name, y = price_inr, fill = model_name)) +
  geom_boxplot(alpha = 0.9, outlier.alpha = 0.3) +
  labs(title = "Price Variation Across iPhone Models", x = "Model", y = "Price (INR)") +
  theme_minimal() +
  theme(legend.position = "none")

# Price vs units sold
ggplot(iphone, aes(x = price_inr, y = units_sold)) +
  geom_point(alpha = 0.2, color = "violet") +
  labs(title = "Relationship Between Price and Sales Quantity",
       x = "Price (INR)", y = "Sales Quantity") +
  theme_minimal()

# Rating vs price
ggplot(iphone, aes(x = rating, y = price_inr)) +
  geom_point(alpha = 0.7, color = "lightblue") +
  labs(title = "Price vs Customer Rating", x = "Rating", y = "Price (INR)") +
  theme_minimal()

# Total sales over time
iphone |>
  group_by(sale_date) |>
  summarise(total_sales = sum(units_sold)) |>
  ggplot(aes(x = sale_date, y = total_sales)) +
  geom_line(linewidth = 1.1, color = "seagreen") +
  labs(title = "Total iPhone Sales Over Time", x = "Date", y = "Total Sales") +
  theme_minimal()

# Average revenue over time
iphone |>
  group_by(sale_date) |>
  summarise(avg_revenue_per_unit = mean(avg_revenue_per_unit)) |>
  ggplot(aes(x = sale_date, y = avg_revenue_per_unit)) +
  geom_line(linewidth = 1.1, color = "darkred") +
  labs(title = "Average Revenue Trend Over Time", x = "Date", y = "Avg Revenue (INR)") +
  theme_minimal()

# Revenue over time by product
iphone |>
  group_by(sale_date, model_id) |>
  summarise(DailyRevenue = sum(revenue_inr), .groups = "drop") |>
  ggplot(aes(x = sale_date, y = DailyRevenue, color = model_id)) +
  geom_line(linewidth = 1) +
  labs(title = "Revenue Over Time by Product",
       x = "Date", y = "Daily Revenue (INR)") +
  theme_minimal()

# Monthly seasonality
iphone |>
  group_by(month) |>
  summarise(units_sold = mean(units_sold)) |>
  ggplot(aes(x = month, y = units_sold, group = 1)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  labs(title = "Monthly Seasonality in Sales", x = "Month", y = "Average Sales") +
  theme_minimal()

# Price vs sales by region (faceted)
ggplot(iphone, aes(x = price_inr, y = units_sold)) +
  geom_point(alpha = 0.6) +
  facet_wrap(~ region) +
  labs(title = "Price vs Sales by Region", x = "Price (INR)", y = "Sales Quantity") +
  theme_minimal()


# ── 4. Train / Test Split ────────────────────────────────────────────────────

set.seed(123)

# Split 80/20 for regression (predicting price_inr)
index      <- createDataPartition(df$price_inr, p = 0.80, list = FALSE)
train_data <- df[index, ]
test_data  <- df[-index, ]

summary(train_data$price_inr)
summary(test_data$price_inr)


# ── 5. Regression Modelling — Predicting iPhone Price ────────────────────────

reg_formula <- price_inr ~
  storage_gb + ram_gb + battery_mah + camera_mp + display_inches +
  rating + reviews_count + customer_satisfaction_percent +
  units_sold + discount_percent + return_rate + profit_margin_percent +
  avg_revenue_per_unit + year

# 5a. GLM (Gaussian — equivalent to OLS with diagnostics)
glm_model <- glm(
  price_inr ~ storage_gb + ram_gb + battery_mah +
    camera_mp + display_inches +
    rating + reviews_count + year,
  data   = train_data,
  family = gaussian(link = "identity")
)
summary(glm_model)

glm_train_pred <- predict(glm_model, newdata = train_data, type = "response")
glm_test_pred  <- predict(glm_model, newdata = test_data,  type = "response")

glm_train_perf <- postResample(pred = glm_train_pred, obs = train_data$price_inr)
glm_test_perf  <- postResample(pred = glm_test_pred,  obs = test_data$price_inr)

glm_train_perf
glm_test_perf

# Diagnostic plots
par(mfrow = c(2, 2)); plot(glm_model); par(mfrow = c(1, 1))

glm_resid <- residuals(glm_model)
qqnorm(glm_resid); qqline(glm_resid, col = "red")
hist(glm_resid, breaks = 30, main = "Histogram of GLM Residuals")
bptest(glm_model)   # Breusch-Pagan heteroscedasticity test
vif(glm_model)      # Variance Inflation Factors

# 5b. Ridge / Lasso (glmnet via caret)
ctrl <- trainControl(method = "cv", number = 5)

glmnet_model <- train(
  reg_formula,
  data       = train_data,
  method     = "glmnet",
  trControl  = ctrl,
  tuneLength = 10
)
glmnet_model$bestTune
plot(glmnet_model)

glmnet_train_pred <- predict(glmnet_model, newdata = train_data)
glmnet_test_pred  <- predict(glmnet_model, newdata = test_data)

glmnet_train_perf <- postResample(pred = glmnet_train_pred, obs = train_data$price_inr)
glmnet_test_perf  <- postResample(pred = glmnet_test_pred,  obs = test_data$price_inr)

glmnet_train_perf
glmnet_test_perf

# Model comparison table
lm_train_perf <- glm_train_perf   # alias for clarity
lm_test_perf  <- glm_test_perf

model_perf <- data.frame(
  Model = c(
    "GLM (Gaussian) - Train", "GLM (Gaussian) - Test",
    "Ridge/Lasso (glmnet) - Train", "Ridge/Lasso (glmnet) - Test"
  ),
  RMSE     = c(lm_train_perf["RMSE"],     lm_test_perf["RMSE"],
               glmnet_train_perf["RMSE"],  glmnet_test_perf["RMSE"]),
  Rsquared = c(lm_train_perf["Rsquared"], lm_test_perf["Rsquared"],
               glmnet_train_perf["Rsquared"], glmnet_test_perf["Rsquared"]),
  MAE      = c(lm_train_perf["MAE"],      lm_test_perf["MAE"],
               glmnet_train_perf["MAE"],   glmnet_test_perf["MAE"])
)
print(model_perf)


# ── 6. Classification Modelling — Predicting Price Class (High / Low) ────────

# Create binary target: High if above median price, else Low
df <- as.data.frame(df)
df$price_class <- ifelse(
  df$price_inr > median(df$price_inr, na.rm = TRUE), "High", "Low"
)
df$price_class <- factor(df$price_class, levels = c("Low", "High"))
table(df$price_class)

# Re-split with classification target
set.seed(123)
index      <- createDataPartition(df$price_class, p = 0.80, list = FALSE)
train_data <- as.data.frame(df[index, ])
test_data  <- as.data.frame(df[-index, ])

train_data$price_class <- factor(train_data$price_class, levels = c("Low", "High"))
test_data$price_class  <- factor(test_data$price_class,  levels = c("Low", "High"))
table(train_data$price_class)

clf_formula <- price_class ~
  units_sold + discount_percent + return_rate + profit_margin_percent +
  storage_gb + ram_gb + battery_mah + camera_mp + display_inches +
  rating + reviews_count + customer_satisfaction_percent +
  avg_revenue_per_unit + cumulative_sales_model +
  region + channel + model_name

# 6a. Logistic Regression
model_log <- glm(clf_formula, data = train_data, family = binomial())
summary(model_log)

log_prob <- predict(model_log, newdata = test_data, type = "response")
log_pred <- factor(ifelse(log_prob > 0.5, "High", "Low"), levels = c("Low", "High"))
confusionMatrix(log_pred, test_data$price_class)

# 6b. Decision Tree
tree_model <- rpart(
  clf_formula,
  data    = train_data,
  method  = "class",
  control = rpart.control(cp = 0.01, minsplit = 20)
)
rpart.plot(tree_model)

tree_prob <- predict(tree_model, newdata = test_data, type = "prob")[, "High"]
tree_pred <- factor(ifelse(tree_prob > 0.5, "High", "Low"), levels = c("Low", "High"))
confusionMatrix(tree_pred, test_data$price_class)

# 6c. Random Forest
rf_vars <- c(
  "price_class",
  "units_sold", "discount_percent", "return_rate", "profit_margin_percent",
  "storage_gb", "ram_gb", "battery_mah", "camera_mp", "display_inches",
  "rating", "reviews_count", "customer_satisfaction_percent",
  "avg_revenue_per_unit", "cumulative_sales_model",
  "region", "channel", "model_name"
)

rf_train <- train_data[, rf_vars]
rf_test  <- test_data[,  rf_vars]

# Convert character columns to factors
char_cols <- sapply(rf_train, is.character)
rf_train[, char_cols] <- lapply(rf_train[, char_cols, drop = FALSE], factor)
rf_test[,  char_cols] <- lapply(rf_test[,  char_cols, drop = FALSE], factor)

rf_train <- na.omit(rf_train)
rf_test  <- na.omit(rf_test)

set.seed(123)
rf_model <- randomForest(
  price_class ~ .,
  data       = rf_train,
  ntree      = 200,
  importance = TRUE
)
print(rf_model)

rf_pred <- factor(
  predict(rf_model, newdata = rf_test, type = "class"),
  levels = c("Low", "High")
)
confusionMatrix(rf_pred, rf_test$price_class)

# Variable importance plot
varImpPlot(rf_model, main = "Random Forest — Variable Importance")
