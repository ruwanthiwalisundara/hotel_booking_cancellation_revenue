# Member 5 - Regression and Model Tuning
# Hotel Booking Cancellation and Revenue Optimisation

# Load required libraries
library(dplyr)
# library(ggplot2)

# Load training and testing datasets
train_data <- readRDS("train_data.rds")
test_data <- readRDS("test_data.rds")

# Check dataset structure
dim(train_data)
dim(test_data)
str(train_data)

# Examine the target variable
summary(train_data$adr)
sum(is.na(train_data$adr))

# Preliminary regression model
model1 <- lm(adr ~ lead_time + total_guests,
             data = train_data)

summary(model1)

# Extended multiple linear regression model

model2 <- lm(adr ~ hotel + lead_time +
               total_nights + total_guests +
               arrival_date_month + market_segment +
               reserved_room_type + customer_type + meal,
             data = train_data)

print(summary(model2))



# Generate predictions
pred1 <- predict(model1, newdata = test_data)
pred2 <- predict(model2, newdata = test_data)


# Calculate MAE
mae1 <- mean(abs(test_data$adr - pred1))
mae2 <- mean(abs(test_data$adr - pred2))

print(mae1)
print(mae2)


# Calculate RMSE
rmse1 <- sqrt(mean((test_data$adr - pred1)^2))
rmse2 <- sqrt(mean((test_data$adr - pred2)^2))

print(rmse1)
print(rmse2)

# Calculate test R-squared
sst <- sum((test_data$adr - mean(test_data$adr))^2)

r2_1 <- 1 - sum((test_data$adr - pred1)^2) / sst
r2_2 <- 1 - sum((test_data$adr - pred2)^2) / sst

print(r2_1)
print(r2_2)

# Model improvement and tuning

set.seed(123)

# Create training-validation split
train_index <- sample(
  seq_len(nrow(train_data)),
  size = floor(0.8 * nrow(train_data))
)

tuning_train <- train_data[train_index, ]
validation_data <- train_data[-train_index, ]

# Verify dataset sizes
print(dim(tuning_train))

# Train Model 2 on the tuning dataset
model2_val <- update(model2, data = tuning_train)

# Generate validation predictions
val_pred2 <- predict(model2_val,
                     newdata = validation_data)

# Calculate validation RMSE
val_rmse2 <- sqrt(mean(
  (validation_data$adr - val_pred2)^2
))

print(val_rmse2)
print(dim(validation_data))

# Create improved regression model with interaction
model3_val <- update(model2_val,
                     . ~ . + hotel:arrival_date_month)
# Model 3 validation predictions
val_pred3 <- predict(model3_val,
                     newdata = validation_data)

# Model 3 validation RMSE
val_rmse3 <- sqrt(mean(
  (validation_data$adr - val_pred3)^2
))

# Compare validation results
print(val_rmse2)
print(val_rmse3)

# Train the selected final model
final_model <- update(model3_val, data = train_data)

# Generate final test predictions
final_pred <- predict(final_model,
                      newdata = test_data)

# Check missing predictions
print(sum(is.na(final_pred)))

# Final model evaluation

final_mae <- mean(abs(test_data$adr - final_pred))

final_rmse <- sqrt(mean(
  (test_data$adr - final_pred)^2
))

final_r2 <- 1 - sum(
  (test_data$adr - final_pred)^2
) / sst

print(final_mae)
print(final_rmse)
print(final_r2)


# Actual vs Predicted ADR
plot(test_data$adr, final_pred,
     main = "Actual vs Predicted Hotel Room Rates",
     xlab = "Actual ADR",
     ylab = "Predicted ADR",
     col = rgb(0.1, 0.4, 0.7, 0.2),
     pch = 16,
     cex = 0.5)

abline(a = 0, b = 1,
       col = "red",
       lwd = 2,
       lty = 2)


# Graph 2 - Residual Plot

final_residuals <- test_data$adr - final_pred

plot(final_pred, final_residuals,
     main = "Residual Plot - Final Regression Model",
     xlab = "Predicted ADR",
     ylab = "Residuals",
     col = rgb(0.1, 0.4, 0.7, 0.2),
     pch = 16,
     cex = 0.5)

abline(h = 0,
       col = "red",
       lwd = 2,
       lty = 2)

# Graph 3 - Model Performance Comparison

rmse_values <- c(rmse1, rmse2, final_rmse)

bar_positions <- barplot(
  rmse_values,
  names.arg = c("Model 1", "Model 2", "Model 3"),
  col = c("#94A3B8", "#3B82F6", "#16A34A"),
  main = "RMSE Comparison of Regression Models",
  ylab = "RMSE",
  ylim = c(0, max(rmse_values) * 1.2)
)

text(bar_positions,
     rmse_values,
     labels = round(rmse_values, 2),
     pos = 3)


# Graph 4 - Residual Distribution

hist(final_residuals,
     breaks = 40,
     col = "#4682B4",
     border = "white",
     main = "Distribution of Prediction Errors",
     xlab = "Residuals",
     ylab = "Frequency")

abline(v = 0,
       col = "red",
       lwd = 2,
       lty = 2)


# Final model diagnostic checks

print(sum(final_pred < 0))
print(min(final_pred))
print(mean(final_residuals))
print(sum(test_data$adr == 0))

# Export model evaluation results

model_results <- data.frame(
  Model = c("Model 1", "Model 2", "Model 3"),
  MAE = c(mae1, mae2, final_mae),
  RMSE = c(rmse1, rmse2, final_rmse),
  R_squared = c(r2_1, r2_2, final_r2)
)

print(model_results)

write.csv(model_results,
          "member5_outputs/model_comparison.csv",
          row.names = FALSE)

dir.create("member5_outputs", showWarnings = FALSE)