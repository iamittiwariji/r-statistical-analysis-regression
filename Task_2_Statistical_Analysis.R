# Load required libraries
install.packages("glmnet")
library(tidyverse)    # For data manipulation and visualization
library(ggplot2)      # For plotting
library(readxl)       # To read Excel files
library(dplyr)        # For data manipulation

library(glmnet)  # For ridge regression
library(caret)   # For model evaluation and preprocessing
library(corrplot)

# Load the dataset
data <- read_excel("concrete compressive strength.xlsx")

# View the structure and first few rows of the dataset
str(data)
head(data)

# Summary of the dataset
summary(data)



# Descriptive statistics
descriptive_stats <- data %>%
  summarise(
    Cement_mean = mean(`Cement (component 1)(kg in a m^3 mixture)`, na.rm = TRUE),
    Cement_sd = sd(`Cement (component 1)(kg in a m^3 mixture)`, na.rm = TRUE),
    Water_mean = mean(`Water  (component 4)(kg in a m^3 mixture)`, na.rm = TRUE),
    Water_sd = sd(`Water  (component 4)(kg in a m^3 mixture)`, na.rm = TRUE),
    Strength_mean = mean(`Concrete compressive strength(MPa, megapascals)`, na.rm = TRUE),
    Strength_sd = sd(`Concrete compressive strength(MPa, megapascals)`, na.rm = TRUE)
  )
print(descriptive_stats)

#Histogram of Compressive Strength

ggplot(data, aes(x = `Concrete compressive strength(MPa, megapascals)`)) +
  geom_histogram(binwidth = 5, fill = "blue", color = "black", alpha = 0.7) +
  labs(
    title = "Distribution of Concrete Compressive Strength",
    x = "Compressive Strength (MPa)",
    y = "Frequency"
  )
#Boxplot of Compressive Strength by Concrete Category
ggplot(data, aes(x = `Concrete Category`, y = `Concrete compressive strength(MPa, megapascals)`)) +
  geom_boxplot(fill = "lightblue") +
  labs(
    title = "Concrete Compressive Strength by Category",
    x = "Concrete Category",
    y = "Compressive Strength (MPa)"
  )

#Scatterplot: Cement vs. Compressive Strength
ggplot(data, aes(x = `Cement (component 1)(kg in a m^3 mixture)`, y = `Concrete compressive strength(MPa, megapascals)`)) +
  geom_point(color = "darkblue", alpha = 0.7) +
  labs(
    title = "Relationship Between Cement Content and Compressive Strength",
    x = "Cement (kg)",
    y = "Compressive Strength (MPa)"
  )

#Scatterplot: Water vs. Compressive Strength

ggplot(data, aes(x = `Water  (component 4)(kg in a m^3 mixture)`, y = `Concrete compressive strength(MPa, megapascals)`)) +
  geom_point(color = "darkgreen", alpha = 0.7) +
  labs(
    title = "Relationship Between Water Content and Compressive Strength",
    x = "Water (kg)",
    y = "Compressive Strength (MPa)"
  )
#Boxplot: Fly Ash Impact on Compressive Strength
ggplot(data, aes(x = as.factor(`Contains Fly Ash`), y = `Concrete compressive strength(MPa, megapascals)`)) +
  geom_boxplot(fill = "lightgreen") +
  labs(
    title = "Impact of Fly Ash on Compressive Strength",
    x = "Contains Fly Ash (0 = No, 1 = Yes)",
    y = "Compressive Strength (MPa)"
  )


# Select only numeric columns
numeric_data <- data %>% select_if(is.numeric)

# Check the first few rows of numerical data
head(numeric_data)

# Compute correlation matrix
cor_matrix <- cor(numeric_data, use = "complete.obs")  # Use complete.obs to handle missing values

# Print the correlation matrix
print(cor_matrix)

# Plot the correlation matrix
corrplot(cor_matrix, method = "color", type = "upper", tl.cex = 0.8, addCoef.col = "black",
         title = "Correlation Matrix of Concrete Variables", mar = c(0, 0, 2, 0))


# Identify strong correlations 
strong_correlations <- cor_matrix[cor_matrix > 0.7 | cor_matrix < -0.7 & cor_matrix != 1]
print(strong_correlations)


#Applying Ridge Regression to Improve Accuracy

# Prepare predictors (X) and response (Y)
x <- model.matrix(`Concrete compressive strength(MPa, megapascals)` ~ . - 1, data = data)
y <- data$`Concrete compressive strength(MPa, megapascals)`

# Fit ridge regression model
ridge_model <- glmnet(x, y, alpha = 0)

# Plot ridge regression coefficients
plot(ridge_model, xvar = "lambda", label = TRUE)


# Perform cross-validation
set.seed(123)  # For reproducibility
cv_ridge <- cv.glmnet(x, y, alpha = 0)

# Plot cross-validation results
plot(cv_ridge)

# Optimal lambda value
optimal_lambda <- cv_ridge$lambda.min
cat("Optimal Lambda:", optimal_lambda, "\n")

# Refit ridge regression model using optimal lambda
ridge_final <- glmnet(x, y, alpha = 0, lambda = optimal_lambda)

# Coefficients of the final model
coef(ridge_final)


# Create training and testing datasets
set.seed(123)  # For reproducibility
train_indices <- createDataPartition(y, p = 0.8, list = FALSE)
train_x <- x[train_indices, ]
train_y <- y[train_indices]
test_x <- x[-train_indices, ]
test_y <- y[-train_indices]

# Fit ridge regression on training data
ridge_train <- glmnet(train_x, train_y, alpha = 0, lambda = optimal_lambda)

# Predict on test data
predictions <- predict(ridge_train, s = optimal_lambda, newx = test_x)

# Evaluate performance
mse <- mean((test_y - predictions)^2)  # Mean Squared Error
rmse <- sqrt(mse)                      # Root Mean Squared Error
cat("Test RMSE:", rmse, "\n")

# Perform t-test for Fly Ash effect
t_test_result <- t.test(`Concrete compressive strength(MPa, megapascals)` ~ `Contains Fly Ash`, data = data)

# Display results
print(t_test_result)

# Perform t-test for Concrete Category
category_test_result <- t.test(`Concrete compressive strength(MPa, megapascals)` ~ `Concrete Category`, data = data)

# Display results
print(category_test_result)

# Perform correlation test for Age and Compressive Strength
cor_test_result <- cor.test(data$`Age (day)`, data$`Concrete compressive strength(MPa, megapascals)`)

# Display results
print(cor_test_result)

print("we")

# Fit a linear regression model for Water content
water_model <- lm(`Concrete compressive strength(MPa, megapascals)` ~ `Water  (component 4)(kg in a m^3 mixture)`, data = data)

# Display summary of the model
summary(water_model)

