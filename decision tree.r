# Load necessary libraries
library(ggplot2)
library(dplyr)
library(caret)
library(rpart)
library(rpart.plot)

# Load the dataset
data <- read.csv(file.choose())

# Display the first few rows of the dataset
head(data)

# Check for missing values
sum(is.na(data))

# Split the dataset into features and target variable
X <- data %>% select(-Outcome)
y <- data$Outcome

# Normalize the features
X_scaled <- scale(X)

# Combine scaled features with the target variable
data_scaled <- data.frame(X_scaled, Outcome = y)

# Split the dataset into training and testing sets
set.seed(42)
train_index <- createDataPartition(data_scaled$Outcome, p = 0.8, list = FALSE)
train_data <- data_scaled[train_index, ]
test_data <- data_scaled[-train_index, ]

# Build the Decision Tree model
decision_tree_model <- rpart(Outcome ~ ., data = train_data, method = "class")

# Plot the Decision Tree
rpart.plot(decision_tree_model, type = 1, extra = 104, fallen.leaves = TRUE,
           main = "Decision Tree for Diabetes Prediction")

# Evaluate the model on test data
predictions <- predict(decision_tree_model, newdata = test_data, type = "class")
confusion_matrix <- confusionMatrix(factor(predictions), factor(test_data$Outcome))
print(confusion_matrix)

# Feature importance plot
importance <- decision_tree_model$variable.importance
importance_df <- data.frame(Feature = names(importance), Importance = importance)

ggplot(importance_df, aes(x = reorder(Feature, Importance), y = Importance)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Feature Importance from Decision Tree",
       x = "Features",
       y = "Importance") +
  theme_minimal()

# Scatter plot of Glucose vs BMI colored by Outcome in test set
test_data$Outcome <- factor(test_data$Outcome) # Ensure Outcome is a factor for color mapping

ggplot(test_data, aes(x = X_scaled[, "Glucose"], y = X_scaled[, "BMI"], color = Outcome)) +
  geom_point(alpha = 0.7) +
  labs(title = "Glucose vs BMI colored by Outcome",
       x = "Glucose Level (scaled)",
       y = "BMI (scaled)",
       color = "Outcome") +
  theme_minimal()