# Load necessary libraries
library(ggplot2)
library(dplyr)
library(caret)
library(nnet)

# Load the dataset
data <- read.csv(file.choose())
View(data)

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

# Build the ANN model
model <- nnet(Outcome ~ ., data = train_data, size = 5, maxit = 200, linout = TRUE)

# Evaluate the model on test data
predictions <- predict(model, newdata = test_data)
predicted_classes <- ifelse(predictions > 0.5, 1, 0)

# Confusion matrix
confusionMatrix(factor(predicted_classes), factor(test_data$Outcome))

# Plotting training and validation results
plot(model)

# Scatter plot of Glucose vs BMI colored by Outcome
ggplot(data, aes(x = Glucose, y = BMI, color = factor(Outcome))) +
  geom_point(alpha = 0.7) +
  labs(title = "Glucose vs BMI colored by Outcome",
       x = "Glucose Level",
       y = "BMI",
       color = "Outcome") +
  theme_minimal()


