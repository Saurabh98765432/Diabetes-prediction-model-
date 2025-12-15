# Load necessary libraries
library(ggplot2)
library(dplyr)
library(caret)

# Load the dataset
data <- read.csv(file.choose())

# Display the first few rows of the dataset
head(data)

# Select relevant features for clustering (excluding the Outcome variable)
features <- data %>% select(-Outcome)

# Normalize the features
features_scaled <- scale(features)

# Set seed for reproducibility
set.seed(42)

# Determine optimal number of clusters using the Elbow method
wss <- numeric(10)  # Within-cluster sum of squares
for (k in 1:10) {
  kmeans_model <- kmeans(features_scaled, centers = k, nstart = 20)
  wss[k] <- kmeans_model$tot.withinss
}

# Plot the Elbow method results
ggplot(data.frame(k = 1:10, wss = wss), aes(x = k, y = wss)) +
  geom_line() +
  geom_point() +
  labs(title = "Elbow Method for Optimal k",
       x = "Number of Clusters (k)",
       y = "Total Within-Cluster Sum of Squares") +
  theme_minimal()

# Fit K-means model with optimal number of clusters (let's say k=3 from elbow method)
optimal_k <- 3
kmeans_model <- kmeans(features_scaled, centers = optimal_k, nstart = 20)

# Add cluster assignments to the original data
data$Cluster <- as.factor(kmeans_model$cluster)

# Visualize the clusters using a scatter plot of two features (e.g., Glucose vs BMI)
ggplot(data, aes(x = Glucose, y = BMI, color = Cluster)) +
  geom_point(alpha = 0.7) +
  labs(title = "K-means Clustering: Glucose vs BMI",
       x = "Glucose Level",
       y = "BMI",
       color = "Cluster") +
  theme_minimal()

# Visualize cluster centers
cluster_centers <- as.data.frame(kmeans_model$centers)
cluster_centers <- cbind(cluster_centers, Cluster = paste("Cluster", 1:optimal_k))

ggplot(cluster_centers, aes(x = Glucose, y = BMI, label = Cluster)) +
  geom_point(color = "red", size = 5) +
  geom_text(vjust = -1) +
  labs(title = "Cluster Centers",
       x = "Glucose Level",
       y = "BMI") +
  theme_minimal()

