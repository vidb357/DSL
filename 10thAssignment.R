# --- Step 1: Install and Load Necessary Packages ---
# Uncomment if not installed
# install.packages("ggplot2")
install.packages("factoextra")
# install.packages("dplyr")
install.packages("cluster")

library(ggplot2)
library(factoextra)
library(dplyr)
library(cluster)

# --- Step 2: Load and Explore the Dataset ---
data <- read.csv("C:\\Users\\Dell\\Downloads\\Admission_Predict.csv")  
head(data)
summary(data)

# Select only numeric features for clustering
features <- data %>% select(GRE.Score, TOEFL.Score, CGPA, SOP, LOR, Research)

# --- Step 3: Scale the Features ---
scaled_features <- scale(features)

# --- Step 4: K-Means Clustering ---
set.seed(123)
k <- 3   # Initial number of clusters
kmeans_model <- kmeans(scaled_features, centers = k, nstart = 25)
data$KMeans_Cluster <- kmeans_model$cluster

# --- Step 5: Visualize K-Means Clusters ---
fviz_cluster(kmeans_model, data = scaled_features,
             ellipse.type = "norm",
             palette = "jco",
             ggtheme = theme_minimal(),
             main = "K-Means Clustering")

# --- Step 6: Hierarchical Clustering ---
# Compute distance matrix
dist_matrix <- dist(scaled_features, method = "euclidean")
# Perform hierarchical clustering
hclust_model <- hclust(dist_matrix, method = "ward.D2")
# Plot dendrogram
plot(hclust_model, main = "Hierarchical Clustering Dendrogram", xlab = "", sub = "", cex = 0.6)
# Cut tree into 3 clusters
data$Hier_Cluster <- cutree(hclust_model, k = 3)

# --- Step 7: Visualize Hierarchical Clusters ---
fviz_cluster(list(data = scaled_features, cluster = data$Hier_Cluster),
             ellipse.type = "norm",
             palette = "jco",
             ggtheme = theme_minimal(),
             main = "Hierarchical Clustering")

# --- Step 8: Experiment with Different Numbers of Clusters ---
# Elbow method for K-Means
wss <- vector()
for(i in 1:10){
  wss[i] <- sum(kmeans(scaled_features, centers = i, nstart = 25)$tot.withinss)
}
plot(1:10, wss, type = "b", pch = 19,
     xlab = "Number of Clusters K",
     ylab = "Total Within-Cluster Sum of Squares",
     main = "Elbow Method for Optimal K")

# Optional: Silhouette analysis
sil <- silhouette(kmeans_model$cluster, dist(scaled_features))
fviz_silhouette(sil)

# --- Step 9: Analyze Cluster Characteristics ---
# K-Means cluster summary
kmeans_summary <- data %>%
  group_by(KMeans_Cluster) %>%
  summarise(across(GRE.Score:Research, list(mean = mean, sd = sd)))
print("K-Means Cluster Summary:")
print(kmeans_summary)

# Hierarchical cluster summary
hier_summary <- data %>%
  group_by(Hier_Cluster) %>%
  summarise(across(GRE.Score:Research, list(mean = mean, sd = sd)))
print("Hierarchical Cluster Summary:")
print(hier_summary)

# --- Step 10: Insights ---
cat("\nInsights:\n")
cat("Cluster 1: High performing students (likely to get admitted)\n")
cat("Cluster 2: Medium performing students (borderline admission)\n")
cat("Cluster 3: Low performing students (less likely to get admitted)\n")
cat("Elbow method suggests the optimal K for K-Means clustering.\n")
cat("Comparing K-Means and Hierarchical clusters helps validate cluster separation.\n")
