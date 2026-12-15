
# EXPERIMENT 8: K-MEANS CLUSTERING AND CLUSTER EVALUATION

# Install cluster package if required
if (!requireNamespace("cluster", quietly = TRUE)) {
  install.packages("cluster")
}

library(cluster)

# Customer dataset
set.seed(123)

Income <- c(15,16,17,18,20,19,21,45,48,50,
            52,47,49,51,85,88,90,92,87,95)

Spending <- c(80,75,85,78,82,76,79,50,45,52,
              48,55,47,50,15,20,12,18,22,10)

cust <- data.frame(
  Customer = 1:20,
  Income,
  Spending
)

# Scale the variables
X <- scale(cust[, c("Income", "Spending")])

# Elbow method: k = 1 to 6
wss <- sapply(1:6, function(k) {
  kmeans(X, centers = k, nstart = 25)$tot.withinss
})

cat("Total within-cluster SS for k = 1 to 6:\n")
print(round(wss, 3))

# Silhouette analysis: k = 2 to 5
cat("\nAverage silhouette width:\n")

for (k in 2:5) {
  km_temp <- kmeans(X, centers = k, nstart = 25)
  sil <- silhouette(km_temp$cluster, dist(X))
  cat("k =", k, ":", round(mean(sil[, 3]), 3), "\n")
}

# Final K-Means model with k = 3
km <- kmeans(X, centers = 3, nstart = 25)

cust$Cluster <- km$cluster

# Cluster sizes
cat("\nCluster sizes:\n")
print(km$size)

# Cluster centres in original units
cat("\nCluster centres (original units):\n")

centers <- aggregate(
  cbind(Income, Spending) ~ Cluster,
  data = cust,
  FUN = mean
)

print(centers)

# Cluster quality
cat("\nBetween_SS / Total_SS:",
    round(km$betweenss / km$totss * 100, 2), "%\n")

# Customer cluster membership
cat("\nCluster membership:\n")
print(cust[order(cust$Cluster),
           c("Customer", "Cluster")])

# Create plots folder
if (!dir.exists("plots")) {
  dir.create("plots")
}

# Save elbow plot and cluster scatter plot
png("plots/exp8_kmeans.png",
    width = 1000, height = 450, res = 110)

par(mfrow = c(1, 2))

# Elbow plot
plot(1:6, wss,
     type = "b",
     pch = 19,
     col = "blue",
     xlab = "Number of clusters (k)",
     ylab = "Total within-cluster SS",
     main = "Elbow Method")

# Cluster scatter plot
plot(cust$Income, cust$Spending,
     col = cust$Cluster,
     pch = 19,
     xlab = "Annual Income",
     ylab = "Spending Score",
     main = "K-Means Clusters (k = 3)")

points(centers$Income, centers$Spending,
       pch = 8, cex = 2, lwd = 2)

dev.off()

cat("\nGraph saved:",
    file.exists("plots/exp8_kmeans.png"), "\n")

cat("\nEXPERIMENT 8 COMPLETED SUCCESSFULLY.\n")
