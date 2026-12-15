# EXPERIMENT 8 – K-MEANS CLUSTERING AND CLUSTER ANALYSIS

## AIM
To group customers using the K-Means clustering algorithm and evaluate the clusters using the elbow method and silhouette width.

## QUESTION
A shop wants to group 20 customers based on annual income and spending score. Apply K-Means clustering, determine the suitable number of clusters and evaluate the clustering results.

## ALGORITHM
1. Create a dataset containing customer income and spending scores.
2. Standardize the variables using `scale()`.
3. Calculate within-cluster sum of squares for k = 1 to 6.
4. Calculate silhouette widths for k = 2 to 5.
5. Select the best number of clusters.
6. Apply K-Means using `kmeans()` with `nstart = 25`.
7. Display cluster sizes, centres and customer membership.
8. Generate elbow and cluster scatter plots.

## PROGRAM DESCRIPTION
The program uses K-Means, an unsupervised learning algorithm, to group customers based on income and spending score.

The elbow method and silhouette width help determine the appropriate number of clusters. The final model uses k = 3 and displays cluster centres, sizes and customer assignments.

## OUTPUT

**1. Total Within-Cluster Sum of Squares**

| k | WSS |
|---|---:|
| 1 | 38.000 |
| 2 | 8.778 |
| 3 | 0.503 |
| 4 | 0.356 |
| 5 | 0.283 |
| 6 | 0.211 |

**2. Average Silhouette Width**

| Clusters (k) | Silhouette Width |
|---|---:|
| 2 | 0.700 |
| 3 | 0.865 |
| 4 | 0.734 |
| 5 | 0.538 |

**3. Cluster Sizes**

| Cluster | Number of Customers |
|---|---:|
| 1 | 6 |
| 2 | 7 |
| 3 | 7 |

**4. Cluster Centres**

| Cluster | Average Income | Average Spending |
|---|---:|---:|
| 1 | 89.50 | 16.17 |
| 2 | 48.86 | 49.57 |
| 3 | 18.00 | 79.29 |

**5. Clustering Quality**

Between_SS / Total_SS = **98.68%**

## GRAPHS

Two graphs are generated:

1. Elbow Method Plot
2. K-Means Cluster Scatter Plot

![Elbow plot and K-Means clusters](../plots/exp8_kmeans.png)

**Figure 8.1:** Elbow plot and K-Means clusters for k = 3.

## CONCEPT EXPLANATION
K-Means is an unsupervised learning algorithm that groups similar data points into clusters. It assigns each point to its nearest cluster centre and repeatedly updates the centres until the groups stabilize.

The elbow method helps select the number of clusters by examining the reduction in within-cluster sum of squares. Silhouette width measures how well-separated the clusters are. A higher silhouette value indicates better clustering.

## RESULT
K-Means clustering was successfully performed on 20 customer records. The best number of clusters was 3, with an average silhouette width of 0.865. The clusters contained 6, 7 and 7 customers respectively and explained 98.68% of the total variation.