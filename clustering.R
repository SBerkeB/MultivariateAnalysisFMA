cat("\nUsing K70 PCs =", K70, "(", round(cumvar[K70]*100, 2), "% variance )\n")

pcs <- as.data.frame(pca$x[, 1:K70])

set.seed(1)
wss <- numeric(10)
for (k in 2:10) {
  km_tmp <- kmeans(pcs, centers = k, nstart = 20, iter.max = 50)
  wss[k] <- km_tmp$tot.withinss
}

plot(2:10, wss[2:10], type="b",
     xlab="Number of clusters (k)",
     ylab="Total within-cluster sum of squares",
     main="Elbow Method (K-means on PCA scores)")

# Pick a k (start with 5; adjust after looking at elbow)
k <- 5
set.seed(1)
km <- kmeans(pcs, centers = k, nstart = 50, iter.max = 100)

dat$cluster <- factor(km$cluster)
cat("\nCluster sizes:\n")
print(table(dat$cluster))

# Popularity rate by cluster (your main interpretation table)
cat("\nPopularity rate by cluster:\n")
print(tapply(dat$high_popularity, dat$cluster, mean))

# Genre distribution by cluster (top 5 genres per cluster)
cat("\nTop genres per cluster:\n")
for (cl in levels(dat$cluster)) {
  cat("\nCluster", cl, "\n")
  print(head(sort(table(dat$genre_top[dat$cluster == cl]), decreasing = TRUE), 5))
}

# 2D visualization in PC1-PC2 space colored by cluster
pc12 <- as.data.frame(pca$x[, 1:2])
plot(pc12$PC1, pc12$PC2,
     col = dat$cluster, pch = 16, cex = 0.6,
     xlab="PC1", ylab="PC2",
     main=paste0("K-means clusters (k=", k, ") in PC1-PC2 space"))
legend("topright", legend = levels(dat$cluster), col = seq_along(levels(dat$cluster)),
       pch = 16, bty = "n")
