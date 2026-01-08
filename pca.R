library(dplyr)

# Merge
dat <- merge(features, tracks_small, by = "track_id")
cat("merged dat:", nrow(dat), "rows,", ncol(dat), "cols\n")


dat <- dat %>%
  group_by(genre_top) %>%
  mutate(high_popularity = as.integer(listens >= quantile(listens, 0.80, na.rm = TRUE))) %>%
  ungroup()

cat("Popularity split:\n")
print(table(dat$high_popularity))

# NA check
sum(is.na(dat))

# -------------------
# PCA (Multivariate #1)
# -------------------
drop_cols <- c("track_id", "listens", "genre_top", "high_popularity")
X <- dat[, !(names(dat) %in% drop_cols)]
stopifnot(all(sapply(X, is.numeric)))

pca <- prcomp(X, center = TRUE, scale. = TRUE)
var_explained <- (pca$sdev^2) / sum(pca$sdev^2)

cat("\nVariance explained (first 10 PCs) %:\n")
print(round(var_explained[1:10] * 100, 2))
cat("\nCumulative first 10 PCs %:\n")
print(sum(var_explained[1:10]) * 100)

#Checking for 0 valued PCs
zero_var <- sapply(X, function(v) sd(v) == 0)
sum(zero_var)

# Scree plot
plot(var_explained[1:50] * 100, type = "b",
     xlab = "Principal Component", ylab = "% Variance Explained",
     main = "Scree Plot (First 50 PCs)")

# PC1 vs PC2 plot (colored by popularity)
pc_scores <- as.data.frame(pca$x[, 1:2])
pc_scores$high_popularity <- factor(dat$high_popularity)

plot(pc_scores$PC1, pc_scores$PC2,
     col = ifelse(pc_scores$high_popularity == "1", "red", "black"),
     pch = 16, cex = 0.6,
     xlab = "PC1", ylab = "PC2",
     main = "PC1 vs PC2 (Popularity)")

legend("topright", legend = c("0","1"),
       col = c("black","red"), pch = 16, bty = "n")

cumvar <- cumsum(var_explained)

K70 <- which(cumvar >= 0.70)[1]
K80 <- which(cumvar >= 0.80)[1]
K90 <- which(cumvar >= 0.90)[1]

plot(cumvar * 100, type = "l",
     xlab = "Number of Principal Components (K)",
     ylab = "Cumulative Variance Explained (%)",
     main = "Cumulative Explained Variance (PCA)")

abline(h = c(70, 80, 90), lty = 2)
abline(v = c(K70, K80, K90), lty = 3)

text(x = K70, y = 70, labels = paste0("K70=", K70), pos = 4)
text(x = K80, y = 80, labels = paste0("K80=", K80), pos = 4)
text(x = K90, y = 90, labels = paste0("K90=", K90), pos = 4)

cat("\nK values by cumulative explained variance:\n")
cat("K70 =", K70, " (", round(cumvar[K70]*100, 2), "% )\n")
cat("K80 =", K80, " (", round(cumvar[K80]*100, 2), "% )\n")
cat("K90 =", K90, " (", round(cumvar[K90]*100, 2), "% )\n")