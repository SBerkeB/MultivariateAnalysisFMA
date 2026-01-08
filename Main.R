#source("wd.R")
source("features_cleaner.R")
source("tracks_cleaner.R")
source("pca.R")
source("clustering.R")

# -----------------------
# PREDICTIVE MODEL (Logistic Regression) - K70
# -----------------------

set.seed(1)


if (!exists("K70")) {
  cumvar <- cumsum(var_explained)
  K70 <- which(cumvar >= 0.70)[1]
}
K <- K70
cat("\nUsing K =", K, "PCs for the model (K70)\n")

# PCA scores as features
pcs_model <- as.data.frame(pca$x[, 1:K])
y <- dat$high_popularity

# Train/test split
n <- nrow(pcs_model)
idx <- sample.int(n, size = floor(0.8 * n))
X_train <- pcs_model[idx, , drop=FALSE]
X_test  <- pcs_model[-idx, , drop=FALSE]
y_train <- y[idx]
y_test  <- y[-idx]


train_df <- cbind(y = y_train, X_train)
m <- glm(y ~ ., data = train_df, family = binomial())


p <- predict(m, newdata = X_test, type = "response")

# Classifying with dynamic threshold, precision focused.
pick_threshold_precision_floor <- function(p, y, precision_floor = 0.30,
                                           step = 0.01, th_min = 0.01, th_max = 0.99) {
  stopifnot(length(p) == length(y))
  y <- as.integer(y)
  ths <- seq(th_min, th_max, by = step)
  
  best <- list(th = NA_real_, precision = -Inf, recall = -Inf, f1 = NA_real_,
               TP = NA_integer_, FP = NA_integer_, TN = NA_integer_, FN = NA_integer_)
  
  for (th in ths) {
    pred <- ifelse(p >= th, 1L, 0L)
    
    TP <- sum(pred == 1L & y == 1L)
    FP <- sum(pred == 1L & y == 0L)
    TN <- sum(pred == 0L & y == 0L)
    FN <- sum(pred == 0L & y == 1L)
    
    precision <- ifelse(TP + FP == 0L, 0, TP / (TP + FP))
    recall    <- ifelse(TP + FN == 0L, 0, TP / (TP + FN))
    f1        <- ifelse(precision + recall == 0, 0, 2 * precision * recall / (precision + recall))
    
    # Among thresholds meeting precision floor, pick the one with max recall
    if (precision >= precision_floor) {
      if (recall > best$recall) {
        best <- list(th = th, precision = precision, recall = recall, f1 = f1,
                     TP = TP, FP = FP, TN = TN, FN = FN)
      }
    }
  }
  
  class(best) <- "threshold_result"
  best
}

# USAGE:
res_p30 <- pick_threshold_precision_floor(p, y_test, precision_floor = 0.30, step = 0.01)
print(res_p30)

pred <- ifelse(p >= res_p30$th, 1L, 0L)


# Confusion matrix + accuracy
cm <- table(pred = pred, actual = y_test)
cat("\nConfusion matrix:\n")
print(cm)
acc <- mean(pred == y_test)
cat("\nAccuracy:", round(acc, 4), "\n")

library(pROC)
roc_obj <- roc(y_test, p)
cat("AUC:", as.numeric(auc(roc_obj)), "\n")
plot(roc_obj, main = "ROC Curve (Logistic Regression, K70)")

