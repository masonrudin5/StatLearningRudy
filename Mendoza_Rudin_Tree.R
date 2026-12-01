
# 1. Load Required Packages ----------------------------------------------------
library(tree)
library(randomForest)
library(gbm)
library(ggplot2)

# 2. Read and Format Data ------------------------------------------------------
# Read training and held-out test datasets
patients <- read.csv("patients.csv", stringsAsFactors = TRUE)
held_out <- read.csv("held_out_patients.csv", stringsAsFactors = TRUE)

# Ensure categorical predictors are factors with identical levels in train & test
factor_cols <- c("sex", "component", "branch", "installation")
for (col in factor_cols) {
  patients[[col]] <- as.factor(patients[[col]])
  held_out[[col]] <- factor(held_out[[col]], levels = levels(patients[[col]]))
}

# Verify structure and check for missing values
stopifnot(sum(is.na(patients)) == 0)
stopifnot(sum(is.na(held_out)) == 0)

# 3. Custom Operational Cost Function ------------------------------------------
# Computes average asymmetric penalty across predictions:
#   0.00 if |y.guess - y.true| <= 10 lbs
#   0.25 if 10 < |y.guess - y.true| <= 20 lbs
#   0.50 if |y.guess - y.true| > 20 lbs
calculateCost <- function(y.guess, y.true) {
  abs_err <- abs(y.guess - y.true)
  penalties <- ifelse(abs_err <= 10, 0,
                      ifelse(abs_err <= 20, 0.25, 0.50))
  return(mean(penalties))
}

# Helper function for RMSE
calculateRMSE <- function(y.guess, y.true) {
  return(sqrt(mean((y.true - y.guess)^2)))
}

# 4. Exploratory Data Analysis -------------------------------------------------
summary(patients$weight_lbs)
# Check strongest linear/monotonic correlations with weight_lbs
num_cols <- sapply(patients, is.numeric)
cor_with_weight <- sort(cor(patients[, num_cols])[, "weight_lbs"], decreasing = TRUE)
print(round(cor_with_weight, 3))

# 5. Cross-Validation Setup ----------------------------------------------------
# Single shared K-fold partition used across ALL candidate models
set.seed(317)
n <- nrow(patients)
K <- 5
folds <- sample(rep(1:K, length.out = n))

# 6. Model 1: Single Pruned Regression Tree (Manual K-Fold CV) ----------------
tree_sizes <- 2:20
tree_results <- data.frame(size = tree_sizes, cv_rmse = NA, cv_cost = NA)

for (i in seq_along(tree_sizes)) {
  s_val <- tree_sizes[i]
  fold_rmse <- numeric(K)
  fold_cost <- numeric(K)
  
  for (k in 1:K) {
    tr <- patients[folds != k, ]
    va <- patients[folds == k, ]
    
    # Fit full unpruned tree on training fold tr
    fit_t <- tree(weight_lbs ~ ., data = tr,
                  control = tree.control(nobs = nrow(tr), mindev = 0.001))
    
    # Prune tree to size s_val and generate validation predictions
    pruned_t <- prune.tree(fit_t, best = s_val)
    preds_t  <- predict(pruned_t, newdata = va)
    
    # Compute fold RMSE and operational cost
    fold_rmse[k] <- calculateRMSE(preds_t, va$weight_lbs)
    fold_cost[k] <- calculateCost(preds_t, va$weight_lbs)
  }
  
  tree_results$cv_rmse[i] <- mean(fold_rmse)
  tree_results$cv_cost[i] <- mean(fold_cost)
}

print(tree_results)
best_tree_idx  <- which.min(tree_results$cv_cost)
best_tree_size <- tree_results$size[best_tree_idx]
best_tree_rmse <- tree_results$cv_rmse[best_tree_idx]
best_tree_cost <- tree_results$cv_cost[best_tree_idx]

cat(sprintf("Best Pruned Tree (size = %d) | 5-Fold CV RMSE: %.3f | CV Cost: %.4f\n",
            best_tree_size, best_tree_rmse, best_tree_cost))

# 7. Model 2: Random Forest (Tuning mtry) --------------------------------------
# Test candidate mtry values around p/3 (p = 16 predictors -> ~5)
mtry_grid <- c(4, 6, 8, 10, 12)
rf_results <- data.frame(mtry = mtry_grid, cv_rmse = NA, cv_cost = NA)

for (i in seq_along(mtry_grid)) {
  m_val <- mtry_grid[i]
  fold_rmse <- numeric(K)
  fold_cost <- numeric(K)
  
  set.seed(317)
  for (k in 1:K) {
    tr <- patients[folds != k, ]
    va <- patients[folds == k, ]
    
    fit_rf <- randomForest(weight_lbs ~ ., data = tr,
                           mtry = m_val, ntree = 400, nodesize = 5)
    preds_rf <- predict(fit_rf, newdata = va)
    
    fold_rmse[k] <- calculateRMSE(preds_rf, va$weight_lbs)
    fold_cost[k] <- calculateCost(preds_rf, va$weight_lbs)
  }
  
  rf_results$cv_rmse[i] <- mean(fold_rmse)
  rf_results$cv_cost[i] <- mean(fold_cost)
}

print(rf_results)
best_rf_idx  <- which.min(rf_results$cv_cost)
best_mtry    <- rf_results$mtry[best_rf_idx]
best_rf_rmse <- rf_results$cv_rmse[best_rf_idx]
best_rf_cost <- rf_results$cv_cost[best_rf_idx]

cat(sprintf("Best Random Forest (mtry = %d) | 5-Fold CV RMSE: %.3f | CV Cost: %.4f\n",
            best_mtry, best_rf_rmse, best_rf_cost))

# 8. Model 3: Gradient Boosted Regression Trees (Manual K-Fold CV) -------------
# Tune interaction.depth and number of trees using the same 5 folds
depth_grid <- c(2, 3, 4, 5)
ntree_grid <- seq(300, 2100, by = 300)
gbm_results <- expand.grid(depth = depth_grid, n.trees = ntree_grid)
gbm_results$cv_rmse <- NA
gbm_results$cv_cost <- NA

for (d_val in depth_grid) {
  oof_preds <- matrix(NA, nrow = n, ncol = length(ntree_grid))
  
  set.seed(317)
  for (k in 1:K) {
    tr <- patients[folds != k, ]
    va <- patients[folds == k, ]
    
    fit_gbm <- gbm(
      formula = weight_lbs ~ .,
      data = tr,
      distribution = "gaussian",
      n.trees = max(ntree_grid),
      interaction.depth = d_val,
      shrinkage = 0.02,
      n.minobsinnode = 10,
      bag.fraction = 0.75,
      verbose = FALSE
    )
    
    # Predict at all candidate tree counts simultaneously
    oof_preds[folds == k, ] <- predict(fit_gbm, newdata = va, n.trees = ntree_grid)
  }
  
  for (j in seq_along(ntree_grid)) {
    row_idx <- which(gbm_results$depth == d_val & gbm_results$n.trees == ntree_grid[j])
    gbm_results$cv_rmse[row_idx] <- calculateRMSE(oof_preds[, j], patients$weight_lbs)
    gbm_results$cv_cost[row_idx] <- calculateCost(oof_preds[, j], patients$weight_lbs)
  }
}

print(gbm_results)
best_gbm_idx  <- which.min(gbm_results$cv_cost)
best_depth    <- gbm_results$depth[best_gbm_idx]
best_ntrees   <- gbm_results$n.trees[best_gbm_idx]
best_gbm_rmse <- gbm_results$cv_rmse[best_gbm_idx]
best_gbm_cost <- gbm_results$cv_cost[best_gbm_idx]

cat(sprintf("Best GBM (depth = %d, n.trees = %d) | 5-Fold CV RMSE: %.3f | CV Cost: %.4f\n",
            best_depth, best_ntrees, best_gbm_rmse, best_gbm_cost))

# 9. Fit Final Model on Full Training Set & Generate Held-Out Predictions ------
set.seed(317)
final_gbm <- gbm(
  formula = weight_lbs ~ .,
  data = patients,
  distribution = "gaussian",
  n.trees = best_ntrees,
  interaction.depth = best_depth,
  shrinkage = 0.02,
  n.minobsinnode = 10,
  bag.fraction = 0.75,
  verbose = FALSE
)

# Inspect variable relative influence for the report write-up
var_imp <- summary(final_gbm, n.trees = best_ntrees, plotit = FALSE)
print(var_imp)

# Generate required predictions and out-of-sample performance estimates
yhat.guess <- as.numeric(predict(final_gbm, newdata = held_out, n.trees = best_ntrees))
rmse.guess <- best_gbm_rmse
cost.guess <- best_gbm_cost

# Sanity check on predicted weights
stopifnot(length(yhat.guess) == nrow(held_out))
stopifnot(all(!is.na(yhat.guess)))

# 10. Instructor Evaluation Block (DO NOT EDIT) --------------------------------
# reading in instructor's test data set
TeacherData <- read.csv('held_out_patients_with_weights.csv', header=TRUE)
# calculating root MSE for the instructor's test set
rmse.true <- sqrt(mean((TeacherData$weight_lbs - yhat.guess)^2))
# outputting true RMSE and your guess
rmse.true; rmse.guess
# calculating average prediction cost
cost.true <- calculateCost(yhat.guess, TeacherData$weight_lbs)
# outputting true cost and your guess
cost.true; cost.guess