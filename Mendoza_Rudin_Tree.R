# SM317 Project 6: Tree-based Model
# Mendoza & Rudin
#
# Goal: predict body weight (lbs) from measurements a medical team can take at
# the bedside, so a patient who cannot stand can still be dosed by weight.
#
# Outline
#   1. Packages and data
#   2. Cost and RMSE functions
#   3. Exploring the data
#   4. Creating the 5 folds for cross-validation
#   5. Model 1: a single pruned regression tree
#   6. Model 2: bagging and random forests
#   7. Model 3: boosting
#   8. Comparing the models on the same 5 folds
#   9. Final model and held-out predictions
#  10. Instructor evaluation (given code, not edited)
#
# The whole script takes about 6 minutes to run (the model loops are slowest).


# 1. Packages and data ---------------------------------------------------------
library(tree)          # single regression trees (Lab 14)
library(randomForest)  # bagging and random forests (Lab 15)
library(gbm)           # boosting (Lab 15)

# Read the data (code given in the project handout).
# The loop makes sure the categorical columns are factors and that the held-out
# set uses exactly the same factor levels as the training set.
patients = read.csv("patients.csv", stringsAsFactors = TRUE)
held_out = read.csv("held_out_patients.csv", stringsAsFactors = TRUE)
factor_cols = c("sex", "component", "branch", "installation")
for (col in factor_cols) {
  patients[[col]] <- as.factor(patients[[col]])
  held_out[[col]] <- factor(held_out[[col]], levels = levels(patients[[col]]))
}

dim(patients)   # 5000 patients, 17 columns (weight + 16 predictors)
dim(held_out)   # 1067 patients, 16 columns (weight withheld)
head(patients)

# Check for missing values: na.omit() drops any row with a missing value,
# so if no rows are dropped there are no missing values
nrow(na.omit(patients))   # still 5000
nrow(na.omit(held_out))   # still 1067

n = nrow(patients)       # number of training patients
y = patients$weight_lbs  # the response, saved under a short name


# 2. Cost and RMSE functions ---------------------------------------------------
# Average cost of guessing y.guess when the truth is y.true. For each patient:
#   0    if the miss is 10 lbs or less
#   0.25 if the miss is more than 10 lbs but no more than 20 lbs
#   0.50 if the miss is more than 20 lbs
calculateCost = function(y.guess, y.true) {
  miss = y.guess - y.true   # positive = guessed too heavy, negative = too light
  cost = ifelse(miss >= -10 & miss <= 10, 0,
                ifelse(miss >= -20 & miss <= 20, 0.25, 0.50))
  return(mean(cost))
}

# Root mean squared error: roughly the size of a typical miss, in lbs
calculateRMSE = function(y.guess, y.true) {
  return(sqrt(mean((y.guess - y.true)^2)))
}

# Quick check of calculateCost: misses of -5, +15, and -25 lbs
# should cost 0, 0.25, and 0.50, for an average of 0.25
calculateCost(c(95, 115, 75), c(100, 100, 100))


# 3. Exploring the data --------------------------------------------------------
summary(y)

hist(x = y, main = "Body weight of the 5,000 patients", xlab = "Weight (lbs)")

# Average weight for men and for women
mean(y[patients$sex == "Male"]); mean(y[patients$sex == "Female"])

# Correlation of each numeric column (columns 1 to 13) with weight,
# listed from weakest to strongest
cors = round(cor(patients[, 1:13])[, "weight_lbs"], 3)
o = order(cors)
cors[o]

# Baseline to beat: guess the average weight for every patient
calculateRMSE(mean(y), y)
calculateCost(mean(y), y)


# 4. Creating the 5 folds for cross-validation ---------------------------------
# Same idea as the K-fold loop in the Shrinkage Lab (Lab 09): randomly assign
# every patient to one of 5 folds. Each fold takes a turn as the test set while
# the model is fit on the other 4. We use this one split for every model.
k_folds = 5
set.seed(317)
fold_assignments = sample(rep(1:k_folds, length.out = n))
table(fold_assignments)   # 1000 patients in each fold


# 5. Model 1: a single pruned regression tree ----------------------------------
# Plan: grow a very big tree, then prune it back. CV tells us how far to prune.
#
# Note: cv.tree() regrows the tree in each fold with the DEFAULT settings,
# which stop at about 8 leaves, so it cannot judge bigger trees. Instead we
# write the CV loop ourselves: in each fold, grow a big tree on the other 4
# folds, prune it to every size in tree_sizes, and test on the held-out fold.
# (prune.tree() is the one function here that is not in the labs: Lab 14 only
# grows trees, and pruning needs it.)
tree_sizes = c(2:20, 25, 30, 40, 50, 60, 80, 100)

# Rows = the 5 folds, columns = the tree sizes (like cv_errors in Lab 09)
cv_errors = matrix(NA, nrow = k_folds, ncol = length(tree_sizes))

for (i in 1:k_folds) {
  test_indices = which(fold_assignments == i)
  train_indices = which(fold_assignments != i)

  # mindev = 0.0001 lets the tree keep splitting until it is very large
  big.tree = tree(weight_lbs ~ ., data = patients[train_indices, ],
                  control = tree.control(nobs = length(train_indices), mindev = 0.0001))

  for (j in 1:length(tree_sizes)) {
    pruned = prune.tree(big.tree, best = tree_sizes[j])
    preds = predict(pruned, newdata = patients[test_indices, ])
    cv_errors[i, j] = mean((preds - y[test_indices])^2)   # test MSE for this fold
  }
}

# Average the 5 test MSEs for each size, then take the square root (RMSE)
tree_cv_rmse = sqrt(colMeans(cv_errors))
data.frame(size = tree_sizes, cv_rmse = round(tree_cv_rmse, 3))

plot(tree_sizes, tree_cv_rmse, type = "b",
     xlab = "Tree size (number of leaves)", ylab = "CV RMSE (lbs)",
     main = "Pruned tree: choosing the size")
best.size = tree_sizes[which.min(tree_cv_rmse)]
best.size

# Grow the big tree on all 5000 patients and prune it to best.size
tree.big = tree(weight_lbs ~ ., data = patients,
                control = tree.control(nobs = n, mindev = 0.0001))
tree.pruned = prune.tree(tree.big, best = best.size)
summary(tree.pruned)

# The pruned tree is too big to read, so draw the top of it (8 leaves)
# to see which measurements the first splits use
tree.top = prune.tree(tree.big, best = 8)
plot(tree.top)
text(tree.top, pretty = 0, cex = 0.6)


# 6. Model 2: bagging and random forests ---------------------------------------
# A random forest averages many trees, each grown on a bootstrap sample and
# allowed to look at only mtry randomly chosen predictors at each split.
# Bagging is the special case mtry = 16 (every predictor at every split).
#
# Each tree skips about 1/3 of the patients (they are "out of bag", OOB).
# predict() with no new data gives each patient's OOB prediction, made only by
# trees that never saw that patient, so it works like a free test set. Its MSE
# is the "Mean of squared residuals" that randomForest prints (Lab 15).
# We use it to choose mtry.
mtry_grid = c(2, 4, 6, 8, 16)   # 16 = bagging
oob_rmse = rep(NA, length(mtry_grid))

for (i in 1:length(mtry_grid)) {
  set.seed(317)
  rf.fit = randomForest(weight_lbs ~ ., data = patients,
                        mtry = mtry_grid[i], ntree = 200)
  oob_rmse[i] = sqrt(mean((predict(rf.fit) - y)^2))
}

data.frame(mtry = mtry_grid, oob_rmse)
plot(mtry_grid, oob_rmse, type = "b",
     xlab = "mtry (predictors tried at each split)", ylab = "OOB RMSE (lbs)",
     main = "Random forest: choosing mtry")
best.mtry = mtry_grid[which.min(oob_rmse)]
best.mtry

# Refit with the best mtry, this time keeping variable importance
set.seed(317)
rf.best = randomForest(weight_lbs ~ ., data = patients,
                       mtry = best.mtry, ntree = 200, importance = TRUE)
rf.best

# "% Var explained" is like R^2: 1 - (OOB MSE / variance of weight)
1 - mean((predict(rf.best) - y)^2) / var(y)

# Is 200 trees enough? Compare with a forest of only 100 trees
# (like the 25 trees vs. 500 trees question in Lab 15)
set.seed(317)
rf.100 = randomForest(weight_lbs ~ ., data = patients, mtry = best.mtry, ntree = 100)
sqrt(mean((predict(rf.100) - y)^2))    # OOB RMSE with 100 trees
sqrt(mean((predict(rf.best) - y)^2))   # OOB RMSE with 200 trees

importance(rf.best)
varImpPlot(rf.best)


# 7. Model 3: boosting ---------------------------------------------------------
# Boosting grows small trees one after another. Each new tree is fit to the
# errors the model is still making, and only a small fraction of it (the
# shrinkage, 0.01) is added. We tune two things with the same 5 folds:
#   interaction.depth = number of splits in each small tree
#   n.trees           = how many trees to add before stopping
# A model fit with 2000 trees can also predict using only its first 100, 200,
# ... trees, so we fit 2000 trees once per fold and check every n.trees value.
depth_grid = c(2, 4, 6, 8)
ntree_grid = seq(100, 2000, by = 100)

# Rows = depths, columns = n.trees values
gbm_cv_rmse = matrix(NA, nrow = length(depth_grid), ncol = length(ntree_grid))
gbm_trees = rep(NA, length(depth_grid))   # best n.trees for each depth
gbm_rmse = rep(NA, length(depth_grid))    # CV RMSE at that n.trees

for (d in 1:length(depth_grid)) {
  # Rows = the 5 folds, columns = n.trees values (like cv_errors in Lab 09)
  cv_errors = matrix(NA, nrow = k_folds, ncol = length(ntree_grid))

  for (i in 1:k_folds) {
    test_indices = which(fold_assignments == i)
    train_indices = which(fold_assignments != i)

    set.seed(317)
    boost.fit = gbm(weight_lbs ~ ., data = patients[train_indices, ],
                    distribution = "gaussian", n.trees = 2000,
                    interaction.depth = depth_grid[d], shrinkage = 0.01)

    for (j in 1:length(ntree_grid)) {
      preds = predict(boost.fit, newdata = patients[test_indices, ], n.trees = ntree_grid[j])
      cv_errors[i, j] = mean((preds - y[test_indices])^2)   # test MSE for this fold
    }
  }

  gbm_cv_rmse[d, ] = sqrt(colMeans(cv_errors))
  gbm_trees[d] = ntree_grid[which.min(gbm_cv_rmse[d, ])]
  gbm_rmse[d] = min(gbm_cv_rmse[d, ])
}

# Best number of trees and CV RMSE for each depth
data.frame(depth = depth_grid, n.trees = gbm_trees, cv_rmse = gbm_rmse)
plot(depth_grid, gbm_rmse, type = "b",
     xlab = "interaction.depth (splits per tree)", ylab = "CV RMSE (lbs)",
     main = "Boosting: choosing the depth")

# Keep the depth (and its number of trees) with the smallest CV RMSE
best.d = which.min(gbm_rmse)
best.depth = depth_grid[best.d]
best.trees = gbm_trees[best.d]
best.depth
best.trees

# CV RMSE as trees are added, for the best depth
# (ylim zooms in on the bottom of the curve)
plot(ntree_grid, gbm_cv_rmse[best.d, ], type = "b", ylim = c(9.4, 10.4),
     xlab = "Number of trees", ylab = "CV RMSE (lbs)",
     main = "Boosting: choosing the number of trees")


# 8. Comparing the models on the same 5 folds ----------------------------------
# Now that each model is tuned, run all of them through the same 5 folds and
# keep every patient's prediction (made by models that never saw that patient).
# That lets us compare both RMSE and average cost.
#
# Boosting had the lowest CV RMSE above, so we also try boosting without the
# three administrative variables (component, branch, installation), which are
# columns 15 to 17. They are not body measurements, so if dropping them made no
# difference we would keep the simpler model.
pred.tree = rep(NA, n)
pred.rf = rep(NA, n)
pred.boost = rep(NA, n)
pred.boost.small = rep(NA, n)

for (i in 1:k_folds) {
  test_indices = which(fold_assignments == i)
  train_indices = which(fold_assignments != i)
  train = patients[train_indices, ]
  test = patients[test_indices, ]

  # Pruned tree
  big.tree = tree(weight_lbs ~ ., data = train,
                  control = tree.control(nobs = nrow(train), mindev = 0.0001))
  pred.tree[test_indices] = predict(prune.tree(big.tree, best = best.size), newdata = test)

  # Random forest
  set.seed(317)
  rf.fit = randomForest(weight_lbs ~ ., data = train, mtry = best.mtry, ntree = 200)
  pred.rf[test_indices] = predict(rf.fit, newdata = test)

  # Boosting, all 16 predictors
  set.seed(317)
  boost.fit = gbm(weight_lbs ~ ., data = train, distribution = "gaussian",
                  n.trees = best.trees, interaction.depth = best.depth, shrinkage = 0.01)
  pred.boost[test_indices] = predict(boost.fit, newdata = test, n.trees = best.trees)

  # Boosting with only columns 1 to 14 (drops component, branch, installation)
  set.seed(317)
  boost.fit = gbm(weight_lbs ~ ., data = train[, 1:14], distribution = "gaussian",
                  n.trees = best.trees, interaction.depth = best.depth, shrinkage = 0.01)
  pred.boost.small[test_indices] = predict(boost.fit, newdata = test, n.trees = best.trees)
}

results = data.frame(
  model = c("Pruned tree", "Random forest", "Boosting (all 16)",
            "Boosting (no admin vars)"),
  cv_rmse = c(calculateRMSE(pred.tree, y), calculateRMSE(pred.rf, y),
              calculateRMSE(pred.boost, y), calculateRMSE(pred.boost.small, y)),
  cv_cost = c(calculateCost(pred.tree, y), calculateCost(pred.rf, y),
              calculateCost(pred.boost, y), calculateCost(pred.boost.small, y)))
results


# 9. Final model and held-out predictions --------------------------------------
# Boosting with all 16 predictors had the lowest CV RMSE and the lowest CV
# cost. Dropping the administrative variables made it slightly worse on both,
# so the final model keeps all 16 predictors. Refit it on all 5000 patients.
set.seed(317)
final.boost = gbm(weight_lbs ~ ., data = patients, distribution = "gaussian",
                  n.trees = best.trees, interaction.depth = best.depth, shrinkage = 0.01)

# Relative influence of each predictor (the rel.inf column sums to 100)
summary(final.boost)

# Partial dependence plots for the top two predictors: how the predicted
# weight changes with one measurement, averaging over the other predictors
plot(final.boost, i = "shoulder_breadth")
plot(final.boost, i = "upper_arm_circ")

# Predictions for the 1067 held-out patients
yhat.guess = predict(final.boost, newdata = held_out, n.trees = best.trees)
length(yhat.guess)   # should be 1067
summary(yhat.guess)

# Best guesses for the test RMSE and average cost: the 5-fold CV results for
# this model from section 8 (each patient predicted by a model that never saw
# that patient)
rmse.guess = calculateRMSE(pred.boost, y)
cost.guess = calculateCost(pred.boost, y)
rmse.guess
cost.guess

# Share of CV predictions in each cost group
miss = pred.boost - y
within_10 = mean(miss >= -10 & miss <= 10)      # cost 0
over_20 = mean(miss < -20) + mean(miss > 20)    # cost 0.50
within_10
1 - within_10 - over_20                         # cost 0.25
over_20

# CV predictions vs. actual weight. Points between the dashed lines are within
# 10 lbs (no cost); points outside the dotted lines miss by more than 20 lbs.
plot(y, pred.boost, pch = 20, cex = 0.5,
     xlab = "Actual weight (lbs)", ylab = "Predicted weight (lbs)",
     main = "Boosting: 5-fold CV predictions vs. actual")
abline(0, 1, col = "red", lwd = 2)
abline(10, 1, lty = 2)
abline(-10, 1, lty = 2)
abline(20, 1, lty = 3)
abline(-20, 1, lty = 3)


# 10. Instructor evaluation (given code, not edited) ---------------------------
# reading in instructor's test data set
TeacherData = read.csv('held_out_patients_with_weights.csv', header=TRUE)
# calculating root MSE for the instructor's test set
rmse.true = sqrt(mean((TeacherData$weight_lbs - yhat.guess)^2))
# outputting true RMSE and your guess
rmse.true; rmse.guess
# calculating average prediction cost
cost.true = calculateCost(yhat.guess, TeacherData$weight_lbs)
# outputting true cost and your guess
cost.true; cost.guess
