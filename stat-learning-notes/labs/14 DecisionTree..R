# Decision Trees Lab

# ------------------------------------------------------------------
# PART 1: Fitting Regression Trees
# ------------------------------------------------------------------
library(tree)
library(MASS)

# First, let's fit a regression tree to the FULL dataset to see what it looks like.
tree.boston_full = tree(medv ~ ., data = ???)
plot(tree.boston_full)
text(tree.boston_full, pretty = 0, cex = .8)
title("Regression Tree: Full Dataset")

# Now, let's set aside a strict test set to evaluate our final model.
set.seed(1)
train = sample(1:nrow(Boston), nrow(Boston)/2)
Boston_train = Boston[???, ]
Boston_test = Boston[-???, ]

# Fit the tree using ONLY the training data
tree.boston_train = tree(medv ~ ., data = ???)
plot(tree.boston_train)
text(tree.boston_train, pretty = 0, cex = .8)
title("Regression Tree: Training Set Only")

# Q: Notice any differences between the full tree and the training tree? Why did this happen?
# YOUR ANSWER HERE:


# Q: What does this training model predict for homes with rm >= 7.553?
# YOUR ANSWER HERE:


# Predict on the strictly held-out test data
yhat = predict(tree.boston_train, newdata = ???)
plot(yhat, Boston_test$medv)
abline(0, 1)

# Q: Calculate the final test MSE. 
# YOUR CODE HERE:

# CHECK: If coded correctly, your final test MSE should be approximately 35.29.


# ------------------------------------------------------------------
# PART 2: Fitting Classification Trees
# ------------------------------------------------------------------
library(ISLR)

hist(Carseats$???)
abline(v=mean(Carseats$???), col=2, lwd=2)

# Create a lowercase 'carseats' dataset that includes the 'High' factor.
carseats = data.frame(
  Carseats, 
  High = as.factor(ifelse(Carseats$??? <= 8, "No", "Yes"))
)

tree.carseats_full = tree(High ~ . - Sales, data = ???)
plot(tree.carseats_full)
text(tree.carseats_full, pretty = 0, cex = .6)
title("Classification Tree: Full Dataset")

# Set aside a training and test set
set.seed(2)
train_class = sample(1:nrow(carseats), 200)
carseats_train = carseats[???, ]
carseats_test = carseats[-???, ]

# Fit the model on the training data and calculate the training error rate.
tree.carseats_train = tree(High ~ . - Sales, data = ???)
tree.pred_train = predict(tree.carseats_train, newdata = ???, type = "???")
tbl_train = table(tree.pred_train, carseats_train$???)
tbl_train

# Q: What's the training error rate from the table? Write the code to calculate it:
# YOUR CODE HERE:

# CHECK: Your training error rate should be approximately 0.12 (12%).

# Q: What's the test error rate?

# CHECK:  Your test error rate should be approximately 0.23 (approx 23%)
# ------------------------------------------------------------------
# PART 3: K-Fold Cross Validation for Classification Tree Pruning
# ------------------------------------------------------------------
# Now, we write a CV loop to find the optimal tree size based on Misclassification Rate.

set.seed(2026)
# Let's perform 5-fold cross-validation
# Define the number of folds
K_class = ???
# Create the folds by sampling the data
folds_class = sample(1:K_class, nrow(carseats_train), replace = TRUE)

# Define a sequence of tree sizes (number of terminal nodes) to test.
# We will test trees ranging from 2 terminal nodes up to 15 terminal nodes.
tree_sizes_class = 2:15

# Create an empty matrix to store the validation error (error rate) for each fold 
# and each tree size. The rows represent the K folds, and the columns 
# represent the different tree sizes we are testing.
cv_errors_class = matrix(NA, nrow = K_class, ncol = length(tree_sizes_class))

# Name the columns so we can easily keep track of which column 
# corresponds to which tree size.
colnames(cv_errors_class) = tree_sizes_class

# Outer Loop: Iterate over each of the K folds
for(k in 1:K_class) {
  train_fold = carseats_train[folds_class ??? k, ]
  val_fold = carseats_train[folds_class ??? k, ]
  
  tree_fold = tree(High ~ . - Sales, data = ???)
  
  # Inner Loop: Iterate over each tree size
  for(j in 1:length(tree_sizes_class)) {
    size = tree_sizes_class[j]
    
    # For classification, we use prune.misclass to prune based on error rate
    pruned_fold = prune.misclass(???, best = ???)
    preds = predict(pruned_fold, newdata = ???, type = "???")
    
    # Store the Misclassification Rate (proportion of incorrect predictions)
    cv_errors_class[???, ???] = mean(preds ??? val_fold$???)
  }
}

# Calculate the average validation error across the K folds for each size
# Hint: use the colMeans() function
mean_cv_errors_class = colMeans(???)

plot(tree_sizes_class, mean_cv_errors_class, type = "b", pch = 19, col = "red",
     xlab = "Tree Size (Terminal Nodes)", ylab = "Average Validation Error Rate",
     main = "Manual 5-Fold CV for Classification Tree")

best_size_class = tree_sizes_class[which.min(???)]
cat("Optimal classification tree size:", best_size_class, "\n")
# CHECK: If your loop is coded correctly, the optimal classification tree size should be 9.

# Prune the original training tree to the best size found via manual CV
prune.carseats = prune.misclass(???, best = ???)
plot(prune.carseats)
text(prune.carseats, pretty = 0, cex = .8)
title("Final Pruned Classification Tree")

# Evaluate the pruned tree on the test data
tree.pred_test = predict(prune.carseats, newdata = ???, type = "???")
tbl_test = table(tree.pred_test, carseats_test$???)
tbl_test

# Q: Calculate the final Test Accuracy and Test Error Rate.
# YOUR CODE HERE:

# CHECK: If coded correctly, your final test accuracy should be approximately 75.5%.

# ------------------------------------------------------------------
# PART 4: Pruning the Classification Tree using built-in function
# ------------------------------------------------------------------
set.seed(2026)
# Determine the optimal level of tree complexity using classification error rate
cv.carseats = cv.tree(tree.carseats_train, FUN = prune.misclass)
names(cv.carseats)
cv.carseats
# Despite its name, cv.carseats$dev is the total number of cross-validation 
# errors associated with the corresponding tree size.

# Create side-by-side plots of the size (number of terminal nodes) and 
# k (value of the cost complexity tuning parameter) against the total deviance, d 
par(mfrow = c(1,2))
plot(cv.carseats$???, cv.carseats$???, type = "b")
plot(cv.carseats$???, cv.carseats$??, type = "b")
par(mfrow = c(1,1))

# What is the best size for the tree? i.e. which tree size has the smallest deviance?
nbest = cv.carseats$???[which.min(cv.carseats$???)]
nbest # nbest is 19 in this seed

# Now, plot the pruned tree
prune.carseats = prune.misclass(tree.carseats_train, best = ???)
plot(???)
text(prune.carseats, pretty = 0, cex = .8)
title("Pruned Classification Tree")

# Use the pruned tree to make predictions on the test data
tree.pred = predict(???, newdata = ???, type = "class")
tbl_pruned = table(???, ???)
tbl_pruned

# Q: Does pruning improve results? What's the classification rate?

# Pruned accuracy (approx 77.5%)
