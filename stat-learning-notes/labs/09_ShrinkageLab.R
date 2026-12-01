# Shrinkage Lab

library(ISLR)
library(glmnet)

# Setup data and teh lambda grid
Hitters <- na.omit(Hitters)

# Format data for glmnet()
x <- model.matrix(Salary ~ ., Hitters)[, -1] # remove last column (Salary)
y <- Hitters$Salary

# Define the grid of 100 penalty values to test
grid <- 10^seq(10, -2, length = 100)

### Ridge regression
# We'll make use of the glmnet() function to conduct ridge regression
ridge.mod = glmnet(x, y, alpha=0, lambda=grid)
dim(coef(ridge.mod))

# Let's look at a specific value of lambda and calculate the ell_2 norm
ridge.mod$lambda[50]
coef(ridge.mod)[,50]
sqrt(sum(coef(ridge.mod)[-1,50]^2))

# When we decrease the lambda value, do we expect the ell_2 norm to increase or decrease?
# calculate the ell_2 norm for the 60th lambda value.
# your code here


# Let's use the predict() function to obtain the ridge regression coefficients
# for a new value of λ, say 50:
predict(ridge.mod, s = 50, type = "coefficients")[1:20, ]

# Now, let's apply the validation set approach.

set.seed(1) # to ensure results are reproducible
train = sample(1:nrow(x), nrow(x) / 2)
test = (-train)
y.test = y[test]

# Next we fit a ridge regression model on the training set, and evaluate its
# MSE on the test set, using λ=4.
ridge.mod = glmnet(x[train , ], y[train], alpha = 0, lambda = grid, thresh = 1e-12)
# get predictions for a test set, using the 'newx' argument.
ridge.pred <- predict(ridge.mod , s = 4, newx = x[test , ])
# Calculate the test set MSE
# your code here


# If we had instead simply fit a model with just an intercept, we would have
# predicted each test observation using the mean of the training observations.
# In that case, how would we compute the test set MSE?
# your code here


# We could also get the same result by fitting a ridge regression model with a
# very large value of λ. Note that 1e10 means 10^10.
ridge.pred = predict(ridge.mod , s = 1e10 , newx = x[test , ])
mean((ridge.pred - y.test)^2)

# What can we say about these two models?


# Least squares regression is simply ridge regression with λ=0.
# Let's verify the results are equivalent
ridge.pred = predict(ridge.mod , s = 0, newx = x[test , ], exact = T, x = x[train , ], y = y[train])
mean((ridge.pred - y.test)^2)
lm(y ~ x, subset = train)
predict(ridge.mod , s = 0, exact = T, type = "coefficients", x = x[train, ], y = y[train])[1:20, ]
# In general, if we want to fit a (un-penalized) least squares model, we
# should use the lm() function, since that function provides more useful
# outputs, such as standard errors and p-values for the coefficients.

# Instead of arbitrarily choosing  a λ, it would be better to use
# cross-validation to choose the tuning parameter λ.


# Create the K=10 folds

k_folds <- 10
n <- nrow(x)

# Create a vector that randomly assigns each row to a fold (1 through 10)
set.seed(1)
fold_assignments <- sample(rep(1:k_folds, length.out = n))

# Create an empty matrix to store our Test MSEs.
# Rows = the 10 folds, Columns = the 100 lambda values
cv_errors <- matrix(NA, nrow = k_folds, ncol = length(grid))


# The K-fold CV loop
# ==========================================
for(i in 1:k_folds) {

  # 1. Identify which rows belong to fold 'i' (Test Set) and the rest (Train Set)
  test_indices <- which(fold_assignments == i)
  train_indices <- which(fold_assignments != i)

  # 2. Fit the Ridge model on the TRAINING data for all 100 lambdas at once
  ridge_train <- glmnet(x[train_indices, ], y[train_indices], alpha = 0, lambda = grid)

  # 3. Predict on the unseen TEST data
  # preds will be a matrix: rows = test observations, columns = the 100 lambdas
  preds <- predict(ridge_train, newx = x[test_indices, ])

  # 4. Calculate the Test MSE for each of the 100 lambdas
  y_test <- y[test_indices]
  mse_for_lambdas <- apply(preds, 2, function(col) mean((col - y_test)^2))

  # 5. Store these 100 errors in row 'i' of our error matrix
  cv_errors[i, ] <- mse_for_lambdas
}

# Find the optimal lambda & fit the final model

# 1. Calculate the average error across all 10 folds for each lambda
# colMeans() takes the average down the columns of our matrix
mean_cv_errors <- colMeans(cv_errors)

# 2. Find the index of the absolute lowest average error
best_index <- which.min(mean_cv_errors)

# 3. Retrieve the specific lambda that corresponds to that lowest error
best_lambda <- grid[best_index]

cat("Optimal Ridge Lambda from 10-Fold CV:", best_lambda, "\n")

# 4. Fit the final model on the ENTIRE dataset using the winning lambda
final_ridge <- glmnet(x, y, alpha = 0, lambda = best_lambda)

cat("\nFinal Ridge Coefficients:\n")
print(predict(final_ridge, type = "coefficients", s = best_lambda))


### The Lasso
# Your turn!
# Conduct k-fold cross-validation for the Lasso
# following the above code for ridge regression (using the same test/train indices),
# only changing the 'alpha' argument in the glmnet() function
