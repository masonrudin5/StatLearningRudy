# Cross-validation (CV)

library(ISLR)

# So far we have only created linear regression models and assessed accuracy based on
# diagnostic plots and some basic statistics. If we really want to assess how well our
# model does, we need to test it on unseen data (estimate test error).

# The Validation Set Approach

data(Auto)

# How many observations are in the dataset?

#Let's start with a 50-50 split of the data.
set.seed(1) # for reproducibility
train=sample(392,196)

# We have defined a training set and the remainder of the dataset will be
# our validation or test set. Let's fit the simple linear regression using
# the **subset** argument in the **lm()** function,
# then calculate the mean squared error (MSE).

lm.fit=lm(mpg~horsepower,data=Auto,subset=train)

mean((Auto[-train,]$mpg - predict(lm.fit, Auto)[-train])^2)

# What does this value mean? Is a smaller number or larger number better?

# Let's look at a plot of the original data and the SLR fitted model.

plot(mpg~horsepower, data=Auto)
abline(lm.fit, lwd=2, col=2)

# It doesn't look like our SLR model really captures the "shape" of the data.
# Let's try another model using the same training and test subsets.

lm.fit2=lm(mpg~poly(horsepower,2),data=Auto,subset=train)
round(mean((Auto$mpg-predict(lm.fit2,Auto))[-train]^2),2)

# We got a smaller value for MSE.
# What does that mean about this model compared to the first model we fit?

# Let's see if we can do better by creating a more flexible model.

lm.fit3=lm(mpg~poly(horsepower,3),data=Auto,subset=train)
round(mean((Auto$mpg-predict(lm.fit3,Auto))[-train]^2),2)

# Now let's look at the regression lines for all three models on the same plot.
# We will need to order the data and predictions to get the curve drawn properly.

plot(mpg~horsepower, data=Auto)
abline(lm.fit, lwd=2, col=2)
o = order(Auto$horsepower) # permutation - arranges variable in ascending order
lines(Auto$horsepower[o],predict(lm.fit2,newdata=data.frame(horsepower=Auto$horsepower[o])),
         lwd=2,col="blue")
lines(Auto$horsepower[o],predict(lm.fit3,newdata=data.frame(horsepower=Auto$horsepower[o])),
         lwd=2,col="green")
# add legend

# What can we say about the three models? Which one would you choose?

# Now lets fit the model using a different 50-50 train-test split and compare the MSEs.

set.seed(2)
train=sample(392,196)
lm.fit=lm(mpg~horsepower,data=Auto, subset=train)
mean((Auto$mpg-predict(lm.fit,Auto))[-train]^2)
lm.fit2=lm(mpg~poly(horsepower,2),data=Auto,subset=train)
mean((Auto$mpg-predict(lm.fit2,Auto))[-train]^2)
lm.fit3=lm(mpg~poly(horsepower,3),data=Auto,subset=train)
mean((Auto$mpg-predict(lm.fit3,Auto))[-train]^2)

# These results are consistent with our previous findings.
# However, there are some drawbacks to this method, namely:
#     validation estimate of test error can be highly variable;
#     only a subset of the data is used to fit the model;
#     and this tends to overestimate the test error rate.

# Leave-One-Out Cross-Validation (LOOCV)

# This is an approximately unbiased estimate for the test error,
# but it is highly variable since it is only based on one observation.

# 1. Setup
data <- Auto
k <- dim(Auto)[1]

# 2. Leave-one Out Cross-Validation Loop
fold_mse <- c()
for (i in 1:k) {
  # Split data into training and test sets
  test_set <- data[i, ]
  training_set <- data[-i, ]
  # Fit the linear model on the training set
  model <- lm(mpg ~ horsepower, data = training_set)
  # Predict values on the validation set
  predictions <- predict(model, newdata = test_set)
  # Calculate Mean Squared Error (MSE) for this fold
  fold_mse[i] <- mean((test_set$mpg - predictions)^2)
}

# 3. Aggregate Results
cv_mse <- mean(fold_mse)
cv_rmse <- sqrt(cv_mse)

# We can see how results vary with increasingly complex polynomial by adding
# another for loop for the lm() function; try polynomials ranging from x to x^10
max_degree <- 10

# Vector to store the final average CV MSE for each degree j
cv_mse_results <- numeric(max_degree)

# Outer Loop: Iterate through polynomial degrees (j = 1 to 10)
for (j in 1:max_degree) {
  # Temporary vector to store MSE for each of the k folds for the current degree j
  fold_mse <- numeric(k)
  # Inner Loop: Perform LOOCV
  for (i in 1:k) {
    # Split data into training and validation sets
    test_set <- data[i, ]
    training_set   <- data[-i, ]
    # Fit the linear model with a j-degree polynomial using raw=TRUE
    model <- lm(mpg ~ poly(horsepower, degree = j), data = training_set)
    # Predict values on the validation set
    predictions <- predict(model, newdata = test_set)
    # Calculate Mean Squared Error (MSE) for this fold
    fold_mse[i] <- mean((test_set$mpg - predictions)^2)
  }

  # Store the average MSE across all k folds for polynomial degree j
  cv_mse_results[j] <- mean(fold_mse)
}

# That took a bit of computing time and there are only 392 observations.
# What would you say from these results?

# Sometimes a graphic can be much more useful. Let's look at a plot of the error rates.

plot(x = 1:max_degree, y = cv_mse_results,
     type = "b",          # "b" means both points and lines
     pch = 19,            # Solid circles for points
     col = "darkblue",     # Line/point color
     lwd = 2,             # Line width
     xlab = "Polynomial Degree (j)",
     ylab = "Cross-Validated MSE",
     main = "Model Selection: CV Error vs. Model Complexity",
     xaxt = "n")         # Hide default x-axis to customize ticks

# Force integers (1 to 10) on the X-axis
axis(side = 1, at = 1:max_degree)


# There appears to be a sharp drop in the estimated test MSE between
# the linear and quadratic fits, but then no clear improvement from
# using higher-order polynomials.

# So, what are some pros and cons of this method?

# k-Folds Cross-Validation

# 1. Setup and Initialization
set.seed(42) # For reproducibility
k <- 5 # Number of folds
data <- Auto

# 2. Assign rows randomly to k folds
fold_ids <- sample(rep(1:k, length.out = nrow(data))) # Vector to store the Mean Squared Error (MSE) for each fold
fold_mse <- numeric(k)

# 3. Cross-Validation Loop
for (i in 1:k) { # Split data into training and validation sets
  test_set <- data[fold_ids == i, ]
  training_set <- data[fold_ids != i, ]
  # Fit the linear model on the training set
  model <- lm(mpg ~ poly(horsepower,2), data = training_set)
  # Predict values on the validation set
  predictions <- predict(model, newdata = test_set)
  # Calculate Mean Squared Error (MSE) for this fold
  fold_mse[i] <- mean((test_set$mpg - predictions)^2)
}

# 4. Aggregate Results
cv_mse <- mean(fold_mse)
cv_rmse <- sqrt(cv_mse)

# Let's look at increasingly complex polynomials again using 10 folds instead of LOOCV.

# YOU WRITE CODE

##need to combine the following 2 bunches of code using k-fold

for (i in 1:k) { # Split data into training and validation sets
  test_set <- data[fold_ids == i, ]
  training_set <- data[fold_ids != i, ]
  # Fit the linear model on the training set
  model <- lm(mpg ~ poly(horsepower,2), data = training_set)
  # Predict values on the validation set
  predictions <- predict(model, newdata = test_set)
  # Calculate Mean Squared Error (MSE) for this fold
  fold_mse[i] <- mean((test_set$mpg - predictions)^2)

  for (j in 1:max_degree) {
    # Temporary vector to store MSE for each of the k folds for the current degree j
    fold_mse <- numeric(k)
    # Inner Loop: Perform LOOCV
    for (i in 1:k) {
      # Split data into training and validation sets
      test_set <- data[i, ]
      training_set   <- data[-i, ]
      # Fit the linear model with a j-degree polynomial using raw=TRUE
      model <- lm(mpg ~ poly(horsepower, degree = j), data = training_set)
      # Predict values on the validation set
      predictions <- predict(model, newdata = test_set)
      # Calculate Mean Squared Error (MSE) for this fold
      fold_mse[i] <- mean((test_set$mpg - predictions)^2)
    }

# What do we notice here? What about speed of the algorithm?
