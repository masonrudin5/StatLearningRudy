# Ensemble Methods Lab: Bagging, Random Forests, and Boosting

library(ISLR)
library(MASS)
library(randomForest)

# We will again use the Boston dataset in the MASS library
# to predict medv from the available features.
data(Boston)

# Select training sample
set.seed(1)
train = sample(1:nrow(???), nrow(???) / 2) 
boston.test = Boston[-???, "medv"]

# --------------------------------------------------------------
# PART 1: Bagging
# --------------------------------------------------------------
# Bagging is just a random forest that uses all predictors at every split.
# Hint: How many total predictors are in the Boston dataset?
bag.boston = randomForest(medv ~ ., data = Boston, subset = train, mtry = ???, importance = TRUE) 
bag.boston

# Q: Calculate the in-sample training MSE.
in_sample_mse = mean((predict(???) - Boston$medv[???])^2)
in_sample_mse
# CHECK: If coded correctly, your in-sample MSE should be approx 11.33.

# Q: How far off are we on average in-sample?
# YOUR ANSWER HERE:

# Q: Explain the "% Var explained" output (e.g., ~85.3%). How is it analogous to R^2?
# Calculate it manually using the variance of the training response:
1 - (??? / var(Boston$medv[???]))

# Check out-of-sample testing error
yhat.bag = predict(bag.boston, newdata = Boston[-???, ])
plot(yhat.bag, boston.test)
abline(0, 1)

test_mse_bag = mean((??? - ???)^2) 
test_mse_bag
# CHECK: Your test MSE for bagging should be approx 23.46. 

# --------------------------------------------------------------
# (Optional) Visualize a tree from bagging
# Requires: devtools, plotrix, reprtree (from github)
# --------------------------------------------------------------
# options(repos='http://cran.rstudio.org')
# cran.packages = c('devtools','plotrix','randomForest','tree')
# to.install = setdiff(cran.packages, installed.packages()[,1])
# if(length(to.install)>0) install.packages(to.install)
# if(!('reprtree' %in% installed.packages())) devtools::install_github('munoztd0/reprtree')
# library(reprtree)
# reprtree:::plot.getTree(bag.boston, cex=.7)
# Note: This draws ONE individual tree grown during bagging. The final prediction 
# is the *average* over all 500 trees.

# --------------------------------------------------------------
# PART 2: Bagging with fewer trees
# --------------------------------------------------------------
# Grow a bagged model using only 25 trees
bag.boston25 = randomForest(medv ~ ., data = Boston, subset = train, mtry = ???, ntree = ???)
bag.boston25

yhat.bag25 = predict(bag.boston25, newdata = Boston[-train, ])
test_mse_bag25 = mean((??? - ???)^2) 
test_mse_bag25

# Q: Is the testing MSE better or worse than when we grew 500 trees?
# YOUR ANSWER HERE:


# --------------------------------------------------------------
# PART 3: Random Forest
# --------------------------------------------------------------
set.seed(1)
# Restrict the model to trying only 6 randomly selected features at each split
rf.boston = randomForest(medv ~ ., data = Boston, subset = train, mtry = ???, importance = TRUE) 
yhat.rf = predict(rf.boston, newdata = Boston[-train, ])

plot(yhat.rf, boston.test)
abline(0, 1)

test_mse_rf = mean((??? - ???)^2) 
test_mse_rf
# CHECK: Your test MSE for the random forest should be approx 19.62.

# Variable Importance
importance(rf.boston) 
varImpPlot(rf.boston)

# Q: What is the difference between %IncMSE and IncNodePurity?
# YOUR ANSWER HERE:


# --------------------------------------------------------------
# PART 4: Boosting
# --------------------------------------------------------------
library(gbm)

set.seed(1)
# Fit a boosted tree model. Hint: What distribution is used for continuous outcomes?
boost.boston = gbm(medv ~ ., data = Boston[???, ], distribution = "???",
                   n.trees = 5000, interaction.depth = 4)

summary(boost.boston)

# Q: Notice the "rel.inf" column in the summary. What does it sum to, and what does it mean?
sum(summary(boost.boston)$???)
# YOUR ANSWER HERE:


# Generate Partial Dependence Plots for the top two variables
par(mfrow=c(1,2))
plot(boost.boston, i = "???") 
plot(boost.boston, i = "???")
par(mfrow=c(1,1))

# Out of sample testing MSE
# Note: You MUST specify n.trees in the predict function for gbm!
yhat.boost = predict(boost.boston, newdata = Boston[-???, ], n.trees = ???)
test_mse_boost = mean((??? - ???)^2) 
test_mse_boost
# CHECK: Your test MSE for boosting should be approx 18.85.

# Try a different configuration (tuning the shrinkage/learning rate parameter)
# Fit a new model with shrinkage = 0.01
boost.boston2 = gbm(medv ~ ., data = Boston[train, ], distribution = "???",
                    n.trees = 5000, shrinkage = ???, interaction.depth = 4)

yhat.boost2 = predict(boost.boston2, newdata = Boston[-train, ], n.trees = 5000)
test_mse_boost2 = mean((??? - ???)^2)
test_mse_boost2

# Try some other configurations and comment on your observations.