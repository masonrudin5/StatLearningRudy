###############################################################################
## Simple Linear Regression
###############################################################################


## ---------------------------------------------------------------------------
## Setup: load libraries and get to know the data
## ---------------------------------------------------------------------------

library(MASS)
library(ISLR)

# View(Boston)
?Boston
names(Boston)
head(Boston)


## ---------------------------------------------------------------------------
## Visualizing the data
## ---------------------------------------------------------------------------

## Suppose we are only interested in the variables `crim`, `tax`, `lstat`,
## and `medv`. Make a scatterplot matrix for a pairwise visual comparison of
## these variables.

# write the code
boston_selected <- Boston[,c('crim','tax', 'lstat', 'medv')]
dim(boston_selected)
plot(boston_selected)
pairs(boston_selected)

## ---------------------------------------------------------------------------
## Fitting the model
## ---------------------------------------------------------------------------

## To perform least squares linear regression we use lm(), with the general
## format lm(y ~ x, data). Suppose we want to predict the median value (medv)
## of a home in Boston from the percent of lower status of the population
## (lstat).


## ** CHECK YOUR UNDERSTANDING
## 1. How would we write the general form, or population level, model?
##* medv= b_0 + b_1 *lstat + epsilon

## Let's use R to fit the model.

lm.fit = lm(medv ~ lstat)          ## <-- this line will produce an error

## Why do we get an error?
#there is no dataset attached or place to look for these variables

## There are a couple of options for fixing it.
## Option 1: attach the data frame we want to work with.

attach(Boston)
lm.fit = lm(medv ~ lstat)

## Recall that R is case sensitive, so we need to be sure we attach the correct
## dataset. We also have to be careful to detach when we are done so we are
## using the "right" data.

detach(Boston)

## Option 2 (preferred): add the data argument to the lm function.

# write the code
lm.fit = lm(medv~lstat, boston_selected)   #this is the regresion here
lm.fit

## ---------------------------------------------------------------------------
## Inspecting the model
## ---------------------------------------------------------------------------

lm.fit

## ** CHECK YOUR UNDERSTANDING
## 2. How would we write the fitted model?
##medv appporxx 34.55 - 0.95 * lstat
## 3. How would we interpret the slope in context?
##a one unit increase in lstat is assocoated with a 0.95 decrease in medV.
##* intercept is medium value when lstat is 0 or poverty.

## ---------------------------------------------------------------------------
## Checking assumptions
## ---------------------------------------------------------------------------

## How do we know if the assumptions of the model have been met?
## Let's look at some diagnostic plots.

par(mfrow = c(2, 2))
plot(lm.fit)
par(mfrow = c(1, 1))

## ** CHECK YOUR UNDERSTANDING
## 4. What do you think?
 ##*Linearity: this is not a valid assumtion/ There is a trend in the
 ##*residuel vs fitted value plot
 ##*Mean of error is 0(epsilon): this seems safe; the residuals appear
 ##*to have mean 0
 ##*Constant variance: Nope! variance of residuals appears to increase as fitted increases
 ##*Normality of Errors(epsilon): Invalid. The assumption is invalid. The points on
 ##*the Q-Q plot don't reside on the line. Getting larger residuals more frequently
 ##*then in a normal distribution.
 ##*
 ##*

## ---------------------------------------------------------------------------
## Summarizing the fit
## ---------------------------------------------------------------------------

## Regardless, let's continue with this example for illustration. We can use
## summary() to learn more about the fitted model.

summary(lm.fit)

##*Will give the 5 numner summary of residuals
##*will give estimate, standard error, t value, p value. these are all related look in book
##*this is telling us that the null hypothesis is rejected in this.

## ** CHECK YOUR UNDERSTANDING
## 5. Is `lstat` a significant predictor of `medv`?
##    Yes. The p value is extremely small
##
## 6. What proportion of variability of `medv` is explained by using `lstat`
##    as a predictor?
##      54.24%
##
## 7. Predict the median value of a home where 10% of the population is in
##    the lower status.
##     y approx 34.55 - 0.95x
##     34.55 - 0.95 * 10 = 25.05
##
## 8. On average, how much do our estimates differ from the actual value?
##    In other words, on average, how far off are our predictions?
##    6.216

## ---------------------------------------------------------------------------
## Confidence intervals for the coefficients
## ---------------------------------------------------------------------------

## ** CHECK YOUR UNDERSTANDING
## 9. Construct a 95% confidence interval for the slope of the regression
##    line. What pieces of information do we need to construct the CI?
##
## We can approximate the 95% CI using  beta_hat +/- 2 * SE(beta_hat).

# write the code
CI <- c(-0.95005 - 2 * 0.03873, -0.95005 + 2 * 0.03873)
CI

## The *exact* answer can be found using quantiles. Let's see how we can use
## the objects from the summary() output to have R make some computations.

names(lm.fit)
names(summary(lm.fit))

## How can we access the needed information to construct the CI?

alpha = 0.05
lower = summary(lm.fit)$coefficients[2, 1] -
  qt(1 - alpha/2, nrow(Boston) - 2) * summary(lm.fit)$coefficients[2, 2]
##*finds the quantile of the t-distribution and inputs it
upper = summary(lm.fit)$coefficients[2, 1] +
  qt(1 - alpha/2, nrow(Boston) - 2) * summary(lm.fit)$coefficients[2, 2]
cat("(", lower, ", ", upper, ")\n", sep = "")

## We can also construct confidence intervals for the estimates of the betas
## using confint(). this is equal to the above code.

confint(lm.fit)

## Notice this provides the 95% confidence intervals for both estimates.
## How could we construct 80% confidence intervals?

# write the code
confint(lm.fit, level = 0.8)  ##* this gives an 80% condifence interval. tradeoff between confidence and the interval

## We can see output similar to just calling lm.fit by retrieving the
## coefficients. give us straight from the fit

coef(lm.fit)


## ---------------------------------------------------------------------------
## Prediction
## ---------------------------------------------------------------------------

## Now let's make some predictions using predict().

# predict(lm.fit)   ## uncomment and run -- what is happening here?
## This is making predictions from the model on the entire data set

## How do we make predictions for specific values of lstat?

predict(lm.fit, data.frame(lstat = c(5, 10, 15)), interval = "confidence")
## in this context it is predicting house price at certain povery levels.

## What if we change the interval argument to "prediction"?

predict(lm.fit, data.frame(lstat = c(5, 10, 15)), interval = "prediction")

## ** CHECK YOUR UNDERSTANDING
## 10. What is the difference between a "confidence interval" and a
##     "prediction interval"?
##   Confidence only accounts for uncertainty in the model estimation
##* (Making it a confidence interval for the average responses).
##* Using prediction accounts for the non-model uncertainty(epsilon)

## 11. What is the difference between a confidence interval for a regression
##     parameter and a confidence interval for the mean response at a given
##     predictor value?
##*    the former is an interval which we believe contains the true value of the
##*    parameter, the latter is an interval which we velieve contains
##*    the average response.


## ---------------------------------------------------------------------------
## Plotting the fit
## ---------------------------------------------------------------------------

## Let's plot the original data and add the least squares regression line
## using abline().

plot(Boston$lstat, Boston$medv)                  ## this line will produce an error
abline(lm.fit)

## Why do we get an error? Fix it.


# write the code

## We could plot any line with abline(a, b) where a is the intercept and b is
## the slope. We can also use other arguments to change the type and color.

plot(Boston$lstat, Boston$medv)
abline(lm.fit, lwd = 3)
abline(lm.fit, lwd = 3, col = "red")

## Changing arguments in plot(), we can also change the color, point symbols,
## etc. for the original data.

plot(Boston$lstat, Boston$medv, col = "red")
plot(Boston$lstat, Boston$medv, pch = 20)
plot(Boston$lstat, Boston$medv, pch = "+")

## Here are some of the point symbols (markers) that are available.

plot(1:20, 1:20, pch = 1:20)       # 20 different markers


## ---------------------------------------------------------------------------
## Residuals and leverage
## ---------------------------------------------------------------------------

## We can use residuals() to compute the residuals from the linear regression
## fit. This produces the Residuals vs. Fitted plot we saw previously, used to
## check linearity and constant variance.

plot(predict(lm.fit), residuals(lm.fit))

## We can use qqnorm() along with the residuals to check normality.

qqnorm(residuals(lm.fit))
qqline(residuals(lm.fit), col = "steelblue")

## Leverage measures how far an x-value is from the center (mean) of the x's.
## Points with high leverage have especially large influence on the least
## squares line. We can use which.max() to see which observation is farthest
## from the mean in the x direction.

which.max((Boston$lstat - mean(Boston$lstat))^2)

## The function hatvalues() computes the leverage of each observation.

plot((Boston$lstat - mean(Boston$lstat))^2, hatvalues(lm.fit))
# axes are linear combos of one another

## We can also look at the Leverage vs. Residuals plot.

plot(hatvalues(lm.fit), residuals(lm.fit))

## Coupling hatvalues() with which.max() we see which observation has the
## highest leverage.

which.max(hatvalues(lm.fit))


## ---------------------------------------------------------------------------
## A qualitative (categorical) predictor
## ---------------------------------------------------------------------------

## What if we had a qualitative (categorical) predictor? Are there any
## qualitative predictors in our dataset? How could we find out?
## Why is B0 and B1x. What if B1x is always either 0 or 1?

# write the code

## ** CHECK YOUR UNDERSTANDING
## 12. What is the population level model to predict median home value using
##     only the Charles River dummy variable?

## Let's fit that model.

# write the code
