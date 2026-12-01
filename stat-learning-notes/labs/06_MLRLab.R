# Multiple Linear Regression

library(MASS)
library(ISLR)
library(car)

# Multiple linear regression allows for more predictors to be
# added to the model. We will use the same function **lm()**
# with the general syntax **lm(y~ x1 + x2 + x3)** for a
# three predictor model. The **summary()** function will now show
# information about all the predictors.
# Let's continue with the **Boston** dataset and look at a couple examples.

summary(lm(medv~lstat+age, data=Boston))
summary(lm(medv~lstat+age+crim, data=Boston))

# We will interpret the results slightly differently.
# Now the hypothesis test being conducted for each predictor is whether or not
# that predictor is significant *with all other predictors present* in the model.

# We still want to know whether there is a relationship between
# the response and predictors, so we will use the
# F-statistic for that hypothesis test.

# We can use a shorthand to include all variables in the model.
summary(lm(medv~., data=Boston))

# We can also create a model with all variables except a particular variable.
# Based on the output above, if we were to implement backward elimination,
# which variable should we omit first? Let's see how to code that.

summary(lm(medv~.-age, data=Boston))

# We will explore variable selection techniques more thoroughly in Chapter 6.

# What if we are interested in using a qualitative predictor?
# Let's start by looking at an indicator (or dummy) variable with only 2 levels,
# where the variable takes on the value 1 if yes and 0 if no.
# An example in the **Boston** dataset is the variable **chas**,
# which takes on the value 1 if the tract of land bounds
# the Charles River and 0 otherwise.
# How would we write the general form of the model?

#BOARD WORK:


# Notice that for 2 levels, we only need one dummy variable. Now let's fit and interpret this model.

summary(lm(medv~chas, data=Boston))

# What would we predict as the median value of a home that is not on the Charles River?

# If a qualitative (categorical) variable has more than two levels, say *k* levels,
# how many dummy variables would we need? Why?

# BOARD WORK:

# We can also use one model to fit two lines and compare groups.
# We will include a quantitative and qualitative variable in the model.
# Let's look at the population level model to fit two lines with different intercepts.

# Now let's fit a model with different intercepts to predict **medv** from **chas** and **lstat**.

dummy.lm = lm(medv~lstat+chas, data=Boston)
summary(dummy.lm)

# This model produces parallel lines for the groups "on the Charles River" and
# "not on the Charles River". Using this model, what is the predicted median value
# for a home with **lstat** percent of 20 that is not on the Charles river?

#YOU WRITE CODE HERE: (Hint: use predict(...) function)

# Let's look at a plot of this model. First we will extract the coefficients from the model
# and then use the **abline()** function to plot each group.

dummy.coef = coef(dummy.lm)
dummy.coef
plot(medv~lstat, data=Boston, pch=16, col=chas+1)
abline(a=dummy.coef[1], b=dummy.coef[2], col=1,lwd=3)
abline(a=dummy.coef[1] + dummy.coef[3], b=dummy.coef[2], col=2,lwd=3)

# Another model can be fit to allow different intercepts and different slopes for groups.
# To do this, we will need to add an interaction term (multiplication of two predictors)
# as a predictor. Let's see what the general form of the model looks like.

# BOARD WORK:

# Now fit a single model that allows different intercepts and slopes
# for the the two groups "on the Charles river" and "not".

## There are two equivalent ways to fit this model in R:

#short cut
dummy.lm2 = lm(medv~lstat*chas, data=Boston)
summary(dummy.lm2)

#long cut
dummy.lm2 = lm(medv~lstat+chas+lstat:chas, data=Boston)
summary(dummy.lm2)

# What is the slope of the line to predict the median value of a house that is on the Charles River?

# Let's see what this plot looks like.

dummy.coef2 = coef(dummy.lm2)
plot(medv~lstat, data=Boston, pch=16, col=chas+1)
abline(a=dummy.coef2[1], b=dummy.coef2[2], col=1,lwd=3)
abline(a=dummy.coef2[1] + dummy.coef2[3], b=dummy.coef2[2]+dummy.coef2[4], col=2,lwd=3)

# We can also use an interaction term with two quantitative predictors.
# The interaction term allows the slope of one predictor to change for different values of the
# second predictor. This allows us to twist the surface we are fitting to the data.
# Let's look at the model using **lstat** and **age**.

summary(lm(medv~lstat*age,data=Boston))

# We may also want to add polynomial terms to a model.
# Let's start with a single quantitative predictor and add a squared term.
# What type of "line" are we now fitting to the data?

lm.fit2=lm(medv~lstat+I(lstat^2), data=Boston)
summary(lm.fit2)

# Note that we had to use the **I()** function since the **^** has a special meaning in a formula object.

# Now let's compare the fit of this quadratic model to the simple linear regression model.
# State the hypotheses for this test.

# We can use the **anova()** function to compare models with different predictors so long as one model is a subset of the other.

lm.fit=lm(medv~lstat, data=Boston)
anova(lm.fit,lm.fit2)

# Let's look at the diagnostic plots to check assumptions for the superior quadratic model.
par(mfrow=c(2,2))
plot(lm.fit2)

# We can also fit a higher order polynomial using the **poly()** function.
# For example, let's fit a 5th order polynomial.

lm.fit5=lm(medv~poly(lstat,5), data=Boston)
summary(lm.fit5)

# How do we compare if the 5th order is an improvement over the quadratic?
# State the hypotheses for this test.

# BOARD WORK
# YOU WRITE THE CODE HERE:


## We can't use abline(...) to superimpose this model on our data points,
# since it's not of the form y = mx+b
## Use the predict(...) function instead:


xx = seq(0,40,by=0.1)
yy = predict(lm.fit5, newdata=list(lstat=xx))

plot(medv~lstat, data=Boston, pch=16, col=chas+1)
#plot(Boston$lstat, Boston$medv, pch=16, col=Boston$chas+1) #alternative way to plot this
lines(xx,yy ,col='limegreen',lwd=4)

# When one model is not a subset of the other, we can compare other statistics to
# judge the quality of the model, for example AIC, BIC, or Adjusted R-squared.

# Let's revisit the full model with all predictors. If we are concerned that two
# or more predictor values may be closely related with one another, we can check the
# Variance Inflation Factor (VIF) for the predictors. If *collinearity* is present,
# the VIF will be large. As a very rough rule of thumb, we are usually concerned
# about collinearity if any VIF>5.

vif(lm(medv~., data=Boston))

# Here, we see that VIF for **rad** and **tax** are greater than 5.
# If we return to the description of all the variables, we can understand that
# perhaps the information for each of these variable may already be accounted
# for by other predictors in the dataset.
