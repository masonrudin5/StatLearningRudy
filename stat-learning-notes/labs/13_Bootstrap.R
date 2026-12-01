# --------------------------------------------------------------
# The Bootstrap
# --------------------------------------------------------------

# probability that a bootstrap sample of size $N=100$ contains the $j$th observation
store=rep(NA, 10000)
for(i in 1:10000) {
  store[i]=sum(sample (1:100, rep=TRUE)==4) > 0
}
mean(store)

1-1/exp(1)

# plot of 1-1/e^n for n=1 to 100
library(tidyverse)

n <- 1:100

data.frame(n, prob_j_included = 1 - (1 - 1/n)^n) %>%
  ggplot(aes(x = n, y = prob_j_included)) +
  geom_line(linewidth = 1) +
  geom_hline(aes(yintercept = 1 - 1/exp(1), col = "1 - 1/e")) +
  scale_x_continuous(limits = c(0, 100)) +
  scale_y_continuous(limits = c(0.5, 1)) +
  scale_color_manual(values = c("green")) +
  labs(title = "Bootstrap Sampling - Probability obs. j included", y = "Probability", col = "")

# --------------------------------------------------------------
# Apply the Bootstrap to Portfolio dataset to follow example in book
# --------------------------------------------------------------

library(ISLR)
data(Portfolio)

# create function to calculate statistic of interest (alpha)
alpha.fn <- function(data , index) {
  X <- data$X[index]
  Y <- data$Y[index]
  # equation (5.6) on p.209 of ISLR 2Ed.
}

# test the function
alpha.fn(Portfolio , 1:100)

# Code the bootstrap by building a FOR loop in which you:
#   1. sample the original data N times with replacement
#   2. calculate the statistic of interest
#   3. repeat many times (e.g., B=10,000)

B <- ???
n_port <- nrow(???)
alpha_store <- numeric(B)

set.seed(7)
for(i in 1:???) {
  # 1. Sample the original data n times with replacement
  boot_index <- sample(x = 1:???, size = ???, replace = ???)

  # 2. Calculate the statistic of interest
  alpha_store[i] <- alpha.fn(data = Portfolio, index = ???)
}

# Standard error is the standard deviation of the bootstrap estimates
se_alpha <- ???(alpha_store)
cat("Bootstrap SE for alpha:", se_alpha, "\n")

# --------------------------------------------------------------
# Estimating the Accuracy of a Linear Regression Model
# --------------------------------------------------------------

boot.fn <- function(data , index) coef(lm(mpg ~ horsepower,
                                          data = data , subset = index))
# test the function
boot.fn(Auto, 1:392)

# test the function while sampling with replacement 1 time
set.seed(1)
boot.fn(Auto, sample(???, ???, replace=???))

#  Use a for loop to compute the standard errors of 1000 bootstrap estimates
#  for the intercept and slope terms
B_auto <- ???
n_auto <- nrow(???)

beta0_store <- numeric(B_auto)
beta1_store <- numeric(B_auto)

set.seed(1)
for(i in 1:???) {
  boot_index <- sample(1:???, ???, replace = ???)
  boot_coefs <- boot.fn(Auto, boot_index)

  # Store the intercept and slope
  # Hint: boot_coefs contains both coefficients. Subset it to store them separately.
  beta0_store[i] <- boot_coefs[???]
  beta1_store[i] <- boot_coefs[???]
}

# Calculate standard errors
se_beta0 <- ???
se_beta1 <- ???

cat("Bootstrap SE for beta_0 (intercept):", se_beta0, "\n")
cat("Bootstrap SE for beta_1 (slope):", se_beta1, "\n")

# --------------------------------------------------------------
# Try the bootstrap technique using the **iris** dataset
# Use B=10,000 to find confidence intervals for
#   (a) median Sepal.Length, and
#   (b) median Sepal.Width and
#   (c) the correlation, coefficient between these two variables
# --------------------------------------------------------------

data(iris)
# create a single function that takes as input "data" and "indices"
# to calculate the three statistics of interest
iris.fn <- function(data, index) {
  d <- data[???, ] # apply the index to the rows
  c(
    med_length = ???(d$Sepal.Length),
    med_width = ???,
    correlation = ???(d$Sepal.Length, ???)
  )
}

set.seed(123) # for reproducibility

# Create variables to store number of Bootstrap samples and number of observations
B_iris <- ???
n_iris <- ???

# Create a matrix to store the 3 statistics across 10,000 runs
iris_store <- matrix(???, nrow = ???s, ncol = ???)
colnames(iris_store) <- c("Median_Length", "Median_Width", "Correlation")

# Write the bootstrap loop
for(i in 1:???) {
  boot_index <- sample(1:???, ???, replace = ???)
  iris_store[i, ] <- iris.fn(data = ???, index = ???)
}

# Calculate 95% Confidence Intervals using the 2.5th and 97.5th percentiles
# Hint: Use the quantile() function
ci_med_length <- quantile(iris_store[, "Median_Length"], probs = c(???, ???))
ci_med_width <- ???
ci_correlation <- ???

# ---------------------------------------------------------------------
# Self-Check
# ---------------------------------------------------------------------
# If you have filled in all the blanks correctly and used set.seed(123),
# your 95% CIs should exactly match the following:
#
# Median Sepal.Length:         (5.6, 6.0)
# Median Sepal.Length:         (3.0, 3.1)
# Correlation:                 (-0.262, 0.0319)
# ---------------------------------------------------------------------
