# =====================================================================
# Logistic Regression, Linearity, and Multiple Predictors
# =====================================================================

# Load the required libraries
# If you don't have them installed, run: install.packages(c("Stat2Data", "lmtest"))
# If that doesn't work, you might need to run these two lines instead:
#   install.packages("remotes", repos = "https://cloud.r-project.org")
#   devtools::install_github("statmanrobin/Stat2Data")
library(Stat2Data)
library(ISLR)
library(lmtest)

# ---------------------------------------------------------------------
# Part 1: Binary Predictor (TMS Example)
# ---------------------------------------------------------------------
# Scenario: A study investigated whether a handheld device that sends a
# magnetic pulse into a person's head (TMS) is an effective treatment for
# migraines. 200 subjects were randomly assigned to TMS or a Placebo.

# 1. Create the dataset
tms_data <- data.frame(
  PainFree = c(rep(1, 39), rep(0, 61), rep(1, 22), rep(0, 78)),
  TMS = c(rep(1, 100), rep(0, 100))
)

cat("--- TMS and Pain-Free Table ---\n")
table(tms_data$PainFree, tms_data$TMS)

# 2. Fit the Logistic Regression Model
tms_fit <- glm(PainFree ~ TMS, data = tms_data, family = binomial)

cat("\n--- TMS Model Summary ---\n")
summary(tms_fit)

# 3. Interpret the Coefficient
odds_ratio <- exp(coef(tms_fit)["TMS"])
cat("\nOdds Ratio for TMS:", odds_ratio, "\n")
# The odds of being pain-free if you receive TMS are e^(0.8184) = 2.267
# times as high as when receiving the placebo.

# Note on Linearity: When a predictor is binary (0 or 1), the linearity
# assumption is automatically met because two points always perfectly
# define a straight line.

# ---------------------------------------------------------------------
# Part 2: Checking Linearity for a Discrete Predictor (Sleep Example)
# ---------------------------------------------------------------------
# Scenario: As teenagers grow older, sleep habits change. 446 teens
# (aged 14 to 18) were asked if they get at least 7 hours of sleep (1)
# or less than 7 hours (0).

# 1. Create the dataset
sleep_data <- data.frame(
  Sleep = c(rep(1, 296), rep(0, 150)),
  Age = c(rep(14, 34), rep(15, 79), rep(16, 77), rep(17, 65), rep(18, 41),
          rep(14, 12), rep(15, 35), rep(16, 37), rep(17, 39), rep(18, 27))
)

# 2. The Linearity Assumption (Empirical Logit Plot)
emplogitplot1(Sleep ~ Age, data = sleep_data,
              ngroups = 5, breaks = c(13, 14, 15, 16, 17, 18),
              main = "Empirical Logit Plot: Sleep vs. Age",
              xlab = "Age", ylab = "Log-Odds of Getting >= 7 Hours of Sleep")

# Observation: The points in the empirical logit plot follow a reasonably
# straight downward trend. Because this plot looks linear, it is appropriate
# to model the log(odds) of the data as a line.

# 3. Fit the Logistic Regression Model
sleep_fit <- glm(Sleep ~ as.factor(Age), data = sleep_data, family = binomial)

cat("\n--- Sleep Model Summary ---\n")
summary(sleep_fit)

# ---------------------------------------------------------------------
# Part 3: Checking Linearity for a Continuous Predictor (MedGPA Example)
# ---------------------------------------------------------------------
# Scenario: Relationship between college GPA and Med School Acceptance (1/0).

data(MedGPA)

# 1. The Linearity Assumption for Continuous Data
# For a continuous variable, we cannot simply take the log-odds at every
# single exact GPA (e.g., 3.81). Instead, emplogitplot1() automatically
# slices the continuous data into equal-sized bins (ngroups) to calculate
# the empirical log-odds.
emplogitplot1(Acceptance ~ GPA, data = MedGPA, ngroups = 5,
              main = "Empirical Logit Plot: Acceptance vs. GPA",
              xlab = "College GPA", ylab = "Log-Odds of Acceptance")

# Observation: The bins form a very clear, positive linear trend. The
# linearity condition is met.

# 2. Fit the Logistic Regression Model
med_fit <- glm(Acceptance ~ GPA, data = MedGPA, family = binomial)

cat("\n--- MedGPA Model Summary ---\n")
summary(med_fit)

# 3. Interpret the Continuous Coefficient (0.1 unit increase)
# For a continuous predictor, we interpret e^beta as the odds ratio for a
# 1-unit increase in X. However, a full 1.0 point increase in GPA is huge.
# We can adjust the interpretation to a 0.1 point increase by multiplying
# the coefficient by 0.1 before exponentiating.
beta_gpa <- coef(med_fit)["GPA"]
odds_ratio_01 <- exp(beta_gpa * 0.1)
cat("\nOdds Ratio for a 0.1 unit increase in GPA:", odds_ratio_01, "\n")

# The odds of being accepted into med school are roughly 1.73 times as high
# for every 0.1 point increase in GPA.

# 4. Visualizing the Logit vs. Probability Forms
# Recall that the logit form of the model is a straight line, while the
# probability form produces an S-shaped curve. We use type="link" for
# logit and type="response" for probability.
par(mfrow = c(1, 2))
xx <- seq(from = 2.6, to = 4.0, by = 0.01)

# Logit Form (Linear)
logit_preds <- predict(med_fit, newdata = data.frame(GPA = xx), type = "link")
plot(xx, logit_preds, type = "l", col = "blue", lwd = 2,
     xlab = "GPA", ylab = "Logit (Log-Odds of Acceptance)", main = "Logit Form")

# Probability Form (S-Curve)
# First plot the raw data points, then overlay the predicted probability curve
plot(MedGPA$GPA, MedGPA$Acceptance, pch = 19, col = "darkgray",
     xlab = "GPA", ylab = "Probability of Acceptance", main = "Probability Form")
prob_preds <- predict(med_fit, newdata = data.frame(GPA = xx), type = "response")
lines(xx, prob_preds, col = "red", lwd = 2)
par(mfrow = c(1, 1))

# ---------------------------------------------------------------------
# Part 4: Multiple Logistic Regression (Smarket Example)
# ---------------------------------------------------------------------
# Scenario: Predicting stock market Direction (Up/Down) using past returns
# (Lag1 through Lag5) and trading Volume.

data(Smarket)

# 1. Exploratory Data Analysis
# Fix the Direction factor to explicitly ensure R treats it correctly
Smarket$Direction <- as.factor(ifelse(Smarket$Direction == "Up", "Up", "Down"))

cat("\n--- Smarket Correlation Matrix (Excluding Direction) ---\n")
# Correlate all numeric columns (excluding the 9th column, Direction)
print(cor(Smarket[, -9]))

# The only substantial correlation is between Year and Volume.
plot(Smarket$Volume, main = "Stock Market Volume Over Time",
     xlab = "Days", ylab = "Volume (Billions)", col = "darkgreen")

# 2. Fit the Full Multiple Logistic Regression Model
full_fit <- glm(Direction ~ Lag1 + Lag2 + Lag3 + Lag4 + Lag5 + Volume,
                data = Smarket, family = binomial)

cat("\n--- Full Smarket Model Summary ---\n")
summary(full_fit)

# 3. Time-Based Validation Split
# In time-series data, it is better to train on the past and test on the future
# rather than randomly shuffling data. We will train on 2001-2004, test on 2005.
train_index <- (Smarket$Year < 2005)
Smarket_2005 <- Smarket[!train_index, ]
Direction_2005 <- Smarket$Direction[!train_index]

# 4. Fit a Reduced Model (Lag1 and Lag2 only)
# Looking at the full model, Lag1 and Lag2 had the smallest p-values.
reduced_fit <- glm(Direction ~ Lag1 + Lag2,
                   data = Smarket, family = binomial, subset = train_index)

# Predict on the 2005 holdout set
reduced_probs <- predict(reduced_fit, newdata = Smarket_2005, type = "response")
reduced_preds <- rep("Down", nrow(Smarket_2005))
reduced_preds[reduced_probs > 0.5] <- "Up"

# Confusion matrix and accuracy for the reduced model on the 2005 test set
cat("\n--- 2005 Test Set Confusion Matrix (Reduced Model) ---\n")
test_matrix <- table(Predicted = reduced_preds, Actual = Direction_2005)
print(test_matrix)

test_accuracy <- mean(reduced_preds == Direction_2005)
cat("\nTest Accuracy:", round(test_accuracy, 4), "\n")

# 5. Comparing Nested Models
# To statistically determine if dropping Lag3, Lag4, Lag5, and Volume was a
# good idea, we can use a Likelihood Ratio Test (LRT).
# The null hypothesis is that the dropped coefficients are all equal to zero.

cat("\n--- Likelihood Ratio Test ---\n")
# We use the anova() function with test="LRT" to compare the nested models.
# (Note: we must fit both models on the exact same dataset for this to work)
full_fit_train <- glm(Direction ~ Lag1 + Lag2 + Lag3 + Lag4 + Lag5 + Volume,
                      data = Smarket, family = binomial, subset = train_index)

anova(reduced_fit, full_fit_train, test = "LRT")
