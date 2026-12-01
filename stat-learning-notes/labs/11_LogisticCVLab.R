# =====================================================================
# Logistic Regression, Metrics, and Cross-Validation
# =====================================================================

# Load necessary libraries
library(ISLR)    # Contains the Weekly dataset
library(pROC)    # For the ROC curve

# Load the data
data(Weekly)

# ---------------------------------------------------------------------
# Part 1: Fitting the Logistic Regression Model
# ---------------------------------------------------------------------
# Fit a logistic regression model predicting Direction from Lag1 and Lag2.
# Hint: Don't forget to specify the family for logistic regression!
log_model <- glm(Direction ~ Lag1 + Lag2, data = Weekly, family = binomial)

# View the model summary
summary(log_model)

# Check the contrasts to see how R coded the categorical response
contrasts(Weekly$Direction)

# ---------------------------------------------------------------------
# Part 2: Predictions, Accuracy, and Precision
# ---------------------------------------------------------------------
# 1. Get predicted probabilities for the training data
# Hint: Which type returns probabilities?
predicted_probs <- predict(log_model, type = "response")

# 2. Convert probabilities to class labels using a 0.5 threshold
predicted_classes <- ifelse(predicted_probs > 0.5, "Up", "Down")

# 3. Create a Confusion Matrix
conf_matrix <- table(Predicted = predicted_classes, Actual = Weekly$Direction)
print(conf_matrix)

# 4. Extract metrics from the confusion matrix
TP <- conf_matrix["Up", "Up"]
TN <- conf_matrix["Down", "Down"]
FP <- conf_matrix["Up", "Down"]
FN <- conf_matrix["Down", "Up"]

# 5. Calculate Accuracy and Precision
accuracy <- (TP + TN) / sum(conf_matrix)
precision <- TP / (TP + FP)

cat("\nTraining Accuracy: ", round(accuracy, 4))
cat("\nTraining Precision:", round(precision, 4), "\n")

# ---------------------------------------------------------------------
# Part 3: The ROC Curve
# ---------------------------------------------------------------------
# Create the ROC object using the true labels and the predicted probabilities
roc_curve <- roc(response = Weekly$Direction,
                 predictor = predicted_probs,
                 levels = c("Down", "Up"))

# Plot the ROC curve
plot(roc_curve, col = "darkblue", lwd = 2,
     main = "ROC Curve: Predicting Market Direction")

# Calculate the Area Under the Curve (AUC)
auc(roc_curve)

# ---------------------------------------------------------------------
# Part 4: K-Fold Cross-Validation
# ---------------------------------------------------------------------
set.seed(42)
n <- nrow(Weekly)
K <- 5

# Shuffle the data and assign folds
shuffled_indices <- sample(1:n)
Weekly_shuffled <- Weekly[shuffled_indices, ]
folds <- cut(seq(1, n), breaks = K, labels = FALSE)

# Initialize vectors to store the metrics for each fold
cv_accuracy <- numeric(K)
cv_precision <- numeric(K)

# The K-Fold Loop
for(i in 1:K) {

  # Split data into training and test sets
  test_indices <- which(folds == i)
  test_data <- Weekly_shuffled[???, ]
  train_data <- Weekly_shuffled[-???, ]

  # Fit the model on the training fold
  cv_model <- glm(Direction ~ Lag1 + Lag2, data = ???, family = "binomial")

  # Predict probabilities on the test fold
  test_probs <- predict(cv_model, newdata = ???, type = "response")

  # Classify using a 0.5 threshold
  test_preds <- ifelse(test_probs > 0.5, "Up", "Down")

  # Calculate confusion matrix components manually for the test fold
  TP_fold <- sum(test_preds == "Up" & test_data$Direction == "Up")
  TN_fold <- sum(test_preds == "Down" & test_data$Direction == "Down")
  FP_fold <- sum(test_preds == "Up" & test_data$Direction == "Down")

  # Store Accuracy
  cv_accuracy[i] <- (TP_fold + TN_fold) / nrow(test_data)

  # Store Precision (with a check to avoid dividing by zero)
  if ((TP_fold + FP_fold) > 0) {
    cv_precision[i] <- TP_fold / (TP_fold + FP_fold)
  } else {
    cv_precision[i] <- 0
  }
}

cat("\nMean K-Fold CV Accuracy: ", mean(cv_accuracy))
cat("\nMean K-Fold CV Precision:", mean(cv_precision), "\n")

# ---------------------------------------------------------------------
# Part 5: Leave-One-Out Cross-Validation (LOOCV)
# ---------------------------------------------------------------------
# Initialize an empty character vector to store our predictions
loocv_predictions <- character(n)

# The LOOCV Loop
for (i in 1:n) {

  # Fit a logistic regression model using all BUT the i-th observation
  loocv_model <- glm(Direction ~ Lag1 + Lag2, data = Weekly[???, ], family = "binomial")

  # Compute the predicted probability for the held-out i-th observation
  pred_prob <- predict(loocv_model, newdata = Weekly[???, ], type = "response")

  # Classify using a 0.5 threshold and store it in our predictions vector
  loocv_predictions[i] <- ifelse(pred_prob > 0.5, "Up", "Down")
}

# Generate the Confusion Matrix comparing the n predictions to the n actual directions
loocv_conf_matrix <- table(Predicted = ???, Actual = ???)

cat("\nLOOCV Confusion Matrix:\n")
print(loocv_conf_matrix)

# Calculate LOOCV Accuracy and Precision from the matrix
loocv_accuracy <- sum(diag(loocv_conf_matrix)) / sum(loocv_conf_matrix)
loocv_precision <- loocv_conf_matrix["Up", "Up"] / (loocv_conf_matrix["Up", "Up"]
                                                    + loocv_conf_matrix["Up", "Down"])

cat("\nLOOCV Accuracy: ", round(loocv_accuracy, 4))
cat("\nLOOCV Precision:", round(loocv_precision, 4), "\n")

