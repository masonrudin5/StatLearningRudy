# =====================================================================
# LAB: Generative Classification and Cross-Validation
# Models: LDA, QDA, Naive Bayes, and KNN
# =====================================================================

# Load required libraries
library(MASS)   # contains lda() and qda()
library(e1071)  # contains naiveBayes()
library(class)  # contains knn()

# Load the dataset
data(iris)

# ---------------------------------------------------------------------
# Part 1: Data Preparation
# ---------------------------------------------------------------------
set.seed(42)
n <- nrow(iris)

# Create a random permutation of row indices and reorder the dataset
shuffled_indices <- sample(1:n)
iris_shuffled <- iris[shuffled_indices, ]

# QUESTION 1: Why must we shuffle the iris dataset before partitioning it
# into folds for cross-validation? What would happen if we didn't?
# ANSWER:


# ---------------------------------------------------------------------
# Part 2: K-Fold Cross-Validation Setup
# ---------------------------------------------------------------------
K <- 5
folds <- cut(seq(1, n), breaks = K, labels = FALSE)

# Initialize empty numeric vectors to store the test error rates
lda_errors <- numeric(K)
qda_errors <- numeric(K)
nb_errors <- numeric(K)
knn_errors <- numeric(K)

# ---------------------------------------------------------------------
# Part 3: The Cross-Validation Loop
# ---------------------------------------------------------------------
for(i in 1:K) {

  # 1. Identify rows for the current test fold
  test_indices <- which(folds == i)

  # 2. Create training and test sets
  test_data <- iris_shuffled[???, ]
  train_data <- iris_shuffled[-???, ]

  # ---------------------------------------------------------
  # 3. LDA: Train, Predict, Calculate Error
  lda_fit <- lda(??? ~ ???, data = train_data)
  lda_predictions <- predict(lda_fit, newdata = ???)$class

  # Calculate misclassification rate (proportion of incorrect predictions)
  lda_errors[i] <- ???

    # ---------------------------------------------------------
  # 4. QDA: Train, Predict, Calculate Error
  qda_fit <- qda(??? ~ ???, data = train_data)
  qda_predictions <- predict(qda_fit, newdata = ???)$class
  qda_errors[i] <- ???

    # ---------------------------------------------------------
  # 5. Naive Bayes: Train, Predict, Calculate Error
  # Note: predict() for naiveBayes returns the class labels directly
  nb_fit <- naiveBayes(??? ~ ???, data = train_data)
  nb_predictions <- predict(nb_fit, newdata = ???)
  nb_errors[i] <- ???

    # ---------------------------------------------------------
  # 6. KNN: Train/Predict in one step, Calculate Error
  # Hint: knn() requires predictors (cols 1-4) separated from the true class (col 5)
  # Use k = 3 neighbors for this step
  knn_predictions <- knn(train = train_data[, ???],
                         test = test_data[, ???],
                         cl = train_data$???,
                         k = 3)
  knn_errors[i] <- ???
}

# ---------------------------------------------------------------------
# Part 4: Model Evaluation
# ---------------------------------------------------------------------
cv_results <- data.frame(
  Fold = 1:K,
  LDA_Error = lda_errors,
  QDA_Error = qda_errors,
  NB_Error = nb_errors,
  KNN_Error = knn_errors
)

print(cv_results)

cat("\nMean CV Error Rates:\n")
cat("LDA:         ", mean(???), "\n")
cat("QDA:         ", mean(???), "\n")
cat("Naive Bayes: ", mean(???), "\n")
cat("KNN (k=3):   ", mean(???), "\n")

# ---------------------------------------------------------------------
# Part 4.1: Self-Check
# ---------------------------------------------------------------------
# If you have filled in all the blanks correctly and used set.seed(42),
# your mean cross-validation error rates should exactly match the following:
#
# LDA Mean CV Error:         0.02
# QDA Mean CV Error:         0.02666667
# Naive Bayes Mean CV Error: 0.04
# KNN (k=3) Mean CV Error:   0.04
#
# Note: Because the iris dataset is small and easily separable, these
# error rates are very low (meaning 96% to 98% accuracy).
# ---------------------------------------------------------------------

# QUESTION 2: Based on the mean cross-validation error rates calculated above,
# which of the four models would you choose to predict the species of a newly
# discovered iris flower? Justify your answer. Is there a reason you might
# prefer a simpler model over a more complex one if their error rates were tied?
# ANSWER:

# ---------------------------------------------------------------------
# Part 5: Visualizing 2D Decision Boundaries
# ---------------------------------------------------------------------
# Select two features and set up the plot space limits
x_var <- iris$Petal.Length
y_var <- iris$Petal.Width

x_seq <- seq(min(x_var) - 0.5, max(x_var) + 0.5, length.out = 150)
y_seq <- seq(min(y_var) - 0.5, max(y_var) + 0.5, length.out = 150)
plot_grid <- expand.grid(Petal.Length = x_seq, Petal.Width = y_seq)

# Train 2D versions of the models
lda_2d <- lda(Species ~ Petal.Length + Petal.Width, data = iris)
qda_2d <- qda(Species ~ Petal.Length + Petal.Width, data = iris)

# Predict the species for every point on the grid
lda_grid_pred <- predict(lda_2d, plot_grid)$class
qda_grid_pred <- predict(qda_2d, plot_grid)$class
knn_grid_pred <- knn(train = iris[, c("Petal.Length", "Petal.Width")],
                     test = plot_grid, cl = iris$Species, k = 3)

# Convert categorical predictions to numeric matrices for the contour function
lda_z <- matrix(as.numeric(lda_grid_pred), nrow = length(x_seq), ncol = length(y_seq))
qda_z <- matrix(as.numeric(qda_grid_pred), nrow = length(x_seq), ncol = length(y_seq))
knn_z <- matrix(as.numeric(knn_grid_pred), nrow = length(x_seq), ncol = length(y_seq))

# Plotting
par(mfrow = c(1, 3))
species_colors <- c("setosa" = "red", "versicolor" = "green3", "virginica" = "blue")

plot(x_var, y_var, col = species_colors[iris$Species], pch = 19,
     xlab = "Petal Length", ylab = "Petal Width", main = "LDA")
contour(x_seq, y_seq, lda_z, add = TRUE, drawlabels = FALSE, lwd = 2)

plot(x_var, y_var, col = species_colors[iris$Species], pch = 19,
     xlab = "Petal Length", ylab = "Petal Width", main = "QDA")
contour(x_seq, y_seq, qda_z, add = TRUE, drawlabels = FALSE, lwd = 2)

plot(x_var, y_var, col = species_colors[iris$Species], pch = 19,
     xlab = "Petal Length", ylab = "Petal Width", main = "KNN (k=3)")
contour(x_seq, y_seq, knn_z, add = TRUE, drawlabels = FALSE, lwd = 2)
par(mfrow = c(1, 1))

# QUESTION 3: Look at the plots you just generated. Why are the decision
# boundaries for LDA perfectly straight, while the boundaries for QDA are curved?
# ANSWER:


# ---------------------------------------------------------------------
# Part 6: BONUS - Tuning the Hyperparameter 'k' in KNN
# ---------------------------------------------------------------------
# Write a script to find the optimal k value for KNN.
#
# Instructions:
# 1. Define a range of k values to test (e.g., k_values <- 1:20)
# 2. Create an empty vector to store the mean CV error for each k.
# 3. Create an OUTER loop that iterates through each value of k.
# 4. Inside the outer loop, create a temporary vector to hold fold errors.
# 5. Create an INNER loop to perform 5-fold CV (reusing your folds from Part 2).
# 6. Inside the inner loop, train/predict with knn() using the current k,
#    and calculate the error for that fold.
# 7. Outside the inner loop, calculate the mean of the 5 fold errors and
#    store it in your vector from Step 2.
# 8. Finally, plot your results (Mean CV Error vs. k) using plot() with type="b".

# [Write your tuning code here]


