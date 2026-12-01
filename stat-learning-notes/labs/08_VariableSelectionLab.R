# ==========================================
# SETUP & DATA PREPARATION (PROVIDED)
# ==========================================
library(ISLR)
Hitters <- na.omit(Hitters)
data <- Hitters

# Identify predictors by excluding the response 'Salary'
X <- data[, names(data) != "Salary"]
p <- ncol(X)
predictor_names <- colnames(X)
n <- nrow(data)

# Pre-calculate shared constants needed for metric evaluation
tss <-
full_model <-
names(summary(full_model))
sigma_hat_sq <-
k_seq <- 1:p

# ==========================================
# TASK 1: FORWARD STEPWISE SELECTION
# ==========================================

# --- EXERCISE 1A: THE MANUAL APPROACH ---
# Imagine we already selected "Hits". How do we test adding "AtBat" vs "Runs"?

# Candidate 1: AtBat
model_1 <- lm(Salary ~ Hits + AtBat, data = data)
rss_1 <- sum(model_1$residuals^2)

# Candidate 2: Runs
model_2 <- lm(Salary ~ Hits + Runs, data = data)
rss_2 <- sum(model_2$residuals^2)

# Which is better? The lower RSS wins!



# --- EXERCISE 1B: THE AUTOMATED LOOP ---
selected_features <- c() # Start with an empty shopping cart
forward_models <- list() # Our "filing cabinet" for the best models

for(k in 1:p) {
  # 1. Identify which predictors have NOT been added yet
  # Hint: setdiff(A, B) keeps things in A that are not in B
  remaining_features <- ???

  best_rss_this_step <- Inf
  best_candidate <- NULL

  # 2. Test adding each remaining predictor ONE at a time
  for(candidate in remaining_features) {

    # 3. Temporarily combine our already selected features with this new candidate
    current_features <- c(???, ???)

    # 4. Use the Subsetting Trick: isolate Salary and current features
    columns_to_keep <- c("Salary", ???)
    temp_data <- data[, columns_to_keep]

    # 5. Fit the model and calculate RSS
    model_fit <- lm(??? ~ ., data = ???)
    current_rss <- sum(model_fit$residuals^2)

    # 6. Check if this candidate gives a lower RSS than others we've tested this step
    if(current_rss < ???) {
      best_rss_this_step <- ???
      best_candidate <- ???
    }
  }

  # 7. Permanently add the best candidate to our selected features
  selected_features <- c(selected_features, ???)

  # 8. File the model away
  forward_models[[k]] <- list(features = selected_features, rss = best_rss_this_step)
}

# ==========================================
# TASK 2: BACKWARD STEPWISE SELECTION
# ==========================================
# 1. Start with a FULL cart
selected_features <- ???
backward_models <- list()
backward_models[[p]] <- list(features = selected_features, rss = sum(full_model$residuals^2))

# 2. Loop backwards from 18 down to 1
for(k in (p - 1):1) {
  best_rss_this_step <- Inf
  worst_candidate <- NULL

  for(candidate in selected_features) {

    # 3. Temporarily REMOVE the candidate from our selected features
    current_features <- setdiff(???, ???)

    # 4. Use the Subsetting Trick
    columns_to_keep <- c("Salary", current_features)
    temp_data <- data[, columns_to_keep]

    # 5. Fit the model and calculate RSS
    model_fit <- lm(Salary ~ ., data = temp_data)
    current_rss <- sum(model_fit$residuals^2)

    # 6. Did removing this variable result in the lowest RSS drop?
    if(current_rss < best_rss_this_step) {
      best_rss_this_step <- current_rss
      worst_candidate <- candidate
    }
  }

  # 7. Permanently evict the worst candidate
  selected_features <- setdiff(selected_features, ???)
  backward_models[[k]] <- list(features = selected_features, rss = best_rss_this_step)
}

# ==========================================
# TASK 3: BEST SUBSET SELECTION
# ==========================================

# --- EXERCISE 3A: DEMYSTIFYING combn() ---
# Before writing the loop, run this toy example to see how R generates combinations.
toy_vars <- c("A", "B", "C", "D")

# How many combination of 2 predictors are there?
# use choose()

# What are all the combinations of size 2?
my_combos <- # use combn()
my_combos

# Notice that this returns a matrix. Each COLUMN is a unique model combination.
# To extract the features for the 3rd model (column 3), we subset like this:
model_3_features <- my_combos[, 3]
model_3_features


# --- EXERCISE 3B: THE LOOP ---
rss_vals <- rep(NA, p)
best_subset_models <- list()

for(k in 1:p) {
  # Generate a matrix of all possible combinations for size k
  combinations <- combn(predictor_names, k)
  num_combinations <- ncol(combinations)

  best_rss_for_k <- Inf
  best_features_for_k <- NULL

  for(j in 1:num_combinations) {

    # 1. Extract the j-th column to get the features for this combination
    current_features <- combinations[, ???]

    # 2. Use the Subsetting Trick
    columns_to_keep <- c("Salary", ???)
    temp_data <- data[, ???]
    model_fit <- lm(??? ~ ., data = ???)

    # 3. Get RSS and check for a new high score
    current_rss <- sum(???$residuals^2)

    if(current_rss < best_rss_for_k) {
      best_rss_for_k <- current_rss
      best_features_for_k <- ???
    }
  }

  rss_vals[k] <- best_rss_for_k
  best_subset_models[[k]] <- list(features = best_features_for_k, rss = best_rss_for_k)
}

# Algebraic metric calculation (Provided)
subset_metrics <- data.frame(
  k_predictors = k_seq,
  RSS = rss_vals,
  Adj_R2 = 1 - (rss_vals / (n - k_seq - 1)) / (tss / (n - 1)),
  Cp = (1/n) * (rss_vals + 2 * k_seq * sigma_hat_sq),
  BIC = (1 / (n * sigma_hat_sq)) * (rss_vals + log(n) * k_seq * sigma_hat_sq)
)

# ==========================================
# TASK 4: IDENTIFY THE BEST MODELS
# ==========================================
# Use which.min() or which.max() to find the optimal 'k' for each metric

cat("\n--- BEST SUBSET SELECTION ---\n")
# Hint: Use which.max() or which.min() for appropriate "best" choice of statistic
best_k_bic <- ???(subset_metrics$BIC)
best_k_cp  <- ???(subset_metrics$Cp)
best_k_adj <- ???(subset_metrics$Adj_R2)

cat("BIC optimal k:", best_k_bic, "| Cp optimal k:", best_k_cp, "| Adj R2 optimal k:", best_k_adj, "\n")


# ==========================================
# TASK 5: EXTRACT FEATURES AND COEFFICIENTS
# ==========================================
# 1. Extract the exact feature names for the model chosen by BIC (using Best Subset)
optimal_features <- best_subset_models[[???]]$features

# 2. Build one final temporary dataset using those features
columns_to_keep <- c("Salary", ???)
final_temp_data <- data[, ???]

# 3. Fit the final linear model
final_model <- lm(Salary ~ ., data = ???)

# 4. Extract and print the coefficients (betas)
# Hint: Use the coef() function
final_coefficients <- ???(final_model)

cat("\nOptimal features based on BIC:\n")
optimal_features
cat("\nFinal Model Coefficients:\n")
final_coefficients
