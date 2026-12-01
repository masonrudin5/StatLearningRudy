# load required packages
library(ISLR)
library(tidyverse)

# load the data and take a look at the first six rows.
data(USArrests)
head(USArrests)

# notice that the row names are the states or labels for the observations.
# define a new variable (states) that contains our labels as the standard two-letter state abbreviations.
states = state.abb[match(row.names(USArrests), state.name)]
states

# use apply() function to calculate the mean of each of the columns of the dataset.
apply(USArrests, 2, mean)

# What do you notice about the variable means?


# look at the variances
apply(USArrests, 2, var)

# What do you notice about the variances?


## Principal Component Analysis

# Step 1: Standardize the data, then compute the covariance matrix.
data_std=scale(USArrests)

# Step 2: Calculate Variance/Covariance Matrix or Correlation Matrix
cov_matrix = cov(data_std)
cov_matrix

# What can we learn about the variables from the covariance matrix?
# [Recall the definition of covariance from SM239]

# Step 3: Perform eigen decomposition of the covariance matrix to
# compute the eigenvalues and eigenvectors.
eigen_decomp = eigen(cov_matrix)
Eigenvalues = eigen_decomp$values
Eigenvectors = eigen_decomp$vectors

######################################################
#########  Eigenvalue/vector review below ############
######################################################

# Av = lambda*v, where A is the matrix, lambda is an eigenvalue,
# and v is the corresponding eigenvector
A = cov_matrix
j = 1
v = Eigenvectors[,j]
lambda = Eigenvalues[j]

A%*%v # %*% performs matrix multiplication
lambda*v

# Eigenvectors of a symmetric matrix are orthogonal:
Eigenvectors[,1]%*%Eigenvectors[,2]

######################################################
#########  Eigenvalue/vector review above ############
######################################################

# Eigenvalues are generally expressed as a proportion of the total amount of variation:
Eigenprop = Eigenvalues /sum(Eigenvalues)
round(Eigenprop,3)

Eigenvectors

# elements of an eigenvector are known as the loadings
# loadings are the coefficients of the linear equation that "blend" the variables together for that principal component.  Interpretation is based on these loadings.  We’ll make use of the `tidyverse` package which allows us to use the piping function `%>%` to pass the output of one function as the input to the next function in a sequence (improves code readability and maintainability by minimizing nested function calls and the need for temporary, intermediate variables). Let's add row and column names to aid in interpretation.
loadings = Eigenvectors %>%
 data.frame(row.names = colnames(USArrests)) %>%
 rename("PC1" = X1, "PC2" = X2, "PC3" = X3, "PC4" = X4) %>%
 round(digits = 3)
# %>% is called a pipe, allowing arguments for a future function to be defined

loadings

# Step 4: Select the principal components.
# When summarizing PCA in tabular form, two additional elements are often added as additional rows below the loadings:
# Proportion of variance explained (PVE) by each PC - relative importance
# Cumulative proportion of variance explained by this and larger PCs
pve = 100 * Eigenprop / sum(Eigenprop)
# this can be much more informative by looking at plots
par(mfrow = c(1, 2))
plot(pve, type = "b", ylab = "PVE",
xlab = "Principal Component", col = "blue")
plot(cumsum(pve), type = "b", ylab = "Cumulative PVE",
xlab = "Principal Component", col = "brown3")

# How many principal components?
  # 1. Use them all (data rotation)
  # 2. Focus on a few (data reduction). See "elbow" or "knee" of scree plots above.
  # 3. Focus on one at a time. See if there is some commonality in the main feature(s) of each PC.

# Step 5: Project data onto the new basis.
# eigenvectors point in the principal directions and the eigenvalues give you the lengths of each vector.
PCscores = data_std %*% Eigenvectors
row.names(PCscores) = states
head(PCscores)

# PC scores are orthogonal to (i.e., uncorrelated with) each other:
cor(PCscores)

# visualize the recast data (PCscores) on the new axes (PCs)
biplot(PCscores[,1:2], loadings[,1:2],
       xlab = "PC1 (62.0%)", ylab="PC2 (24.7%)", main="Recast data with loadings",
       cex=.5)

# mirror image of Figure 12.1 in the book
# PCs are only unique up to a sign change.
biplot(-PCscores[,1:2], -loadings[,1:2],
       xlab = sprintf("PC1: %.1f%%", pve[1]), ylab = sprintf("PC2: %.1f%%", pve[2]),
       main="Recast data with loadings", cex=.5)
# state abbreviations in blue represent the scores for the first two principal components
# orange arrows indicate the first two principal component loading vectors (with axes on the top and right)
# For example, the loading for Rape on the first component is 0.54,
# and its loading on the second principal component 0.17 (the word `Rape` is centered at the point (0.54, 0.17)).

# Now try this technique with the dataset NCI60
class(NCI60)
?NCI60
names(NCI60)
nci.labs=NCI60$labs
nci.data=NCI60$data
dim(nci.data)

# How many 2-dimensional scatterplots would be needed to visualize all the data?

# Examine the cancer types for the cell lines.
nci.labs[1:4]
table(nci.labs)

# Conduct principal component analysis on the data.
data_std=scale(nci.data)
cov_matrix = cov(data_std)
eigen_decomp = eigen(cov_matrix)
Eigenvalues = eigen_decomp$values
Eigenvectors = eigen_decomp$vectors
Eigenprop = Eigenvalues /sum(Eigenvalues)
# loadings = round(Eigenvectors,3)
pve = 100 * Eigenprop / sum(Eigenprop)

# Plot the scree plots for pve and cumsum(pve)
# for the first 100 principal components.
par(mfrow = c(1, 2))
plot(pve[1:100], type = "b", ylab = "PVE",
     xlab = "Principal Component", col = "blue")
plot(cumsum(pve[1:100]), type = "b", ylab = "Cumulative PVE",
     xlab = "Principal Component", col = "brown3")

# How many principal components would be needed to account for
# 80% of the variability in the data? Hint: use the which() function
which(cumsum(pve)<80)
