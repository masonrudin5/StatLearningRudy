# Statistical Learning — R Labs & Notes

R lab scripts and lecture handouts from SM317 (Statistical Learning), plus the workflow I use to turn each lab into a one-page PDF study reference sheet.

The course follows *An Introduction to Statistical Learning* (James, Witten, Hastie, Tibshirani). The authors post the book as a free PDF at **[statlearning.com](https://www.statlearning.com/)**. It isn't included here.

## Repo layout

```
.
├── labs/            # R lab scripts, in course order
├── lecture-notes/   # Lecture handouts (PDF)
└── README.md
```

## Labs

| # | Script | Topic | Data | Key packages |
|---|--------|-------|------|--------------|
| 2 | `02_EDA.R` | Exploratory data analysis: categorical vs. quantitative variables, `ifelse()` recoding, contingency and marginal tables, subsetting, 5-number summaries, histograms and boxplots | Titanic (CSV, not included) | base R |
| 3 | `03_PCA_soln.R` | Principal component analysis by hand: standardizing, covariance matrix, eigen decomposition, loadings, PVE and scree plots, biplots | `USArrests`, `NCI60` | ISLR, tidyverse |
| 4 | `04_ClusteringLab.R` | K-means (`nstart`, `tot.withinss`), hierarchical clustering (complete, average and single linkage), `cutree()`, correlation-based distance | simulated, `NCI60` | ISLR |
| 5 | `05_SLRLab.R` | Simple linear regression: `lm()`, diagnostic plots, coefficient CIs, confidence vs. prediction intervals, residuals and leverage | `Boston` | MASS, ISLR |
| 6 | `06_MLRLab.R` | Multiple regression: dummy variables, interactions, polynomial terms, nested-model `anova()`, VIF and collinearity | `Boston` | MASS, ISLR, car |
| 7 | `07_CVLab.R` | Validation-set approach, LOOCV, k-fold CV, CV error vs. polynomial degree | `Auto` | ISLR |
| 8 | `08_VariableSelectionLab.R` | Forward and backward stepwise selection and best subset selection, written by hand; Adj R², Cp, BIC | `Hitters` | ISLR |
| 9 | `09_ShrinkageLab.R` | Ridge regression and the lasso with `glmnet`, a λ grid, and a hand-written 10-fold CV for λ | `Hitters` | ISLR, glmnet |
| 10 | `10_LogisticRegressionLab.R` | Logistic regression: odds ratios, empirical logit plots, logit vs. probability form, multiple logistic regression, likelihood-ratio test | TMS, sleep, `MedGPA`, `Smarket` | Stat2Data, ISLR, lmtest |
| 11 | `11_LogisticCVLab.R` | Confusion matrix, accuracy and precision, ROC/AUC, k-fold CV and LOOCV for logistic regression | `Weekly` | ISLR, pROC |
| 12 | `12_GenerativeClassificationLab.R` | LDA, QDA, naive Bayes and KNN compared with 5-fold CV; 2-D decision boundaries; tuning k | `iris` | MASS, e1071, class |
| 13 | `13_Bootstrap.R` | Bootstrap: chance a given observation lands in a resample, SE of α (Portfolio), SE of regression coefficients, percentile CIs | `Portfolio`, `Auto`, `iris` | ISLR, tidyverse |
| 14 | `14_TreesByHand.R` | Regression and classification trees built by hand: RSS, deviance, Gini index, choosing cutpoints | basketball shots (CSV, not included) | tree |

> **Heads-up:** Labs 8, 11, 12, 13 and 14 are fill-in-the-blank handouts, so they still contain `???` placeholders and won't run start to finish until those are filled in. The final 10-fold exercise in Lab 7 is still a draft and has unclosed loops. Some scripts also need a CSV that isn't in this repo (`Titanic`, `BballData2024Clean.csv`).

## Lecture notes

| File | Topic |
|------|-------|
| `lecture-notes/6.1_Bias_Var_Tradeoff.pdf` | The bias–variance tradeoff |
| `lecture-notes/7.1_UnusualPoints.pdf` | Unusual points: standardized residuals (outliers), leverage, influence |
| `lecture-notes/More_Hypothesis_Testing.pdf` | Hypothesis testing for regression coefficients |

## Setup

```r
install.packages(c(
  "ISLR", "MASS", "car", "glmnet", "tidyverse",
  "Stat2Data", "lmtest", "pROC", "e1071", "class", "tree"
))
```

If `Stat2Data` won't install from CRAN:

```r
install.packages("remotes")
remotes::install_github("statmanrobin/Stat2Data")
```

## Reference-sheet workflow

I make a reference sheet for each lab this way:

1. Pull out the key concepts, functions and interpretations from the lab script.
2. Lay them out as a formatted PDF with Python's `reportlab`.
3. Render the pages with `pdf2image` and check them visually.

**Formatting conventions:** dark-navy headings; monospace code blocks on a light-gray background; tables with alternating row shading.
