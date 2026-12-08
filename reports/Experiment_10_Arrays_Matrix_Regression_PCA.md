# EXPERIMENT 10 – Arrays and Matrix Algebra for Regression and Principal Component Analysis
**Date:** 08/12/2026
## AIM

To use arrays and matrices to summarise multi-way data, and to build regression and principal component analysis from first principles.

## QUESTION

Three classic datasets come with R: `UCBAdmissions`, a 3-D array of graduate admissions by department, gender and admission result; `longley`, containing economic and employment data; and `state.x77`, a matrix of eight indicators for the 50 US states.

Analyse them using array and matrix operations, and verify the results against R's built-in statistical functions.

The program must:

1. Index and slice `UCBAdmissions`, summarise it with `apply()` over different margins and `aperm()`, and demonstrate how overall and department-wise admission rates differ (Simpson's paradox).
2. Estimate the regression of `Employed` on the other `longley` variables using the normal equations, β = (XᵀX)⁻¹Xᵀy, with `solve()` and `crossprod()`, and compare the result with `lm()`.
3. Recompute regression coefficients using QR decomposition with `qr()`, measure ill-conditioning with `kappa()`, and examine coefficient changes when predictors are rounded.
4. Perform PCA manually on scaled `state.x77`, construct the covariance matrix and use `eigen()` for loadings, scores and variance explained; compare with `prcomp()`.
5. Use `svd()` to create a rank-2 approximation of scaled `state.x77`, calculate the variation retained and display a biplot.

## ALGORITHM

1. Load the built-in R datasets `UCBAdmissions`, `longley` and `state.x77`.
2. Inspect the dimensions and dimension names of the `UCBAdmissions` three-dimensional array.
3. Extract the Department A data using array indexing.
4. Apply `apply()` to calculate overall and department-wise admission rates.
5. Use `aperm()` to reorder the dimensions of the admission array.
6. Construct the design matrix X and response vector y from the `longley` dataset.
7. Calculate regression coefficients using the normal equation β = (XᵀX)⁻¹Xᵀy and compare them with `lm()`.
8. Apply QR decomposition to calculate regression coefficients and examine numerical conditioning using `kappa()`.
9. Round selected predictors and observe the effect on regression coefficients.
10. Standardise `state.x77`, calculate the covariance matrix, and perform eigenvalue decomposition.
11. Calculate principal component loadings, scores, individual variance proportions and cumulative variance.
12. Verify the PCA results using `prcomp()`.
13. Apply singular value decomposition to reconstruct a rank-2 approximation of the scaled state data.
14. Calculate the percentage of variation retained and the relative Frobenius error.
15. Generate and save admission-rate, scree and PCA biplot graphs.

## PROGRAM

```r
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# EXPERIMENT 10 - ARRAYS AND MATRIX ALGEBRA FOR REGRESSION AND PCA
# Data: UCBAdmissions, longley, state.x77 (built-in R datasets)
# ============================================================================

cat("EXPERIMENT 10 - ARRAYS AND MATRIX ALGEBRA FOR REGRESSION AND PCA\n")
cat("=================================================================\n\n")

dir.create("plots", showWarnings = FALSE)


# ============================================================================
# STEP 1: 3-D ARRAY ANALYSIS - UCB ADMISSIONS AND SIMPSON'S PARADOX
# ============================================================================

cat("\n[1] THREE-DIMENSIONAL ARRAY: UCB ADMISSIONS\n")

A <- UCBAdmissions

cat("Dimensions:", dim(A), "\n")
print(dimnames(A))

cat("\nAdmission data for Department A:\n")
print(A[, , "A"])

overall <- apply(A, c(1, 2), sum)

cat("\nTotal admissions and rejections by gender:\n")
print(overall)

overall_rate <- overall["Admitted", ] / colSums(overall)

cat("\nOverall admission rate:\n")
print(round(overall_rate, 3))

dept_rate <- apply(
  A,
  c(2, 3),
  function(v) v["Admitted"] / sum(v)
)

cat("\nAdmission rate by department:\n")
print(round(dept_rate, 3))

cat("\nDepartments where women had the higher admission rate:\n")

print(
  colnames(dept_rate)[
    dept_rate["Female", ] > dept_rate["Male", ]
  ]
)

applicants <- apply(A, c(2, 3), sum)

cat("\nApplicants by gender and department:\n")
print(applicants)

B <- aperm(A, c(3, 2, 1))

cat("\nDimensions after aperm():", dim(B), "\n")
cat("Dimension names:", names(dimnames(B)), "\n")


# ============================================================================
# STEP 2: LINEAR REGRESSION USING NORMAL EQUATIONS
# ============================================================================

cat("\n\n[2] LINEAR REGRESSION USING NORMAL EQUATIONS\n")

y <- longley$Employed

X <- cbind(
  Intercept = 1,
  as.matrix(longley[, names(longley) != "Employed"])
)

beta_ne <- solve(
  crossprod(X),
  crossprod(X, y)
)

beta_lm <- coef(
  lm(Employed ~ ., data = longley)
)

cat("\nLongley dataset:", nrow(X), "years,",
    ncol(X) - 1, "predictors\n")

cat("\nNormal equations compared with lm():\n")

print(
  round(
    data.frame(
      Normal_Equations = beta_ne[, 1],
      Built_in_lm = beta_lm
    ),
    8
  )
)

cat("\nLargest absolute difference:",
    signif(max(abs(beta_ne - beta_lm)), 3), "\n")


# ============================================================================
# STEP 3: QR DECOMPOSITION AND NUMERICAL CONDITIONING
# ============================================================================

cat("\n\n[3] QR DECOMPOSITION AND CONDITIONING\n")

qrX <- qr(X)

beta_qr <- qr.coef(qrX, y)

cat("QR rank:", qrX$rank, "\n")

cat("Maximum difference between QR and lm():",
    signif(max(abs(beta_qr - beta_lm)), 3), "\n")

cat("\nCondition number of X:\n")
print(format(kappa(X, exact = TRUE), big.mark = ","))

cat("\nCondition number of X'X:\n")
print(format(kappa(crossprod(X), exact = TRUE), big.mark = ","))

cm <- cor(longley[, -7])

cm[upper.tri(cm, diag = TRUE)] <- NA

hi <- which(abs(cm) > 0.95, arr.ind = TRUE)

cat("\nPredictor correlations above 0.95:\n")

print(
  data.frame(
    Variable_1 = rownames(cm)[hi[, 1]],
    Variable_2 = colnames(cm)[hi[, 2]],
    Correlation = round(cm[hi], 4)
  )
)

Xr <- X

variables_to_round <- c(
  "GNP.deflator",
  "GNP",
  "Unemployed",
  "Armed.Forces",
  "Population"
)

Xr[, variables_to_round] <- signif(
  Xr[, variables_to_round],
  3
)

beta_r <- qr.coef(qr(Xr), y)

cat("\nEffect of rounding predictors to 3 significant digits:\n")

print(
  round(
    data.frame(
      Original = beta_qr,
      Rounded = beta_r,
      Percentage_Change =
        100 * (beta_r - beta_qr) / abs(beta_qr)
    ),
    4
  )
)


# ============================================================================
# STEP 4: PRINCIPAL COMPONENT ANALYSIS USING EIGENVALUES
# ============================================================================

cat("\n\n[4] PRINCIPAL COMPONENT ANALYSIS OF STATE.X77\n")

Z <- scale(state.x77)

S <- cov(Z)

e <- eigen(S)

var_exp <- e$values / sum(e$values)

loadings <- e$vectors

dimnames(loadings) <- list(
  colnames(Z),
  paste0("PC", 1:8)
)

scores <- Z %*% loadings

cat("Dataset dimensions:", dim(Z), "\n")

cat("\nEigenvalues:\n")
print(round(e$values, 4))

cat("\nVariance explained by each component:\n")

print(
  round(
    rbind(
      Proportion = var_exp,
      Cumulative = cumsum(var_exp)
    ),
    4
  )
)

cat("\nLoadings of PC1 and PC2:\n")
print(round(loadings[, 1:2], 3))

pc <- prcomp(state.x77, scale. = TRUE)

cat("\nComparison with prcomp():\n")

cat(
  "Loadings match (up to sign):",
  isTRUE(
    all.equal(
      abs(unname(pc$rotation)),
      abs(unname(loadings))
    )
  ),
  "\n"
)

cat(
  "Scores match (up to sign):",
  isTRUE(
    all.equal(
      abs(unname(pc$x)),
      abs(unname(scores))
    )
  ),
  "\n"
)

top_states <- head(
  sort(scores[, 1], decreasing = TRUE),
  5
)

cat("\nStates with the highest PC1 scores:\n")
print(round(top_states, 3))


# ============================================================================
# STEP 5: RANK-2 MATRIX APPROXIMATION USING SVD
# ============================================================================

cat("\n\n[5] RANK-2 APPROXIMATION USING SVD\n")

sv <- svd(Z)

Z2 <- sv$u[, 1:2] %*%
  diag(sv$d[1:2]) %*%
  t(sv$v[, 1:2])

kept <- sum(sv$d[1:2]^2) / sum(sv$d^2)

cat("Singular values:\n")
print(round(sv$d, 3))

cat(
  sprintf(
    "\nRank-2 approximation retains %.1f%% of total variation.\n",
    100 * kept
  )
)

cat(
  "PC1 + PC2 cumulative variance:",
  round(cumsum(var_exp)[2], 4),
  "\n"
)

cat(
  sprintf(
    "Relative Frobenius error = %.4f\n",
    norm(Z - Z2, "F") / norm(Z, "F")
  )
)

selected_variables <- c("Income", "Illiteracy", "Murder")

selected_states <- c("Alaska", "Texas", "Iowa")

comparison <- data.frame(
  State = rep(selected_states, each = length(selected_variables)),
  Variable = rep(selected_variables, length(selected_states)),
  Original = as.vector(
    t(Z[selected_states, selected_variables])
  ),
  Rank_2 = as.vector(
    t(
      Z2[
        match(selected_states, rownames(Z)),
        match(selected_variables, colnames(Z))
      ]
    )
  )
)

cat("\nOriginal versus rank-2 approximated values:\n")

print(
  comparison,
  digits = 3,
  row.names = FALSE
)


# ============================================================================
# STEP 6: GRAPH 1 - ADMISSION RATE COMPARISON
# ============================================================================

plot_admission <- function() {

  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))

  par(mar = c(5, 5, 4, 2))

  barplot(
    dept_rate,
    beside = TRUE,
    col = c("steelblue", "salmon"),
    ylim = c(0, 1),
    legend.text = c("Male", "Female"),
    args.legend = list(
      x = "topright",
      bty = "n",
      cex = 0.9
    ),
    xlab = "Department",
    ylab = "Admission rate",
    main = "Graduate Admission Rates by Department",
    cex.names = 1.1,
    cex.lab = 1.1,
    cex.main = 1.2
  )
}

png(
  "plots/exp10_admission_rates.png",
  width = 1800,
  height = 1200,
  res = 180
)

plot_admission()
dev.off()


# ============================================================================
# STEP 7: GRAPH 2 - PCA SCREE PLOT
# ============================================================================

plot_scree <- function() {

  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))

  par(mar = c(5, 5, 4, 2))

  plot(
    1:8,
    var_exp,
    type = "b",
    pch = 19,
    lwd = 2,
    cex = 1.3,
    xaxt = "n",
    xlab = "Principal Component",
    ylab = "Proportion of Variance Explained",
    main = "PCA Scree Plot",
    ylim = c(0, max(var_exp) * 1.15),
    cex.lab = 1.1,
    cex.main = 1.2
  )

  axis(1, at = 1:8)

  grid()
}

png(
  "plots/exp10_scree_plot.png",
  width = 1600,
  height = 1200,
  res = 180
)

plot_scree()
dev.off()


# ============================================================================
# STEP 8: GRAPH 3 - CLEAN PCA BIPLOT
# ============================================================================

plot_clean_biplot <- function() {

  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))

  par(mar = c(5, 5, 4, 2))

  state_scores <- pc$x[, 1:2, drop = FALSE]

  variable_loadings <- pc$rotation[, 1:2, drop = FALSE]

  score_x_range <- diff(range(state_scores[, 1]))
  score_y_range <- diff(range(state_scores[, 2]))

  loading_x_range <- diff(range(variable_loadings[, 1]))
  loading_y_range <- diff(range(variable_loadings[, 2]))

  arrow_scale <- 0.70 * min(
    score_x_range / loading_x_range,
    score_y_range / loading_y_range
  )

  arrow_x <- variable_loadings[, 1] * arrow_scale
  arrow_y <- variable_loadings[, 2] * arrow_scale

  x_values <- c(state_scores[, 1], arrow_x)
  y_values <- c(state_scores[, 2], arrow_y)

  x_padding <- diff(range(x_values)) * 0.20
  y_padding <- diff(range(y_values)) * 0.20

  plot(
    state_scores[, 1],
    state_scores[, 2],
    type = "n",
    xlim = range(x_values) + c(-x_padding, x_padding),
    ylim = range(y_values) + c(-y_padding, y_padding),
    xlab = sprintf(
      "PC1 (%.1f%% variance)",
      100 * var_exp[1]
    ),
    ylab = sprintf(
      "PC2 (%.1f%% variance)",
      100 * var_exp[2]
    ),
    main = "PCA Biplot: US States and Indicators",
    cex.lab = 1.1,
    cex.main = 1.2
  )

  abline(
    h = 0,
    v = 0,
    col = "grey75",
    lty = 2
  )

  # Display all 50 state scores as points
  points(
    state_scores[, 1],
    state_scores[, 2],
    pch = 19,
    cex = 0.8,
    col = "grey45"
  )

  # Label the five highest PC1-scoring states
  top_index <- match(
    names(top_states),
    rownames(state_scores)
  )

  text(
    state_scores[top_index, 1],
    state_scores[top_index, 2],
    labels = names(top_states),
    pos = 4,
    offset = 0.4,
    cex = 0.7,
    col = "blue"
  )

  # Draw eight variable-loading arrows
  arrows(
    x0 = 0,
    y0 = 0,
    x1 = arrow_x,
    y1 = arrow_y,
    length = 0.10,
    lwd = 1.7,
    col = "red"
  )

  label_positions <- c(
    Population = 1,
    Income = 1,
    Illiteracy = 2,
    `Life Exp` = 4,
    Murder = 2,
    `HS Grad` = 4,
    Frost = 4,
    Area = 1
  )

  text(
    arrow_x,
    arrow_y,
    labels = rownames(variable_loadings),
    pos = label_positions[rownames(variable_loadings)],
    offset = 0.55,
    cex = 0.8,
    font = 2,
    col = "red"
  )

  legend(
    "bottomright",
    legend = c(
      "State scores (50 states)",
      "Variable loading arrows",
      "Five highest PC1 states"
    ),
    pch = c(19, NA, 19),
    lty = c(NA, 1, NA),
    col = c("grey45", "red", "blue"),
    bty = "n",
    cex = 0.75
  )
}

png(
  "plots/exp10_pca_biplot.png",
  width = 2000,
  height = 1600,
  res = 200
)

plot_clean_biplot()
dev.off()


# ============================================================================
# STEP 9: DISPLAY ALL THREE GRAPHS IN RSTUDIO PLOT HISTORY
# ============================================================================

cat("\nDisplaying admission-rate graph...\n")
plot_admission()

cat("Displaying PCA scree plot...\n")
plot_scree()

cat("Displaying clean PCA biplot...\n")
plot_clean_biplot()


# ============================================================================
# FINAL SUMMARY
# ============================================================================

cat("\n============================================================\n")
cat("EXPERIMENT 10 COMPLETED SUCCESSFULLY\n")
cat("============================================================\n")

cat("\nKey findings:\n")

cat(
  "Overall admission rates - Male:",
  round(overall_rate["Male"] * 100, 1),
  "% | Female:",
  round(overall_rate["Female"] * 100, 1),
  "%\n"
)

cat(
  "Women had higher admission rates in",
  sum(dept_rate["Female", ] > dept_rate["Male", ]),
  "out of 6 departments.\n"
)

cat(
  "First two principal components explain:",
  round(sum(var_exp[1:2]) * 100, 1),
  "% of total variation.\n"
)

cat(
  "Rank-2 SVD approximation retains:",
  round(kept * 100, 1),
  "% of total variation.\n"
)

cat("\nThree separate graphs saved in the plots folder:\n")
cat("1. exp10_admission_rates.png\n")
cat("2. exp10_scree_plot.png\n")
cat("3. exp10_pca_biplot.png\n")

cat("\nAll Experiment 10 calculations and graphs are complete.\n")
```

## OUTPUT

### 1. UCBAdmissions – Three-dimensional array

```text
[1] UCBAdmissions: dim = 2 2 6

Dimensions:
Admit: Admitted, Rejected
Gender: Male, Female
Dept: A, B, C, D, E, F

Slice for Department A:

          Gender
Admit      Male Female
Admitted   512    89
Rejected   313    19

Summed over departments:

          Gender
Admit      Male Female
Admitted  1198    557
Rejected  1493   1278

Overall admission rate:
Male   Female
0.445  0.304

Admission rate by department:

        A     B     C     D     E     F
Male   0.621 0.630 0.369 0.331 0.277 0.059
Female 0.824 0.680 0.341 0.349 0.239 0.070

Departments where women had the higher rate:
A, B, D, F
```

### 2. Regression using normal equations

```text
[2] longley: 16 years, 6 predictors

             normal_equations           lm
Intercept       -3.482259e+03 -3.482259e+03
GNP.deflator     1.506187e-02  1.506187e-02
GNP             -3.581918e-02 -3.581918e-02
Unemployed      -2.020230e-02 -2.020230e-02
Armed.Forces    -1.033227e-02 -1.033227e-02
Population      -5.110411e-02 -5.110411e-02
Year             1.829151e+00  1.829151e+00

Largest absolute difference: 2.57e-05
```

### 3. QR decomposition and conditioning

```text
[3] QR rank: 7
Maximum difference between QR and lm(): 0

Condition number of X: 23,845,862

Condition number of X'X: 5.685684e+14

Predictor correlations above 0.95:

GNP          GNP.deflator    0.9916
Population   GNP.deflator    0.9792
Year         GNP.deflator    0.9911
Population   GNP             0.9911
Year         GNP             0.9953
Year         Population      0.9940
```

**Effect of rounding predictors to three significant digits:**

| Variable | Original | Rounded | Percentage change |
|---|---:|---:|---:|
| Intercept | -3482.2586 | -3794.7632 | -8.9742% |
| GNP.deflator | 0.0151 | 0.0625 | 314.9330% |
| GNP | -0.0358 | -0.0564 | -57.5914% |
| Unemployed | -0.0202 | -0.0229 | -13.5689% |
| Armed.Forces | -0.0103 | -0.0107 | -3.3409% |
| Population | -0.0511 | 0.0939 | 283.6508% |
| Year | 1.8292 | 1.9825 | 8.3809% |

### 4. Principal Component Analysis using eigen()

```text
[4] PCA of state.x77 (50 states x 8 indicators)

Eigenvalues:
3.5989 1.6319 1.1119 0.7075 0.3846 0.3075 0.1444 0.1132

Variance explained:

              PC1     PC2     PC3     PC4     PC5     PC6     PC7     PC8
Proportion   0.4499  0.2040  0.1390  0.0884  0.0481  0.0384  0.0181  0.0141
Cumulative   0.4499  0.6539  0.7928  0.8813  0.9294  0.9678  0.9859  1.0000

Loadings of PC1 and PC2:

               PC1     PC2
Population   -0.126  -0.411
Income        0.299  -0.519
Illiteracy   -0.468  -0.053
Life Exp      0.412   0.082
Murder       -0.444  -0.307
HS Grad       0.425  -0.299
Frost         0.357   0.154
Area          0.033  -0.588

Matches prcomp (up to sign):
loadings TRUE | scores TRUE

States with the highest PC1 scores:

Minnesota       2.434
North Dakota    2.418
Iowa            2.322
Utah            2.263
Nebraska        2.181
```

### 5. Rank-2 approximation using SVD

```text
[5] Singular values:

13.280 8.942 7.381 5.888 4.341 3.881 2.660 2.355

Rank-2 approximation retains 65.4% of total variation.

PC1 + PC2 cumulative variance: 0.6539

Relative Frobenius error = 0.5883
```

**Original versus rank-2 approximated values:**

| State | Variable | Original | Rank-2 |
|---|---|---:|---:|
| Alaska | Income | 3.058 | 3.146 |
| Alaska | Illiteracy | 0.541 | -0.204 |
| Alaska | Murder | 1.062 | 1.207 |
| Texas | Income | -0.403 | 0.487 |
| Texas | Illiteracy | 1.690 | 1.252 |
| Texas | Murder | 1.306 | 1.787 |
| Iowa | Income | 0.313 | 0.415 |
| Iowa | Illiteracy | -1.099 | -1.114 |
| Iowa | Murder | -1.376 | -1.196 |

## GRAPHICAL OUTPUT

### Figure 10.1 – Graduate Admission Rates by Department

![Experiment 10 – Admission Rates](../plots/exp10_admission_rates.png)

This grouped bar chart compares male and female admission rates across six departments. It demonstrates the difference between overall admission rates and department-wise admission rates.

### Figure 10.2 – PCA Scree Plot

![Experiment 10 – PCA Scree Plot](../plots/exp10_scree_plot.png)

The scree plot displays the proportion of variance explained by each of the eight principal components. The first component explains approximately 45%, while the first two together explain approximately 65.4%.

### Figure 10.3 – PCA Biplot of US States and Indicators

![Experiment 10 – PCA Biplot](../plots/exp10_pca_biplot.png)

The biplot represents all 50 states as points and the eight state indicators as loading arrows. It highlights the five states with the highest PC1 scores and illustrates the relationships between the indicators and principal components.

## CONCEPT EXPLANATION

**1. Three-dimensional arrays:** Arrays store data across multiple dimensions. `UCBAdmissions` contains admission results, gender and department information.

**2. Array indexing and slicing:** Array indexing extracts selected values or subsets from multi-dimensional datasets.

**3. apply():** The `apply()` function performs calculations over specified margins of an array, allowing aggregation across selected dimensions.

**4. aperm():** The `aperm()` function changes the order of array dimensions without changing the underlying data.

**5. Simpson's paradox:** Overall admission rates can differ from department-wise rates because applicants are distributed unevenly among departments. In this experiment, men had the higher overall admission rate, although women had higher rates in four departments.

**6. Normal equations:** Linear regression coefficients can be calculated using β = (XᵀX)⁻¹Xᵀy. The `solve()` and `crossprod()` functions perform the required matrix operations.

**7. QR decomposition:** The `qr()` function provides an alternative numerical method for solving regression problems. It gives a more stable result in this ill-conditioned dataset.

**8. Condition number:** The `kappa()` function measures numerical conditioning. A large condition number indicates sensitivity to small changes in the input data.

**9. Principal Component Analysis:** PCA transforms correlated variables into new components that explain decreasing proportions of the total variance.

**10. Eigenvalue decomposition:** The `eigen()` function calculates eigenvalues and eigenvectors of the covariance matrix, which are used to determine PCA loadings and scores.

**11. prcomp():** The `prcomp()` function performs PCA using singular value decomposition and provides a built-in result for comparison.

**12. Singular Value Decomposition:** The `svd()` function decomposes a matrix into singular vectors and values. A rank-2 approximation retains information from the first two singular components.

**13. Scree plot and biplot:** A scree plot shows the variance explained by each principal component, while a biplot visualises observations and variable loadings in a common component space.

## RESULT

The `apply()` and `aperm()` operations on the 2 × 2 × 6 UCBAdmissions array demonstrated Simpson's paradox: men had the higher overall admission rate (44.5% versus 30.4%), but women had higher admission rates in four of the six departments.

The normal equations reproduced the `lm()` regression results for the `longley` dataset with a maximum difference of approximately 2.57 × 10⁻⁵. The condition number of XᵀX was approximately 5.7 × 10¹⁴, showing numerical ill-conditioning, while QR decomposition matched the `lm()` coefficients exactly. Rounding selected economic predictors substantially changed some regression coefficients.

PCA using eigenvalue decomposition matched `prcomp()`. The first two principal components explained approximately 65.4% of the total variance in `state.x77`. The rank-2 SVD approximation retained the same percentage of total variation.

Thus, arrays, matrix algebra, regression, eigenvalue decomposition and singular value decomposition were successfully applied using R.