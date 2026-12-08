
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# EXPERIMENT 10 - ARRAYS AND MATRIX ALGEBRA FOR REGRESSION AND PCA
# Data: UCBAdmissions, longley, state.x77 (built-in R datasets)
# ============================================================================

cat("EXPERIMENT 10 - ARRAYS AND MATRIX ALGEBRA FOR REGRESSION AND PCA\n")
cat("=================================================================\n\n")

# Create plots folder if it does not exist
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

# Total admissions and rejections by gender
overall <- apply(A, c(1, 2), sum)

cat("\nTotal admissions and rejections by gender:\n")
print(overall)

# Overall admission rate
overall_rate <- overall["Admitted", ] / colSums(overall)

cat("\nOverall admission rate:\n")
print(round(overall_rate, 3))

# Department-wise admission rate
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

# Applicants by gender and department
applicants <- apply(A, c(2, 3), sum)

cat("\nApplicants by gender and department:\n")
print(applicants)

# Reorder the dimensions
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

# Beta = (X'X)^(-1) X'y
beta_ne <- solve(
  crossprod(X),
  crossprod(X, y)
)

# Compare with built-in lm()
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

# Condition number
cat("\nCondition number of X:\n")
print(format(kappa(X, exact = TRUE), big.mark = ","))

cat("\nCondition number of X'X:\n")
print(format(kappa(crossprod(X), exact = TRUE), big.mark = ","))

# Find highly correlated predictors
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

# Round selected predictors to three significant digits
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

# Standardise the state data
Z <- scale(state.x77)

# Covariance matrix
S <- cov(Z)

# Eigen decomposition
e <- eigen(S)

var_exp <- e$values / sum(e$values)

# PCA loadings
loadings <- e$vectors

dimnames(loadings) <- list(
  colnames(Z),
  paste0("PC", 1:8)
)

# PCA scores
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

# Compare with R's built-in PCA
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

# Five highest PC1-scoring states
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

# Reconstruct matrix using first two singular values
Z2 <- sv$u[, 1:2] %*%
  diag(sv$d[1:2]) %*%
  t(sv$v[, 1:2])

# Percentage of variation retained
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

# Compare original and approximated values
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
  
  # State scores from the built-in PCA
  state_scores <- pc$x[, 1:2, drop = FALSE]
  
  # Variable loadings
  variable_loadings <- pc$rotation[, 1:2, drop = FALSE]
  
  # Scale arrows to fit the same graph as state scores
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
  
  # Reference axes
  abline(
    h = 0,
    v = 0,
    col = "grey75",
    lty = 2
  )
  
  # Plot all 50 state scores as points
  points(
    state_scores[, 1],
    state_scores[, 2],
    pch = 19,
    cex = 0.8,
    col = "grey45"
  )
  
  # Label only the five highest PC1-scoring states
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
  
  # Draw eight variable loading arrows
  arrows(
    x0 = 0,
    y0 = 0,
    x1 = arrow_x,
    y1 = arrow_y,
    length = 0.10,
    lwd = 1.7,
    col = "red"
  )
  
  # Label each variable with adjusted positions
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
