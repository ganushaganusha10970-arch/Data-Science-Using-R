
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# EXPERIMENT 12 - MAXIMUM LIKELIHOOD, DISTRIBUTION FITTING
#                    AND STATISTICAL TESTS
# Data: discoveries, groundbeef, chickwts
# ============================================================================

suppressPackageStartupMessages({
  library(MASS)
  library(fitdistrplus)
  library(boot)
})

cat("EXPERIMENT 12 - Maximum Likelihood, Distribution Fitting and Statistical Tests\n")
cat("=============================================================================\n\n")

dir.create("output", showWarnings = FALSE)
dir.create("plots", showWarnings = FALSE)


# ============================================================================
# STEP 1: POISSON DISTRIBUTION FOR YEARLY DISCOVERIES
# ============================================================================

cat("\n[1] POISSON MODEL FOR YEARLY DISCOVERIES\n")

x <- as.vector(discoveries)

lambda <- mean(x)

cat("Great discoveries per year, 1860-1959:",
    length(x), "years\n")

cat(sprintf(
  "Mean = %.2f, variance = %.2f (Poisson expects them to be equal)\n",
  lambda, var(x)
))

# Observed and expected frequencies
k <- 0:max(x)

obs <- table(factor(x, levels = k))

expd <- length(x) * dpois(k, lambda)

oe <- round(
  rbind(
    observed = as.vector(obs),
    expected = expd
  ),
  1
)

colnames(oe) <- k

cat("\nYears with 0, 1, 2, ... discoveries:\n")
print(oe)

# Probability of more than six discoveries
cat(sprintf(
  "\nP(more than 6 discoveries in a year) = %.4f\n",
  ppois(6, lambda, lower.tail = FALSE)
))

# Probability of zero discoveries
cat(sprintf(
  "P(no discovery in a year)             = %.4f\n",
  dpois(0, lambda)
))

# 90th percentile
cat(
  "90% of years have at most",
  qpois(0.9, lambda),
  "discoveries\n"
)

# Simulate 1000 years
set.seed(12)

sim <- rpois(1000, lambda)

cat(sprintf(
  "Simulated 1000 Poisson years: mean = %.2f, variance = %.2f\n",
  mean(sim), var(sim)
))

# Group the tail for chi-square goodness-of-fit test
bins <- c(0, 1, 2, 3, 4, 5, Inf)

obs_b <- table(
  cut(x, bins - 0.5, right = FALSE)
)

p_b <- diff(
  ppois(c(-1, 0, 1, 2, 3, 4), lambda)
)

p_b <- c(p_b, 1 - sum(p_b))

chi <- sum(
  (as.vector(obs_b) - length(x) * p_b)^2 /
    (length(x) * p_b)
)

dfree <- length(p_b) - 1 - 1

cat(sprintf(
  "Chi-square goodness of fit: X2 = %.2f, df = %d, p = %.4f\n",
  chi,
  dfree,
  pchisq(chi, dfree, lower.tail = FALSE)
))


# ============================================================================
# STEP 2: GAMMA MAXIMUM LIKELIHOOD USING optim()
# ============================================================================

cat("\n\n[2] GAMMA DISTRIBUTION - MAXIMUM LIKELIHOOD\n")

data(groundbeef, package = "fitdistrplus")

s <- groundbeef$serving

cat(
  "Ground-beef serving sizes (g):",
  length(s),
  "servings\n"
)

print(summary(s))

# Negative log-likelihood
negll <- function(par) {
  -sum(
    dgamma(
      s,
      shape = par[1],
      rate = par[2],
      log = TRUE
    )
  )
}

# Method-of-moments starting values
start <- c(
  shape = mean(s)^2 / var(s),
  rate = mean(s) / var(s)
)

cat("\nMethod-of-moments starting values:\n")
print(round(start, 4))

# Optimisation using L-BFGS-B
opt <- optim(
  start,
  negll,
  method = "L-BFGS-B",
  lower = c(1e-6, 1e-6),
  hessian = TRUE
)

# Standard errors from Hessian
se <- sqrt(
  diag(solve(opt$hessian))
)

cat("\noptim() estimates:\n")

print(
  round(
    cbind(
      estimate = opt$par,
      std_error = se
    ),
    5
  )
)

cat(
  "Maximised log-likelihood:",
  round(-opt$value, 3),
  "| converged:",
  opt$convergence == 0,
  "\n"
)

# Check using MASS::fitdistr
fd <- fitdistr(
  s,
  "gamma",
  start = as.list(start),
  lower = c(1e-6, 1e-6)
)

cat("\nMASS::fitdistr check:\n")
print(fd)


# ============================================================================
# STEP 3: COMPARE GAMMA, WEIBULL AND LOG-NORMAL DISTRIBUTIONS
# ============================================================================

cat("\n\n[3] DISTRIBUTION FITTING AND GOODNESS OF FIT\n")

f_gamma <- fitdist(s, "gamma")

f_weib <- fitdist(s, "weibull")

f_lnorm <- fitdist(s, "lnorm")

fits <- list(
  f_gamma,
  f_weib,
  f_lnorm
)

nm <- c(
  "gamma",
  "Weibull",
  "log-normal"
)

# Goodness-of-fit statistics
gof <- gofstat(
  fits,
  fitnames = nm
)

cat("\nGoodness of fit:\n")

print(
  round(
    rbind(
      AIC = gof$aic,
      BIC = gof$bic,
      KS_statistic = gof$ks
    ),
    4
  )
)

cat("\nKolmogorov-Smirnov test decisions:\n")
print(gof$kstest)

cat(
  "\nBest distribution by AIC:",
  nm[which.min(gof$aic)],
  "\n"
)


# ============================================================================
# STEP 4: BOOTSTRAP CONFIDENCE INTERVAL FOR MEDIAN
# ============================================================================

cat("\n\n[4] BOOTSTRAP CONFIDENCE INTERVAL\n")

set.seed(12)

b <- boot(
  s,
  statistic = function(d, i) {
    median(d[i])
  },
  R = 2000
)

cat(
  "Sample median:",
  median(s),
  "g | bootstrap SE:",
  round(sd(b$t), 3),
  "\n"
)

boot_result <- boot.ci(
  b,
  type = c("perc", "bca")
)

print(boot_result)


# ============================================================================
# STEP 5: ONE-WAY ANOVA, ASSUMPTION TESTS AND KRUSKAL-WALLIS
# ============================================================================

cat("\n\n[5] CHICK WEIGHTS BY FEED SUPPLEMENT\n")

cat("\nDescriptive statistics:\n")

print(
  aggregate(
    weight ~ feed,
    data = chickwts,
    FUN = function(w) {
      c(
        n = length(w),
        mean = round(mean(w), 1),
        sd = round(sd(w), 1)
      )
    }
  )
)

# One-way ANOVA
fit <- aov(
  weight ~ feed,
  data = chickwts
)

cat("\nOne-way ANOVA results:\n")
print(summary(fit))

# Shapiro-Wilk residual normality test
cat("\nNormality of residuals:\n")

shapiro_result <- shapiro.test(
  residuals(fit)
)

print(shapiro_result)

# Bartlett equal-variance test
cat("\nEqual variances:\n")

bartlett_result <- bartlett.test(
  weight ~ feed,
  data = chickwts
)

print(bartlett_result)

# Tukey pairwise comparison
tk <- TukeyHSD(fit)$feed

cat("\nTukey HSD - significant pairs (adjusted p < 0.05):\n")

print(
  round(
    tk[tk[, "p adj"] < 0.05, ],
    4
  )
)

# Non-parametric confirmation
cat("\nKruskal-Wallis test:\n")

kw <- kruskal.test(
  weight ~ feed,
  data = chickwts
)

print(kw)


# ============================================================================
# STEP 6: SAVE FOUR HIGH-RESOLUTION GRAPHS
# ============================================================================

# GRAPH 1: Observed versus Poisson expected frequencies

png(
  "plots/exp12_poisson_discoveries.png",
  width = 1800,
  height = 1200,
  res = 180
)

barplot(
  rbind(as.vector(obs), expd),
  beside = TRUE,
  names.arg = k,
  col = c("steelblue", "grey80"),
  legend.text = c("Observed", "Poisson expected"),
  args.legend = list(bty = "n"),
  xlab = "Discoveries in a year",
  ylab = "Years",
  main = "Discoveries per Year vs Poisson Model"
)

dev.off()


# GRAPH 2: Density and Q-Q comparison

png(
  "plots/exp12_distribution_fits.png",
  width = 2000,
  height = 1200,
  res = 180
)

par(
  mfrow = c(1, 2),
  mar = c(5, 5, 4, 2)
)

denscomp(
  fits,
  legendtext = nm,
  main = "Histogram and Fitted Densities",
  xlab = "Serving size (g)"
)

qqcomp(
  fits,
  legendtext = nm,
  main = "Q-Q Plot"
)

dev.off()


# GRAPH 3: Bootstrap distribution of median

png(
  "plots/exp12_bootstrap_median.png",
  width = 1800,
  height = 1200,
  res = 180
)

hist(
  b$t,
  breaks = 30,
  col = "lightblue",
  border = "white",
  main = "Bootstrap Distribution of Median Serving Size",
  xlab = "Median serving size (g)",
  ylab = "Frequency"
)

abline(
  v = median(s),
  lwd = 2,
  col = "red"
)

dev.off()


# GRAPH 4: Chick weight by feed supplement

png(
  "plots/exp12_chick_feed_boxplot.png",
  width = 1800,
  height = 1200,
  res = 180
)

boxplot(
  weight ~ feed,
  data = chickwts,
  col = "wheat",
  ylab = "Weight after 6 weeks (g)",
  xlab = "Feed supplement",
  main = "Chick Weight by Feed Supplement",
  cex.axis = 1.1,
  cex.lab = 1.2
)

dev.off()


# ============================================================================
# STEP 7: DISPLAY THE GRAPHS IN RSTUDIO
# ============================================================================

cat("\nDisplaying the four graphs...\n")

barplot(
  rbind(as.vector(obs), expd),
  beside = TRUE,
  names.arg = k,
  col = c("steelblue", "grey80"),
  legend.text = c("Observed", "Poisson expected"),
  args.legend = list(bty = "n"),
  xlab = "Discoveries in a year",
  ylab = "Years",
  main = "Discoveries per Year vs Poisson Model"
)

par(mfrow = c(1, 2))

denscomp(
  fits,
  legendtext = nm,
  main = "Histogram and Fitted Densities",
  xlab = "Serving size (g)"
)

qqcomp(
  fits,
  legendtext = nm,
  main = "Q-Q Plot"
)

par(mfrow = c(1, 1))

hist(
  b$t,
  breaks = 30,
  col = "lightblue",
  main = "Bootstrap Distribution of Median Serving Size",
  xlab = "Median serving size (g)"
)

abline(
  v = median(s),
  lwd = 2,
  col = "red"
)

boxplot(
  weight ~ feed,
  data = chickwts,
  col = "wheat",
  ylab = "Weight after 6 weeks (g)",
  xlab = "Feed supplement",
  main = "Chick Weight by Feed Supplement"
)


# ============================================================================
# FINAL SUMMARY
# ============================================================================

cat("\n============================================================\n")
cat("EXPERIMENT 12 COMPLETED SUCCESSFULLY\n")
cat("============================================================\n")

cat("\nKey findings:\n")

cat(
  "Poisson mean:",
  round(lambda, 2),
  "| variance:",
  round(var(x), 2),
  "\n"
)

cat(
  "Probability of more than 6 discoveries:",
  round(ppois(6, lambda, lower.tail = FALSE), 4),
  "\n"
)

cat(
  "Gamma shape:",
  round(opt$par[1], 4),
  "| Gamma rate:",
  round(opt$par[2], 4),
  "\n"
)

cat(
  "Best distribution by AIC:",
  nm[which.min(gof$aic)],
  "\n"
)

cat(
  "Bootstrap median:",
  median(s),
  "g\n"
)

cat(
  "ANOVA p-value:",
  format.pval(
    summary(fit)[[1]][["Pr(>F)"]][1],
    digits = 4
  ),
  "\n"
)

cat("\nFour graphs saved in the plots folder:\n")
cat("1. exp12_poisson_discoveries.png\n")
cat("2. exp12_distribution_fits.png\n")
cat("3. exp12_bootstrap_median.png\n")
cat("4. exp12_chick_feed_boxplot.png\n")

cat("\nAll Experiment 12 tasks have been executed.\n")
