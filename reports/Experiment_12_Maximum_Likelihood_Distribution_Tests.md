# EXPERIMENT 12 – Maximum Likelihood, Distribution Fitting and Statistical Tests
**Date:** 08/12/2026
## AIM

To fit probability distributions using maximum likelihood estimation, evaluate the goodness of fit, calculate bootstrap confidence intervals and perform statistical hypothesis tests using R.

## QUESTION

Three existing datasets are used: yearly counts of great inventions and discoveries from 1860 to 1959 (`discoveries`), serving sizes of ground-beef patties from a food-safety survey (`groundbeef`, 254 servings), and the weights of 71 chicks raised on six feed supplements (`chickwts`).

The experiment aims to identify suitable probability distributions for the first two datasets and test whether feed type affects chick weight.

The program must:

1. Use the density, probability, quantile and random-generation functions of the Poisson distribution to compare observed and expected yearly discovery counts, calculate the probability of more than six discoveries in a year and test goodness of fit with a chi-square test.
2. Write the negative log-likelihood of the gamma distribution, minimise it using `optim()` for serving sizes, calculate standard errors from the Hessian and verify the estimates using `MASS::fitdistr()`.
3. Compare gamma, Weibull and log-normal distributions using Q-Q plots, AIC and the Kolmogorov–Smirnov test.
4. Calculate a bootstrap confidence interval for the median serving size using the `boot` package.
5. Perform one-way ANOVA of chick weight by feed type, apply Tukey's test, examine assumptions using Shapiro–Wilk and Bartlett tests, and confirm the results with the Kruskal–Wallis test.

## ALGORITHM

1. Load the required R packages: `MASS`, `fitdistrplus` and `boot`.
2. Load the built-in `discoveries` dataset and calculate the mean and variance of yearly discoveries.
3. Calculate observed and expected frequencies using Poisson distribution functions.
4. Calculate the probability of more than six discoveries, the probability of no discoveries and the 90th percentile.
5. Simulate 1,000 Poisson observations and perform a chi-square goodness-of-fit test.
6. Load the `groundbeef` dataset and extract the serving-size measurements.
7. Define the negative gamma log-likelihood function and calculate starting parameters using the method of moments.
8. Minimise the negative log-likelihood with `optim()` and calculate standard errors from the Hessian matrix.
9. Verify the gamma parameter estimates using `MASS::fitdistr()`.
10. Fit gamma, Weibull and log-normal distributions using `fitdist()`.
11. Compare the fitted distributions using AIC, BIC, Q-Q plots and the Kolmogorov–Smirnov test.
12. Apply bootstrap resampling with 2,000 replications to estimate the confidence interval for the median.
13. Load `chickwts` and calculate descriptive statistics for each feed supplement.
14. Perform one-way ANOVA and test residual normality and equality of variances.
15. Perform Tukey's HSD pairwise comparison and the Kruskal–Wallis non-parametric test.
16. Generate and save four graphical outputs representing Poisson fitting, distribution comparison, bootstrap distribution and chick weights.

## PROGRAM

```r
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
```

## OUTPUT

### 1. Poisson distribution for yearly discoveries

```text
[1] Great discoveries per year, 1860-1959: 100 years

Mean = 3.10, variance = 5.08 (Poisson expects them to be equal)

Years with 0, 1, 2, ... discoveries:

           0  1    2    3    4    5   6   7   8   9  10 11 12
observed  9.0 12 26.0 20.0 12.0 7.0 6.0 4.0 1.0 1.0 1.0 0 1
expected  4.5 14 21.6 22.4 17.3 10.7 5.6 2.5 1.0 0.3 0.1 0 0

P(more than 6 discoveries in a year) = 0.0388
P(no discovery in a year)             = 0.0450

90% of years have at most 5 discoveries

Simulated 1000 Poisson years:
mean = 3.06, variance = 2.90

Chi-square goodness of fit:
X2 = 7.56, df = 4, p = 0.1090
```

### 2. Gamma distribution – Maximum Likelihood Estimation

```text
[2] Ground-beef serving sizes (g): 254 servings

Min.     1st Qu.   Median   Mean    3rd Qu.   Max.
10.00    50.00     79.00    73.65   100.00    200.00

Method-of-moments start:
shape = 4.2118
rate  = 0.0572

optim() estimates:

       estimate   std_error
shape  4.21183    0.35935
rate   0.05720    0.00518

Maximised log-likelihood: -1253.796
Converged: TRUE
```

**Verification using MASS::fitdistr():**

```text
      shape          rate
  4.211833392    0.057196572
 (0.359345474) (0.005181243)
```

The estimates from `optim()` agree with the estimates obtained from `MASS::fitdistr()`.

### 3. Distribution comparison and goodness of fit

| Statistic | Gamma | Weibull | Log-normal |
|---|---:|---:|---:|
| AIC | 2511.2502 | 2514.4494 | 2526.6386 |
| BIC | 2518.3249 | 2521.5241 | 2533.7133 |
| KS statistic | 0.1281 | 0.1397 | 0.1493 |

```text
KS test decisions:

gamma       Weibull     log-normal
"rejected"  "rejected"  "rejected"

Best by AIC: gamma
```

Among the three fitted distributions, Gamma has the lowest AIC and BIC. The Kolmogorov–Smirnov tests reject all three fitted distributions for the observed sample.

### 4. Bootstrap confidence interval for the median

```text
[4] Sample median: 79 g
Bootstrap SE: 6.614

Based on 2000 bootstrap replicates

95% Confidence Intervals:

             Percentile       BCa
             (60, 80)        (60, 80)
```

Both the percentile and bias-corrected and accelerated (BCa) bootstrap methods give a 95% confidence interval from 60 g to 80 g.

### 5. Chick weights by feed supplement

**Descriptive statistics:**

| Feed | Number of chicks | Mean weight (g) | Standard deviation |
|---|---:|---:|---:|
| Casein | 12 | 323.6 | 64.4 |
| Horsebean | 10 | 160.2 | 38.6 |
| Linseed | 12 | 218.8 | 52.2 |
| Meatmeal | 11 | 276.9 | 64.9 |
| Soybean | 14 | 246.4 | 54.1 |
| Sunflower | 12 | 328.9 | 48.8 |

**One-way ANOVA:**

```text
             Df   Sum Sq   Mean Sq   F value    Pr(>F)
feed          5   231129    46226     15.37    5.94e-10 ***
Residuals    65   195556     3009

Signif. codes:
0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

**Normality of residuals – Shapiro–Wilk test:**

```text
W = 0.98616
p-value = 0.6272
```

**Equality of variances – Bartlett test:**

```text
Bartlett's K-squared = 3.2597
df = 5
p-value = 0.66
```

**Tukey HSD – significant pairs:**

| Comparison | Difference | Lower limit | Upper limit | Adjusted p-value |
|---|---:|---:|---:|---:|
| horsebean–casein | -163.3833 | -232.3469 | -94.4198 | 0.0000 |
| linseed–casein | -104.8333 | -170.5875 | -39.0792 | 0.0002 |
| soybean–casein | -77.1548 | -140.5171 | -13.7925 | 0.0084 |
| meatmeal–horsebean | 116.7091 | 46.3351 | 187.0831 | 0.0001 |
| soybean–horsebean | 86.2286 | 19.5417 | 152.9155 | 0.0042 |
| sunflower–horsebean | 168.7167 | 99.7531 | 237.6802 | 0.0000 |
| sunflower–linseed | 110.1667 | 44.4125 | 175.9208 | 0.0001 |
| sunflower–soybean | 82.4881 | 19.1258 | 145.8504 | 0.0039 |

**Kruskal–Wallis non-parametric test:**

```text
Kruskal-Wallis chi-squared = 37.343
df = 5
p-value = 5.113e-07
```

## GRAPHICAL OUTPUT

### Figure 12.1 – Observed Discoveries versus Poisson Expected Frequencies

![Experiment 12 – Poisson Distribution](../plots/exp12_poisson_discoveries.png)

This grouped bar chart compares observed yearly discovery counts with the frequencies expected under the Poisson distribution. It helps evaluate how closely the theoretical distribution represents the recorded discoveries.

### Figure 12.2 – Comparison of Gamma, Weibull and Log-normal Distributions

![Experiment 12 – Distribution Fitting and Q-Q Plots](../plots/exp12_distribution_fits.png)

The figure contains a histogram with fitted probability density curves and a Q-Q plot comparing the observed serving sizes with the fitted Gamma, Weibull and log-normal distributions. It helps assess the relative distributional fit.

### Figure 12.3 – Bootstrap Distribution of Median Serving Size

![Experiment 12 – Bootstrap Median](../plots/exp12_bootstrap_median.png)

The histogram represents the bootstrap distribution of the median serving size based on 2,000 resampling iterations. The red vertical line identifies the original sample median of 79 g.

### Figure 12.4 – Chick Weight by Feed Supplement

![Experiment 12 – Chick Weight by Feed](../plots/exp12_chick_feed_boxplot.png)

The boxplot compares the distribution of chick weights across six feed supplements. It displays the median, quartiles, variability and potential outliers for each feed group.

## CONCEPT EXPLANATION

**1. Poisson distribution:** The Poisson distribution models the number of events occurring within a fixed interval when events occur independently at a constant average rate.

**2. Poisson functions:** R provides four main functions: `dpois()` calculates probability mass, `ppois()` calculates cumulative probabilities, `qpois()` calculates quantiles and `rpois()` generates random Poisson observations.

**3. Goodness-of-fit test:** The chi-square goodness-of-fit test compares observed frequencies with expected frequencies from a theoretical distribution. A large p-value indicates insufficient evidence to reject the specified distribution.

**4. Maximum Likelihood Estimation:** Maximum likelihood estimates model parameters by finding the parameter values that maximise the likelihood of observing the given dataset.

**5. Negative log-likelihood:** The negative log-likelihood converts the maximisation problem into a minimisation problem, making it convenient for optimisation functions such as `optim()`.

**6. Gamma distribution:** The Gamma distribution is a continuous probability distribution defined by shape and rate parameters. It is useful for modelling positive, right-skewed measurements such as serving sizes.

**7. optim():** The `optim()` function performs numerical optimisation. In this experiment, it minimises the negative gamma log-likelihood using the L-BFGS-B method.

**8. Hessian matrix:** The Hessian contains second derivatives of the objective function. Its inverse provides an approximation to the covariance matrix of the estimated parameters, allowing standard errors to be calculated.

**9. MASS::fitdistr():** This function estimates distribution parameters using maximum likelihood and provides an independent comparison with the custom optimisation result.

**10. Distribution fitting:** The `fitdist()` function fits probability distributions to sample data. Gamma, Weibull and log-normal distributions were compared in this experiment.

**11. AIC and BIC:** Akaike Information Criterion and Bayesian Information Criterion compare statistical models while accounting for model complexity. Lower values indicate a preferable model among the fitted candidates.

**12. Kolmogorov–Smirnov test:** The KS test compares the empirical cumulative distribution of a sample with a theoretical distribution or another sample. It measures the maximum difference between the cumulative distributions.

**13. Q-Q plot:** A quantile–quantile plot compares observed sample quantiles with theoretical quantiles. It helps identify differences between the observed data and a fitted distribution.

**14. Bootstrap resampling:** Bootstrap repeatedly samples observations with replacement to estimate the sampling distribution and uncertainty of a statistic.

**15. Confidence interval:** A confidence interval provides a range of plausible values for a population parameter. The percentile and BCa methods were used to estimate the median serving-size interval.

**16. One-way ANOVA:** Analysis of variance tests whether the means of three or more independent groups differ significantly. Here it evaluates whether feed supplement affects chick weight.

**17. Shapiro–Wilk test:** The Shapiro–Wilk test checks whether model residuals are consistent with a normal distribution.

**18. Bartlett test:** The Bartlett test checks the equality of variances among multiple groups.

**19. Tukey's HSD:** Tukey's Honestly Significant Difference test performs pairwise comparisons between group means while controlling the family-wise error rate.

**20. Kruskal–Wallis test:** The Kruskal–Wallis test is a non-parametric alternative to one-way ANOVA. It compares the distributions of independent groups using ranks.

## RESULT

The yearly discoveries dataset had a Poisson mean of 3.10 and variance of 5.08. The probability of more than six discoveries in a year was 0.0388, and the chi-square goodness-of-fit test gave p = 0.1090. The variance exceeding the mean indicates some over-dispersion relative to the Poisson assumption.

Maximum likelihood estimation of the Gamma distribution using `optim()` produced a shape parameter of 4.21 and a rate parameter of 0.057, with standard errors of approximately 0.359 and 0.005 respectively. These estimates agreed with `MASS::fitdistr()`. Among Gamma, Weibull and log-normal distributions, Gamma had the lowest AIC, although the KS tests rejected all three fitted distributions for the observed sample.

The bootstrap median was 79 g, with a 95% confidence interval from 60 g to 80 g using both percentile and BCa methods. One-way ANOVA showed that feed supplement significantly affected chick weight (F = 15.37, p < 0.001). The Shapiro–Wilk and Bartlett tests did not indicate violations of the residual-normality and equal-variance assumptions. Tukey's HSD identified eight significant feed-group comparisons, and the Kruskal–Wallis test independently supported differences among the feed groups.

Thus, maximum likelihood estimation, probability distribution fitting, bootstrap confidence intervals and parametric and non-parametric statistical tests were successfully performed using R.