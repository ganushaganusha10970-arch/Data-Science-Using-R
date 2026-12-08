# EXPERIMENT 9 – Ordered and Unordered Factors in Statistical Models

## AIM

To manage ordered and unordered factors in R, and study how R encodes them in statistical models.

## QUESTION

A jewellery retailer wants to know how a diamond's graded cut, colour and clarity affect its price, using 53,940 diamonds. A housing authority wants to know what drives tenants' satisfaction (Low, Medium, High), using a survey of 1,681 tenants. Analyse both with R's factor tools and models built on factors.

The program must:

1. Inspect the ordered factors cut, color and clarity; relevel and collapse levels, and band carat weight with `cut()`.
2. Show how R turns factors into model columns with `model.matrix()` under polynomial (the default for ordered factors), treatment and sum-to-zero contrasts.
3. Fit `lm(log(price) ~ log(carat) + cut + color + clarity)` under each contrast scheme, and explain why the coefficients change while the fitted values do not.
4. Fit a proportional-odds model with `MASS::polr` on the housing survey, report odds ratios and predicted probabilities, and compare it with a multinomial model using `nnet::multinom` by AIC.
5. Show two common factor pitfalls: `as.numeric()` on a factor of numbers (mtcars cylinders), and unused levels left behind after subsetting.

## ALGORITHM

1. Load the required R packages: `ggplot2`, `MASS` and `nnet`.
2. Load the diamonds dataset and inspect the ordered factor variables cut, color and clarity.
3. Convert cut into an unordered factor and change its reference level to Ideal.
4. Collapse clarity into three levels: Low, Mid and High.
5. Divide carat weight into intervals using the `cut()` function.
6. Calculate median diamond prices for each cut and carat-weight category.
7. Generate model matrices using polynomial, treatment and sum-to-zero contrasts.
8. Fit linear regression models using all three contrast schemes and compare coefficients, R-squared values and fitted values.
9. Fit a proportional-odds model using the housing dataset and calculate odds ratios and predicted probabilities.
10. Fit a multinomial model and compare both models using AIC and a likelihood-ratio test.
11. Demonstrate the numeric-factor conversion problem and remove unused levels using `droplevels()`.
12. Generate the boxplot to visualise logarithmic diamond prices across cut categories.

## PROGRAM

```r
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 9 - Ordered and Unordered Factors in Statistical Models
# Data: diamonds (ggplot2), housing (MASS), mtcars (base R)
# ============================================================================

suppressPackageStartupMessages({
  library(ggplot2)
  library(MASS)
  library(nnet)
})

cat("EXPERIMENT 9 - Ordered and Unordered Factors in Statistical Models\n")
cat("==================================================================\n\n")

dm <- as.data.frame(diamonds)

# ---- Step 1: inspect, relevel and collapse factors; band a number ----

cat("[1] Factor columns in diamonds:\n")

for (v in c("cut", "color", "clarity"))
  cat(sprintf(" %-8s ordered = %s | levels: %s\n", v, is.ordered(dm[[v]]),
              paste(levels(dm[[v]]), collapse = " < ")))

cut_u <- factor(dm$cut, ordered = FALSE)
cut_u <- relevel(cut_u, ref = "Ideal")

cat("\nUnordered copy of cut, reference level moved to 'Ideal':",
    levels(cut_u), "\n")

clarity3 <- dm$clarity

levels(clarity3) <- list(
  Low = c("I1", "SI2", "SI1"),
  Mid = c("VS2", "VS1"),
  High = c("VVS2", "VVS1", "IF")
)

cat("Clarity collapsed into 3 levels:\n")
print(table(clarity3))

carat_band <- cut(
  dm$carat,
  breaks = c(0, 0.5, 1, 1.5, 2, Inf),
  right = FALSE,
  labels = c("<0.5", "0.5-1", "1-1.5", "1.5-2", "2+")
)

cat("Carat weight banded with cut():\n")
print(table(carat_band))

cat("\nMedian price by cut and carat band:\n")
print(tapply(dm$price, list(dm$cut, carat_band), median))


# ---- Step 2: how factors become model columns ----

lv <- data.frame(
  cut = factor(levels(dm$cut), levels = levels(dm$cut), ordered = TRUE)
)

cat("\n[2] model.matrix for the 5 cut levels\n")

cat("Polynomial contrasts (default for ordered factors):\n")
print(round(model.matrix(~ cut, lv), 3))

cat("Treatment contrasts (dummy variables, first level = baseline):\n")
print(model.matrix(
  ~ cut, lv,
  contrasts.arg = list(cut = "contr.treatment")
))

cat("Sum-to-zero contrasts (effects relative to the grand mean):\n")
print(model.matrix(
  ~ cut, lv,
  contrasts.arg = list(cut = "contr.sum")
))


# ---- Step 3: same model, three contrast schemes ----

form <- log(price) ~ log(carat) + cut + color + clarity

schemes <- list(
  polynomial = "contr.poly",
  treatment = "contr.treatment",
  sum = "contr.sum"
)

fits <- lapply(schemes, function(s)
  lm(form, data = dm,
     contrasts = list(cut = s, color = s, clarity = s)))

cat("\n[3] Coefficients for cut under each scheme:\n")

for (s in names(fits)) {
  cf <- coef(fits[[s]])
  cat(" ", s, ":\n")
  print(round(cf[grep("^cut", names(cf))], 4))
}

cat("R-squared:",
    sapply(fits, function(f) round(summary(f)$r.squared, 5)), "\n")

cat("Fitted values identical across schemes:",
    isTRUE(all.equal(fitted(fits$polynomial),
                     fitted(fits$treatment))) &&
    isTRUE(all.equal(fitted(fits$treatment),
                     fitted(fits$sum))), "\n")

cat("Treatment coding: 'Ideal' cut costs",
    round(100 * (exp(coef(fits$treatment)["cutIdeal"]) - 1), 1),
    "% more than 'Fair' at the same carat, colour and clarity.\n")

boxplot(
  log(price) ~ cut,
  data = dm,
  col = "lightblue",
  ylab = "log(price)",
  main = "log(price) by cut (raw, not adjusted for carat)"
)


# ---- Step 4: ordinal model for housing satisfaction ----

cat("\n[4] Housing survey:", sum(housing$Freq),
    "tenants in", nrow(housing), "cells\n")

cat("Sat is ordered:", is.ordered(housing$Sat),
    "| levels:", levels(housing$Sat), "\n")

plr <- polr(
  Sat ~ Infl + Type + Cont,
  weights = Freq,
  data = housing,
  Hess = TRUE
)

print(summary(plr))

or <- exp(cbind(OR = coef(plr), suppressMessages(confint(plr))))

cat("Odds ratios with 95% CI (OR > 1 = higher satisfaction more likely):\n")
print(round(or, 3))

newd <- expand.grid(
  Infl = levels(housing$Infl),
  Type = "Tower",
  Cont = "High"
)

cat("\nPredicted satisfaction probabilities, tower block tenants with high contact:\n")
print(cbind(newd, round(predict(plr, newd, type = "probs"), 3)))

mn <- multinom(
  Sat ~ Infl + Type + Cont,
  weights = Freq,
  data = housing,
  trace = FALSE
)

cat("\nAIC - proportional odds:", round(AIC(plr), 2),
    "| multinomial:", round(AIC(mn), 2), "\n")

cat("Parameters - proportional odds:", length(coef(plr)) + length(plr$zeta),
    "| multinomial:", length(coef(mn)), "\n")

lr <- deviance(plr) - deviance(mn)

dfd <- length(coef(mn)) -
  (length(coef(plr)) + length(plr$zeta))

cat(sprintf(
  "Likelihood-ratio test: chi-sq = %.2f, df = %d, p = %.4f\n",
  lr, dfd, pchisq(lr, dfd, lower.tail = FALSE)
))


# ---- Step 5: two common factor pitfalls ----

cyl_f <- factor(mtcars$cyl)

cat("\n[5] Pitfall 1 - numbers stored as a factor (mtcars$cyl):\n")

cat(" levels:", levels(cyl_f), "\n")

cat(" as.numeric(cyl_f)[1:6]                 :",
    as.numeric(cyl_f)[1:6], " <- level codes!\n")

cat(" as.numeric(as.character(cyl_f))[1:6] :",
    as.numeric(as.character(cyl_f))[1:6], "\n")

cat(" mean wrong:", mean(as.numeric(cyl_f)),
    "| mean right:",
    mean(as.numeric(as.character(cyl_f))), "\n")

sub <- subset(dm, cut %in% c("Ideal", "Premium"))

cat("Pitfall 2 - unused levels after subsetting to Ideal and Premium:\n")
print(table(sub$cut))

cat("After droplevels():\n")
print(table(droplevels(sub)$cut))
```

## OUTPUT

### 1. Factor inspection and transformation

```text
EXPERIMENT 9 - Ordered and Unordered Factors in Statistical Models

[1] Factor columns in diamonds:
cut      ordered = TRUE | levels: Fair < Good < Very Good < Premium < Ideal
color    ordered = TRUE | levels: D < E < F < G < H < I < J
clarity  ordered = TRUE | levels: I1 < SI2 < SI1 < VS2 < VS1 < VVS2 < VVS1 < IF

Unordered copy of cut, reference level moved to 'Ideal':
Ideal Fair Good Very Good Premium

Clarity collapsed into 3 levels:
Low    Mid   High
23000  20429  10511

Carat weight banded with cut():
<0.5   0.5-1   1-1.5   1.5-2   2+
17674  17206   12825   4081    2154

Median price by cut and carat band:
           <0.5  0.5-1  1-1.5  1.5-2    2+
Fair        830  2221.0  4209  7521.5  12454.0
Good        645  2362.0  4899  9086.0  14998.0
Very Good   661  2422.0  5600 10522.0  15642.0
Premium     802  2340.5  5445 10743.0  15184.5
Ideal       808  2241.0  6323 11379.0  15908.0
```

### 2. Model matrix and contrasts

**Polynomial contrasts:**

```text
  (Intercept)  cut.L   cut.Q   cut.C   cut^4
1      1       -0.632   0.535  -0.316   0.120
2      1       -0.316  -0.267   0.632  -0.478
3      1        0.000  -0.535   0.000   0.717
4      1        0.316  -0.267  -0.632  -0.478
5      1        0.632   0.535   0.316   0.120
```

**Treatment contrasts:**

```text
  (Intercept)  cutGood  cutVery Good  cutPremium  cutIdeal
1      1          0          0            0          0
2      1          1          0            0          0
3      1          0          1            0          0
4      1          0          0            1          0
5      1          0          0            0          1
```

**Sum-to-zero contrasts:**

```text
  (Intercept)  cut1  cut2  cut3  cut4
1      1          1     0     0     0
2      1          0     1     0     0
3      1          0     0     1     0
4      1          0     0     0     1
5      1         -1    -1    -1    -1
```

### 3. Linear regression results

```text
[3] Coefficients for cut under each scheme:

Polynomial:
cut.L    0.1207
cut.Q   -0.0351
cut.C    0.0135
cut^4   -0.0016

Treatment:
cutGood        0.0800
cutVery Good   0.1172
cutPremium     0.1393
cutIdeal       0.1612

Sum:
cut1   -0.0996
cut2   -0.0195
cut3    0.0176
cut4    0.0398

R-squared: 0.98262 0.98262 0.98262

Fitted values identical across schemes: TRUE

Treatment coding: 'Ideal' cut costs 17.5% more than 'Fair'
at the same carat, colour and clarity.
```

### 4. Housing satisfaction model

```text
[4] Housing survey: 1681 tenants in 72 cells

Sat is ordered: TRUE
Levels: Low Medium High

Coefficients:
                 Value  Std. Error  t value
InflMedium       0.5664    0.10465    5.412
InflHigh         1.2888    0.12716   10.136
TypeApartment   -0.5724    0.11924   -4.800
TypeAtrium      -0.3662    0.15517   -2.360
TypeTerrace     -1.0910    0.15149   -7.202
ContHigh         0.3603    0.09554    3.771

Intercepts:
             Value  Std. Error  t value
Low|Medium   -0.4961  0.1248    -3.9739
Medium|High   0.6907  0.1255     5.5049

Residual Deviance: 3479.149
AIC: 3495.149
```

**Odds ratios with 95% confidence intervals:**

| Variable | OR | 2.5% | 97.5% |
|---|---:|---:|---:|
| InflMedium | 1.762 | 1.436 | 2.164 |
| InflHigh | 3.628 | 2.832 | 4.663 |
| TypeApartment | 0.564 | 0.446 | 0.712 |
| TypeAtrium | 0.693 | 0.511 | 0.940 |
| TypeTerrace | 0.336 | 0.249 | 0.451 |
| ContHigh | 1.434 | 1.189 | 1.730 |

**Predicted satisfaction probabilities for tower block tenants with high contact:**

| Influence | Type | Contact | Low | Medium | High |
|---|---|---|---:|---:|---:|
| Low | Tower | High | 0.298 | 0.284 | 0.418 |
| Medium | Tower | High | 0.194 | 0.247 | 0.559 |
| High | Tower | High | 0.105 | 0.172 | 0.723 |

```text
AIC - proportional odds: 3495.15 | multinomial: 3498.08

Parameters - proportional odds: 8 | multinomial: 14

Likelihood-ratio test:
chi-sq = 9.07, df = 6, p = 0.1699
```

### 5. Common factor pitfalls

```text
[5] Pitfall 1 - numbers stored as a factor (mtcars$cyl):

levels: 4 6 8

as.numeric(cyl_f)[1:6]:
2 2 1 2 3 2 <- level codes!

as.numeric(as.character(cyl_f))[1:6]:
6 6 4 6 8 6

mean wrong: 2.09375
mean right: 6.1875
```

**Unused levels after subsetting to Ideal and Premium:**

```text
     Fair      Good Very Good   Premium    Ideal
        0         0         0     13791    21551

After droplevels():

Premium   Ideal
  13791   21551
```

## GRAPHICAL OUTPUT

**Figure 9.1 – Logarithmic Diamond Price by Cut**

![Experiment 9 – Factor Boxplot](../plots/exp9_factor_boxplot.png)

The boxplot displays the distribution of logarithmic diamond prices across five cut categories: Fair, Good, Very Good, Premium and Ideal. It shows the median, quartiles, spread and outliers for each category. The plot uses raw prices and is not adjusted for carat weight.

## CONCEPT EXPLANATION

**1. Ordered and unordered factors:** Ordered factors contain levels with a meaningful ranking, while unordered factors represent categories without an inherent order.

**2. Factor releveling:** Releveling changes the reference category used for comparisons in statistical models.

**3. Factor collapsing:** Multiple factor levels can be grouped into broader categories to simplify analysis.

**4. Model matrix and contrasts:** The `model.matrix()` function converts categorical variables into numerical columns for statistical models. Polynomial, treatment and sum-to-zero contrasts represent factor levels differently.

**5. Linear regression:** Different contrast schemes produce different coefficient representations, but the fitted values and R-squared remain the same when they represent the same model.

**6. Proportional-odds model:** `MASS::polr()` models ordered satisfaction categories using explanatory variables and produces odds ratios and predicted probabilities.

**7. Multinomial model:** `nnet::multinom()` models categorical outcomes without assuming an ordering. AIC is used to compare the fitted models.

**8. Numeric-factor conversion:** Applying `as.numeric()` directly to a factor returns its internal level codes instead of the original numeric values. Converting through `as.character()` preserves the actual values.

**9. Removing unused levels:** The `droplevels()` function removes factor categories that are no longer present after subsetting.

## RESULT

Factor levels were reordered, collapsed and created by banding carat with `cut()`. The model matrix was shown under polynomial, treatment and sum-to-zero contrasts, and all three schemes gave the same fitted values (R-squared 0.983). With treatment coding, an Ideal cut cost 17.5% more than a Fair cut of the same carat, colour and clarity.

The proportional-odds model for housing satisfaction gave odds ratios of 3.63 for high influence and 0.34 for terrace housing. The likelihood-ratio test (p = 0.17) showed it fits as well as the multinomial model with six fewer parameters. The `as.numeric()` and unused-level pitfalls were demonstrated and fixed.

Thus, ordered and unordered factors were successfully managed and applied in statistical models using R.