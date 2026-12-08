# EXPERIMENT 3 – Exploratory Data Analysis (EDA)
**Date:** 07/12/2026
## AIM:

To summarise and explore a dataset using descriptive statistics, outlier detection and correlation in R.

## QUESTION:

A company wants to understand the pattern of its employee records before building any model. Perform an exploratory data analysis in R on a dataset of at least 15 employees with the variables Age, Experience (years) and Salary.

The program must:

1. Create the data frame and display its structure and a summary of every variable.
2. Calculate the mean, median and mode of Salary (write a user-defined function for the mode using table() and which.max()).
3. Calculate the range, variance, standard deviation, quartiles and interquartile range (IQR) of Salary.
4. Identify outliers using the 1.5 × IQR rule and confirm them with boxplot.stats().
5. Find the correlation between Experience and Salary using cor() and show the correlation matrix of all numeric columns.
6. Compare the mean and median to comment on the shape (skewness) of the Salary distribution, and state your key findings from the EDA.

## ALGORITHM:

**Step 1:** Start.

**Step 2:** Create a data frame of 15 employees with the variables Age, Experience and Salary.

**Step 3:** Display the structure and the summary of the data using str() and summary().

**Step 4:** Compute the central tendency of Salary: mean(), median() and a user-defined mode function built with table() and which.max().

**Step 5:** Compute the dispersion of Salary: range(), var(), sd(), quantile() and IQR().

**Step 6:** Find the lower fence = Q1 − 1.5 × IQR and the upper fence = Q3 + 1.5 × IQR; values outside the fences are outliers. Confirm with boxplot.stats().

**Step 7:** Find the correlation between the variables using cor() and display the correlation matrix.

**Step 8:** Compare the mean and the median to decide the skewness of the distribution and state the findings.

**Step 9:** Stop.

## PROGRAM (R):

```r
# Experiment 3: Exploratory Data Analysis

emp <- data.frame(
  Age        = c(23,25,27,28,30,32,34,35,38,40,42,45,48,50,55),
  Experience = c(1,2,3,4,6,8,9,10,13,15,17,20,22,25,30),
  Salary     = c(28,30,34,36,42,48,50,54,62,68,74,80,86,92,250)
)

# Structure and summary
str(emp)
summary(emp)

# Mode function
get_mode <- function(x) {
  as.numeric(names(which.max(table(x))))
}

cat("\nMean   :", mean(emp$Salary), "\n")
cat("Median :", median(emp$Salary), "\n")
cat(
  "Mode   :", get_mode(emp$Salary),
  "(all values occur once, so first value is shown)\n"
)

# Spread
cat("\nRange    :", range(emp$Salary), "\n")
cat("Variance :", round(var(emp$Salary), 2), "\n")
cat("Std. Dev :", round(sd(emp$Salary), 2), "\n")

q <- quantile(emp$Salary)
print(q)

cat("IQR      :", IQR(emp$Salary), "\n")

# Outliers by 1.5 x IQR rule
lower <- q[2] - 1.5 * IQR(emp$Salary)
upper <- q[4] + 1.5 * IQR(emp$Salary)

cat("\nLower fence:", lower, "| Upper fence:", upper, "\n")

cat(
  "Outliers   :",
  emp$Salary[emp$Salary < lower | emp$Salary > upper],
  "\n"
)

cat(
  "boxplot.stats outliers:",
  boxplot.stats(emp$Salary)$out,
  "\n"
)

# Correlation
cat(
  "\nCor(Experience, Salary):",
  round(cor(emp$Experience, emp$Salary), 3),
  "\n"
)

print(round(cor(emp), 3))

# Shape
cat(
  "\nMean > Median:",
  mean(emp$Salary) > median(emp$Salary),
  "-> right (positive) skew\n"
)
```

## SAMPLE OUTPUT:

```text
'data.frame': 15 obs. of 3 variables:
 $ Age        : num 23 25 27 28 30 32 34 35 38 40 ...
 $ Experience: num 1 2 3 4 6 8 9 10 13 15 ...
 $ Salary    : num 28 30 34 36 42 48 50 54 62 68 ...

Mean   : 68.93333
Median : 54
Mode   : 28 (all values occur once, so first value is shown)

Range    : 28 250
Variance : 2931.92
Std. Dev : 54.15

  0% 25% 50% 75% 100%
  28  39  54  77  250

IQR      : 38

Lower fence: -18 | Upper fence: 134
Outliers   : 250
boxplot.stats outliers: 250

Cor(Experience, Salary): 0.823

             Age Experience Salary
Age        1.000      0.998  0.804
Experience 0.998      1.000  0.823
Salary     0.804      0.823  1.000

Mean > Median: TRUE -> right (positive) skew
```

## CONCEPT EXPLANATION:

Exploratory Data Analysis (EDA) is the first look at the data, used to understand its shape, spread, unusual values and relationships before any model is built.

Measures of central tendency describe the centre of the data: the mean is the average, the median is the middle value and the mode is the most frequent value. Measures of dispersion describe the spread: range (maximum − minimum), variance and standard deviation (average distance from the mean), and the interquartile range IQR = Q3 − Q1, which covers the middle 50% of the data.

The 1.5 × IQR rule marks a value as an outlier if it lies below Q1 − 1.5 × IQR or above Q3 + 1.5 × IQR; this is the same rule used by boxplots. Outliers pull the mean towards them but hardly change the median. When the mean is greater than the median the distribution is right (positively) skewed, and when it is smaller the distribution is left skewed.

The correlation coefficient r lies between −1 and +1. A value near +1 means that both variables increase together. Correlation does not prove that one variable causes the other. Age and Experience are almost perfectly correlated (0.998), which is a warning about multicollinearity if both were used in a model.

## RESULT:

The EDA of the employee data gave a mean salary of 68.93 against a median of 54, a standard deviation of 54.15 and an IQR of 38. The salary 250 lies above the upper fence of 134 and was detected as the only outlier by both methods. The correlation between Experience and Salary is 0.823. Since the mean is greater than the median, the salary distribution is right skewed because of the outlier.