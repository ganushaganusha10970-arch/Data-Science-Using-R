# EXPERIMENT 20 – CASE STUDY: EXPLORATORY DATA ANALYSIS AND VISUALIZATION

## AIM
To explore the relationship between ozone, temperature and solar radiation using the built-in `airquality` dataset in R.

## QUESTION
Perform exploratory data analysis by handling missing values, calculating descriptive statistics and correlations, creating three graphs and summarizing the results.

## PROGRAM DESCRIPTION
The `airquality` dataset was used to select Temperature, Ozone and Solar Radiation. Missing values were identified and incomplete rows were removed using `complete.cases()`.

The program calculated summary statistics, mean values and Pearson correlations. Three graphs were created to visualize the relationships and ozone distribution.

## OUTPUT

**Missing Values**

| Variable | Missing Values |
|---|---:|
| Temperature | 0 |
| Ozone | 37 |
| Solar Radiation | 7 |

**Rows Used:** 111 out of 153.

**Descriptive Statistics**

| Variable | Minimum | Median | Mean | Maximum |
|---|---:|---:|---:|---:|
| Temperature | 57 | 79 | 77.79 | 97 |
| Ozone | 1 | 31 | 42.10 | 168 |
| Solar Radiation | 7 | 207 | 184.80 | 334 |

**Pearson Correlation**

| Variables | Correlation |
|---|---:|
| Temperature and Ozone | 0.699 |
| Solar Radiation and Ozone | 0.348 |

## GRAPHS

The following three graphs were generated:

1. Ozone vs Temperature
2. Ozone vs Solar Radiation
3. Ozone Distribution

![Experiment 20 Graph](../plots/exp20_airquality_eda.png)

**Figure 20.1:** Ozone against temperature and solar radiation, and the distribution of ozone.

## RESULT
The analysis used 111 complete records. Ozone showed a stronger positive correlation with temperature (0.699) than solar radiation (0.348). The ozone distribution was right-skewed, with a median of 31 ppb and a mean of 42.10 ppb.

Thus, exploratory data analysis and visualization were successfully performed using R.