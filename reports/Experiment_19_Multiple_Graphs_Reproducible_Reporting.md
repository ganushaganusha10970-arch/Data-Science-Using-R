# EXPERIMENT 19 – Multiple Graphs and Reproducible Reporting in R

## AIM

To combine three complementary base R graphs in one plotting window and export them as a single figure.

## QUESTION

Using the built-in `airquality` dataset, plot a histogram of temperature, a scatter plot of temperature against ozone and a box plot of temperature by month. Use graphical parameters to arrange the graphs in one window and export the figure for documentation.

## ALGORITHM

1. Load the built-in `airquality` dataset.
2. Create a month factor for May to September.
3. Identify complete observations containing both ozone and temperature values.
4. Set the graphical layout to display three plots in one row using `par(mfrow = c(1, 3))`.
5. Draw a histogram to show the temperature distribution.
6. Draw a scatter plot to show the relationship between ozone and temperature.
7. Draw a box plot to compare temperature across different months.
8. Export all three graphs into one PNG file using `png()`.
9. Calculate the number of available temperature readings and complete ozone-temperature pairs.
10. Calculate and display the median temperature for each month.

## PROGRAM

**R script:** `experiments/Experiment_19_Multiple_Graphs_Reproducible_Reporting.R`

```r
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# EXPERIMENT 19 - Multiple Graphs and Reproducible Reporting in R
# Dataset: airquality
# ============================================================================

aq <- airquality

# Create plots folder
dir.create("plots", showWarnings = FALSE)

months <- factor(
  aq$Month,
  levels = 5:9,
  labels = month.abb[5:9]
)

has_pair <- complete.cases(
  aq[, c("Ozone", "Temp")]
)

# Draw three graphs
draw_panels <- function() {

  old_par <- par(
    mfrow = c(1, 3),
    mar = c(4.3, 4.35, 2.7, 0.7),
    mgp = c(2.5, 0.75, 0),
    las = 1,
    cex.main = 1
  )

  on.exit(par(old_par))

  # Graph 1: Temperature histogram
  hist(
    aq$Temp,
    main = "Temperature Distribution",
    xlab = "Temperature (F)",
    col = "#80B6C8",
    border = "white"
  )

  # Graph 2: Temperature vs Ozone
  plot(
    aq$Ozone[has_pair],
    aq$Temp[has_pair],
    main = "Temperature vs Ozone",
    xlab = "Ozone (ppb)",
    ylab = "Temperature (F)",
    pch = 19,
    col = "#15607A"
  )

  # Graph 3: Temperature by Month
  boxplot(
    aq$Temp ~ months,
    main = "Temperature by Month",
    xlab = "Month",
    ylab = "Temperature (F)",
    col = "#A8CEC0",
    cex.axis = 0.9
  )
}

# Export all three graphs into one PNG file
image_file <- "plots/exp19_airquality_panels.png"

png(
  image_file,
  width = 10,
  height = 3.7,
  units = "in",
  res = 300,
  pointsize = 15
)

draw_panels()
invisible(dev.off())

# Display graphs in RStudio
draw_panels()

# Output details
cat("Temperature readings:", sum(!is.na(aq$Temp)), "\n")
cat("Complete ozone-temperature pairs:", sum(has_pair), "\n")

cat("Median temperature by month (F)\n")

print(
  tapply(aq$Temp, months, median)
)

cat("PNG saved:", file.exists(image_file), "\n")
cat("File:", image_file, "\n")

cat("\nEXPERIMENT 19 COMPLETED SUCCESSFULLY\n")
```

## OUTPUT

### 1. Temperature readings

```text
Temperature readings: 153
Complete ozone-temperature pairs: 116
```

### 2. Median temperature by month

```text
Median temperature by month (F)

May Jun Jul Aug Sep
66  78  84  82  76
```

### 3. Image export confirmation

```text
PNG saved: TRUE
File: plots/exp19_airquality_panels.png

EXPERIMENT 19 COMPLETED SUCCESSFULLY
```

## GRAPHICAL OUTPUT

### Figure 19.1 – Temperature Distribution, Temperature Against Ozone, and Temperature by Month

![Experiment 19 – Airquality Three Graphs](../plots/exp19_airquality_panels.png)

The figure contains three graphs:

1. **Histogram:** Displays the distribution of all 153 temperature readings.
2. **Scatter plot:** Shows the relationship between temperature and ozone using 116 complete observations.
3. **Box plot:** Compares the temperature distribution across May, June, July, August and September.

July recorded the highest median temperature of 84 °F, while May recorded the lowest median of 66 °F.

## CONCEPT EXPLANATION

**1. Data visualization:** Data visualization represents information graphically to identify patterns, relationships and distributions.

**2. Histogram:** The `hist()` function displays the frequency distribution of a numerical variable. Here, it represents the distribution of temperature readings.

**3. Scatter plot:** The `plot()` function displays the relationship between two numerical variables. Here, it compares ozone concentration with temperature.

**4. Box plot:** The `boxplot()` function summarizes data using the median, quartiles and possible outliers. It is used to compare temperatures across months.

**5. Multiple graphs:** The `par(mfrow = c(1, 3))` parameter arranges three graphs in one row within a single plotting window.

**6. Missing values:** The `complete.cases()` function identifies observations without missing values in the selected variables. It ensures that the scatter plot uses valid ozone-temperature pairs.

**7. Month factor:** The `factor()` function converts month numbers into readable month labels such as May, June and July.

**8. Graphical parameters:** The `par()` function controls the plotting layout, margins, axis-label orientation and text appearance.

**9. PNG export:** The `png()` function saves the three plots together in one image file for documentation and reporting.

**10. Median:** The median represents the middle value of an ordered dataset. The `tapply()` function calculates the median temperature separately for each month.

## RESULT

The three graphs were successfully created using the `airquality` dataset. The histogram and box plots used all 153 available temperature readings, while the scatter plot used 116 complete ozone-temperature pairs.

The monthly median temperatures were 66 °F in May, 78 °F in June, 84 °F in July, 82 °F in August and 76 °F in September. July had the highest median temperature, while May had the lowest.

All three graphs were successfully combined and saved as `plots/exp19_airquality_panels.png`.