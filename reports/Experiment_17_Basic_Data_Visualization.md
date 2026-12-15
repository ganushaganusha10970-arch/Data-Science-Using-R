# EXPERIMENT 17 – Basic Data Visualization Using R

## AIM

To use base R graphics to show how car weight and fuel mileage are related.

## QUESTION

Using the built-in `mtcars` dataset, create a scatter plot of car weight and mileage. Customize the plot with a title, axis labels, colours, plotting symbols and graphics parameters. Export it as a PNG file.

## ALGORITHM

1. Load the built-in `mtcars` dataset.
2. Store the dataset in a data frame.
3. Select car weight (`wt`) and mileage (`mpg`) for visualization.
4. Define a plotting function using the `plot()` function.
5. Add a title, axis labels, colour and plotting symbols.
6. Use `png()` to save the scatter plot as an image.
7. Display the graph in RStudio.
8. Print the number of cars plotted and confirm that the PNG file exists.

## PROGRAM

**R script:** `experiments/Experiment_17_Basic_Data_Visualization.R`

```r
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# EXPERIMENT 17 - Basic Data Visualization Using R
# Dataset: mtcars
# ============================================================================

cars <- mtcars

# Create plots folder if it does not exist
dir.create("plots", showWarnings = FALSE)

image_file <- "plots/exp17_weight_mileage.png"

# Draw scatter plot
draw_scatter <- function() {

  par(
    mar = c(4.5, 4.6, 2.8, 1),
    las = 1
  )

  plot(
    cars$wt,
    cars$mpg,
    main = "Car Weight and Fuel Mileage",
    xlab = "Weight (1,000 lb)",
    ylab = "Mileage (miles per gallon)",
    pch = 19,
    col = "#15607A",
    cex = 1.15
  )
}

# Save graph as high-resolution PNG
png(
  image_file,
  width = 7,
  height = 4,
  units = "in",
  res = 300
)

draw_scatter()
invisible(dev.off())

# Display graph in RStudio
draw_scatter()

# Final output
cat("Cars plotted:", nrow(cars), "\n")
cat("PNG saved:", file.exists(image_file), "\n")
cat("File:", image_file, "\n")

cat("\nEXPERIMENT 17 COMPLETED SUCCESSFULLY\n")
```

## OUTPUT

```text
Cars plotted: 32
PNG saved: TRUE
File: plots/exp17_weight_mileage.png

EXPERIMENT 17 COMPLETED SUCCESSFULLY
```

## GRAPHICAL OUTPUT

### Figure 17.1 – Car Weight and Fuel Mileage

![Experiment 17 – Car Weight and Fuel Mileage](../plots/exp17_weight_mileage.png)

The scatter plot represents the relationship between car weight and fuel mileage for all 32 cars in the `mtcars` dataset. It shows a negative relationship: heavier cars generally achieve fewer miles per gallon.

## CONCEPT EXPLANATION

**1. Data visualization:** Data visualization represents information through graphical formats, making patterns and relationships easier to understand.

**2. mtcars dataset:** The built-in `mtcars` dataset contains information about 32 automobiles and their characteristics.

**3. Scatter plot:** A scatter plot displays the relationship between two numerical variables using individual points.

**4. plot():** The `plot()` function creates the scatter plot by representing car weight on the X-axis and fuel mileage on the Y-axis.

**5. Plotting symbols:** The `pch` parameter controls the shape of plotting symbols. Here, `pch = 19` produces solid circular points.

**6. Colours and size:** The `col` parameter changes the point colour, while `cex` controls the plotting symbol size.

**7. Graphical parameters:** The `par()` function controls graph appearance, including margins and axis-label orientation.

**8. PNG export:** The `png()` function saves the generated graph as an image file that can be included in reports and presentations.

## RESULT

The scatter plot successfully displayed all 32 cars from the `mtcars` dataset. It showed that heavier cars generally achieved lower fuel mileage. The customized graph was saved successfully as `plots/exp17_weight_mileage.png`.