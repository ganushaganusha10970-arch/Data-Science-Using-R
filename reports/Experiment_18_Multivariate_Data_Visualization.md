# EXPERIMENT 18 – Multivariate Data Visualization Using Matrix Plots

## AIM

To compare four flower measurements at once and use colour and symbols to distinguish three iris species.

## QUESTION

Using the built-in `iris` dataset, visualize the relationships among sepal length, sepal width, petal length and petal width. Use `pairs()` to generate a scatterplot matrix, calculate the correlations between the four measurements and use colours to distinguish the species.

## ALGORITHM

1. Load the built-in `iris` dataset.
2. Extract the four numerical measurement columns.
3. Assign colours and plotting symbols to the three flower species.
4. Convert species names into numeric group values.
5. Use the `pairs()` function to create a scatterplot matrix.
6. Add a common title and legend to identify the species.
7. Calculate Pearson correlations using `cor()`.
8. Save the scatterplot matrix as a high-resolution PNG image.
9. Display the correlation matrix and execution details.

## PROGRAM

**R script:** `experiments/Experiment_18_Multivariate_Data_Visualization.R`

```r
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# EXPERIMENT 18 - Multivariate Data Visualization Using Matrix Plots
# Dataset: iris
# ============================================================================

# Load the built-in iris dataset
measurements <- iris[, 1:4]

names(measurements) <- c(
  "Sepal length",
  "Sepal width",
  "Petal length",
  "Petal width"
)

species <- iris$Species

# Colours and plotting symbols for three species
colours <- c("#0072B2", "#D55E00", "#00805C")
symbols <- c(16, 17, 15)
group <- as.integer(species)

# Create plots folder
dir.create("plots", showWarnings = FALSE)

# Draw scatterplot matrix
draw_matrix <- function() {

  pairs(
    measurements,
    col = colours[group],
    pch = symbols[group],
    cex = 0.65,
    oma = c(6, 3, 6, 3)
  )

  # Add title and legend
  par(
    fig = c(0, 1, 0, 1),
    oma = rep(0, 4),
    mar = rep(0, 4),
    new = TRUE
  )

  plot(
    0:1,
    0:1,
    type = "n",
    axes = FALSE,
    ann = FALSE,
    xaxs = "i",
    yaxs = "i"
  )

  text(
    0.5, 0.955,
    "Measurements by Iris Species",
    font = 2,
    cex = 1.3
  )

  legend(
    0.5, 0.05,
    legend = levels(species),
    col = colours,
    pch = symbols,
    horiz = TRUE,
    bty = "n",
    xjust = 0.5,
    yjust = 0.5
  )
}

# Save high-resolution graph
image_file <- "plots/exp18_iris_matrix.png"

png(
  image_file,
  width = 7,
  height = 6,
  units = "in",
  res = 300
)

draw_matrix()
invisible(dev.off())

# Display graph in RStudio
draw_matrix()

# Calculate Pearson correlations
cat("Pearson correlations (all 150 flowers)\n")

print(
  round(
    cor(measurements),
    3
  )
)

# Final output
cat("\nFlowers analysed:", nrow(iris), "\n")
cat("Species:", length(unique(species)), "\n")
cat("PNG saved:", file.exists(image_file), "\n")
cat("File:", image_file, "\n")

cat("\nEXPERIMENT 18 COMPLETED SUCCESSFULLY\n")
```

## OUTPUT

### Pearson Correlation Matrix

```text
Pearson correlations (all 150 flowers)

              Sepal length  Sepal width  Petal length  Petal width
Sepal length        1.000       -0.118         0.872        0.818
Sepal width        -0.118        1.000        -0.428       -0.366
Petal length        0.872       -0.428         1.000        0.963
Petal width         0.818       -0.366         0.963        1.000
```

**Key observations:**

- Petal length and petal width have the strongest positive correlation (0.963).
- Sepal length and petal length have a positive correlation (0.872).
- Sepal width and petal length have a negative correlation (-0.428).

### Execution Details

```text
Flowers analysed: 150
Species: 3
PNG saved: TRUE
File: plots/exp18_iris_matrix.png

EXPERIMENT 18 COMPLETED SUCCESSFULLY
```

## GRAPHICAL OUTPUT

### Figure 18.1 – Iris Measurements by Species

![Experiment 18 – Iris scatterplot matrix](../plots/exp18_iris_matrix.png)

The scatterplot matrix compares sepal length, sepal width, petal length and petal width across the three iris species: setosa, versicolor and virginica. Each species is represented using a different colour and plotting symbol.

Setosa forms a distinct group in the petal measurements, while versicolor and virginica show some overlap.

## RESULT

The scatterplot matrix successfully visualized the relationships among four measurements for all 150 iris flowers. Petal length and petal width showed the strongest positive correlation (r = 0.963). Setosa formed a distinct group in the petal plots, while versicolor and virginica overlapped.

Thus, multivariate data visualization and Pearson correlation analysis were successfully performed using R.