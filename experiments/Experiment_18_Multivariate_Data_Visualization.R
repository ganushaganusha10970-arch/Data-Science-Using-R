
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
