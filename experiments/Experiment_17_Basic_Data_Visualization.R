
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
