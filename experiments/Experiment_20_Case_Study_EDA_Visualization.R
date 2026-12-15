
# EXPERIMENT 20: CASE STUDY - EDA AND VISUALIZATION

# Select required variables from the built-in dataset
data <- airquality[, c("Temp", "Ozone", "Solar.R")]

# Count missing values
cat("Missing values by variable\n")
print(colSums(is.na(data)))

# Remove rows containing missing values
eda <- data[complete.cases(data), ]

cat("\nRows used:", nrow(eda), "of", nrow(data), "\n\n")

# Descriptive statistics
cat("Descriptive statistics\n")
print(summary(eda))

# Calculate mean values
cat("\nMeans (rounded to 2 decimals)\n")
print(round(sapply(eda, mean), 2))

# Pearson correlation
cat("\nPearson correlations\n")
print(round(cor(eda), 3))

# Create plots folder if it does not exist
if (!dir.exists("plots")) {
  dir.create("plots")
}

# Save all three graphs in one PNG file
png("plots/exp20_airquality_eda.png",
    width = 10, height = 3.7,
    units = "in", res = 300, pointsize = 15)

par(mfrow = c(1, 3),
    mar = c(4.3, 4.35, 2.7, 0.7),
    mgp = c(2.5, 0.75, 0),
    las = 1, cex.main = 1)

# Graph 1: Ozone vs Temperature
plot(eda$Temp, eda$Ozone,
     main = "Ozone vs Temperature",
     xlab = "Temperature (F)",
     ylab = "Ozone (ppb)",
     pch = 19, col = "#15607A")

# Graph 2: Ozone vs Solar Radiation
plot(eda$Solar.R, eda$Ozone,
     main = "Ozone vs Solar Radiation",
     xlab = "Solar radiation (langley)",
     ylab = "Ozone (ppb)",
     pch = 19, col = "#15607A")

# Graph 3: Ozone Distribution
hist(eda$Ozone,
     main = "Ozone Distribution",
     xlab = "Ozone (ppb)",
     col = "#80B6C8",
     border = "white")

invisible(dev.off())

# Confirm output
cat("\nGraph saved:",
    file.exists("plots/exp20_airquality_eda.png"), "\n")
cat("Experiment 20 completed successfully.\n")
