
# EXPERIMENT 6: LINEAR REGRESSION AND MODEL EVALUATION

# Student dataset
Hours <- c(2,3,4,5,6,7,8,9,10,11,12,4,6,8,10)

Attendance <- c(60,65,70,62,75,80,78,85,88,90,95,85,68,72,92)

Marks <- c(35,41,48,47,56,63,66,72,78,83,90,55,54,65,82)

d <- data.frame(Hours, Attendance, Marks)

# Train-test split
test_rows <- c(3,8,13)
train <- d[-test_rows, ]
test <- d[test_rows, ]

# Model 1: Simple Linear Regression
m1 <- lm(Marks ~ Hours, data = train)

# Model 2: Multiple Linear Regression
m2 <- lm(Marks ~ Hours + Attendance, data = train)

cat("MODEL 1: MARKS ~ HOURS\n")
print(round(coef(m1), 4))

cat("\nMODEL 2: MARKS ~ HOURS + ATTENDANCE\n")
print(round(coef(m2), 4))

# RMSE function
rmse <- function(a, p) {
  sqrt(mean((a - p)^2))
}

# Model comparison
cat("\nR-SQUARED\n")
cat("M1:", round(summary(m1)$r.squared, 4),
    " M2:", round(summary(m2)$r.squared, 4), "\n")

cat("\nADJUSTED R-SQUARED\n")
cat("M1:", round(summary(m1)$adj.r.squared, 4),
    " M2:", round(summary(m2)$adj.r.squared, 4), "\n")

cat("\nTRAIN RMSE\n")
cat("M1:", round(rmse(train$Marks, fitted(m1)), 3),
    " M2:", round(rmse(train$Marks, fitted(m2)), 3), "\n")

cat("\nTEST RMSE\n")
cat("M1:", round(rmse(test$Marks, predict(m1, test)), 3),
    " M2:", round(rmse(test$Marks, predict(m2, test)), 3), "\n")

cat("\nAIC\n")
cat("M1:", round(AIC(m1), 2),
    " M2:", round(AIC(m2), 2), "\n")

# Prediction for a new student
new_student <- data.frame(Hours = 9, Attendance = 80)

cat("\nPREDICTION FOR NEW STUDENT:\n")
print(round(predict(m2, new_student), 2))

# Actual vs predicted values
cat("\nTEST SET: ACTUAL VS PREDICTED\n")
print(data.frame(
  Actual = test$Marks,
  Predicted = round(predict(m1, test), 2)
))

# Create plots folder
if (!dir.exists("plots")) {
  dir.create("plots")
}

# Save regression and residual plots
png("plots/exp6_plots.png",
    width = 1000, height = 450, res = 110)

par(mfrow = c(1, 2))

# Regression line
plot(train$Hours, train$Marks,
     pch = 19, col = "blue",
     xlab = "Hours studied",
     ylab = "Marks",
     main = "Regression Line (Model 1)")

abline(m1, col = "red", lwd = 2)

# Residual plot
plot(fitted(m1), resid(m1),
     pch = 19, col = "darkgreen",
     xlab = "Fitted values",
     ylab = "Residuals",
     main = "Residual Plot")

abline(h = 0, lty = 2)

dev.off()

cat("\nGraph saved:",
    file.exists("plots/exp6_plots.png"), "\n")

cat("\nEXPERIMENT 6 COMPLETED SUCCESSFULLY.\n")
