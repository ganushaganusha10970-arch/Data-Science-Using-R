
# EXPERIMENT 7: LOGISTIC REGRESSION AND MODEL VALIDATION

# Student dataset
Hours <- c(1,2,3,4,5,6,7,8,9,10,2,4,
           5,6,3,7,8,9,1,5,6,4,7,10)

Attend <- c(50,55,60,72,58,65,80,75,85,90,78,62,
            70,82,55,68,88,92,65,60,74,80,60,95)

Pass <- c(0,0,0,0,0,1,1,1,1,1,0,0,
          1,0,0,0,1,1,0,0,1,1,0,1)

d <- data.frame(Hours, Attend, Pass)

# Train-test split
test_rows <- c(2,5,9,12,17,22)
train <- d[-test_rows, ]
test <- d[test_rows, ]

# Logistic regression model
model <- glm(Pass ~ Hours + Attend,
             data = train,
             family = binomial)

cat("MODEL COEFFICIENTS:\n")
print(round(coef(model), 4))

# Odds ratios
cat("\nODDS RATIOS:\n")
print(round(exp(coef(model)), 4))

# Test predictions
prob <- predict(model, test, type = "response")
pred <- ifelse(prob >= 0.5, 1, 0)

cat("\nTEST SET PROBABILITIES AND PREDICTIONS:\n")
print(data.frame(
  Hours = test$Hours,
  Attend = test$Attend,
  Probability = round(prob, 3),
  Predicted = pred,
  Actual = test$Pass
))

# Confusion matrix
cm <- table(
  Actual = factor(test$Pass, levels = 0:1),
  Predicted = factor(pred, levels = 0:1)
)

cat("\nCONFUSION MATRIX:\n")
print(cm)

# Performance metrics
TP <- cm[2,2]
TN <- cm[1,1]
FP <- cm[1,2]
FN <- cm[2,1]

cat("\nAccuracy :", round((TP + TN) / sum(cm), 3), "\n")
cat("Precision:", round(TP / (TP + FP), 3), "\n")
cat("Recall   :", round(TP / (TP + FN), 3), "\n")

# Calculate AUC
auc <- function(y, p) {
  pos <- p[y == 1]
  neg <- p[y == 0]
  mean(outer(pos, neg, ">") +
         0.5 * outer(pos, neg, "=="))
}

cat("AUC (test):", round(auc(test$Pass, prob), 3), "\n")

# Prediction for a new student
new <- data.frame(Hours = 6, Attend = 70)

cat("\nP(Pass) for 6 hours and 70% attendance:\n")
print(round(predict(model, new, type = "response"), 3))

# ROC curve using training data
p_tr <- fitted(model)

thresholds <- sort(
  unique(c(0, p_tr, 1)),
  decreasing = TRUE
)

tpr <- sapply(thresholds, function(t) {
  mean(p_tr[train$Pass == 1] >= t)
})

fpr <- sapply(thresholds, function(t) {
  mean(p_tr[train$Pass == 0] >= t)
})

# Create plots folder
if (!dir.exists("plots")) {
  dir.create("plots")
}

# Save ROC curve
png("plots/exp7_roc.png",
    width = 600, height = 450, res = 110)

plot(fpr, tpr,
     type = "l", lwd = 2, col = "blue",
     xlab = "False Positive Rate",
     ylab = "True Positive Rate",
     main = "ROC Curve (Training Data)")

abline(0, 1, lty = 2)

dev.off()

cat("\nROC graph saved:",
    file.exists("plots/exp7_roc.png"), "\n")

cat("\nEXPERIMENT 7 COMPLETED SUCCESSFULLY.\n")
