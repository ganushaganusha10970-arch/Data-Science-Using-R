# EXPERIMENT 7 – LOGISTIC REGRESSION AND MODEL VALIDATION

## AIM
To build a logistic regression model in R to predict Pass/Fail outcomes and evaluate it using a confusion matrix, accuracy, precision, recall and AUC.

## QUESTION
A college wants to predict whether a student passes based on study hours and attendance. Build a logistic regression model and validate its performance using test data.

## ALGORITHM
1. Create a dataset containing 24 students.
2. Divide the data into training and testing sets.
3. Fit a logistic regression model using `glm()` with binomial family.
4. Calculate coefficients and odds ratios.
5. Predict test probabilities and classify students using a 0.5 threshold.
6. Generate a confusion matrix and calculate accuracy, precision and recall.
7. Calculate AUC and predict the result for a new student.
8. Draw and save the ROC curve.

## PROGRAM DESCRIPTION
The program uses logistic regression to classify students into Pass and Fail categories based on study hours and attendance.

The `glm()` function builds the model, while `predict()` calculates probabilities. A confusion matrix and evaluation metrics measure the model's performance. Finally, an ROC curve is generated to visualize classification performance.

## OUTPUT

**1. Model Coefficients**

| Variable | Coefficient |
|---|---:|
| Intercept | -10.8791 |
| Hours | 0.7343 |
| Attendance | 0.0898 |

**2. Odds Ratios**

| Variable | Odds Ratio |
|---|---:|
| Hours | 2.0841 |
| Attendance | 1.0940 |

**3. Confusion Matrix**

| Actual / Predicted | Fail (0) | Pass (1) |
|---|---:|---:|
| Fail (0) | 3 | 0 |
| Pass (1) | 1 | 2 |

**4. Model Evaluation**

| Metric | Value |
|---|---:|
| Accuracy | 0.833 |
| Precision | 1.000 |
| Recall | 0.667 |
| Test AUC | 1.000 |

**5. New Student Prediction**

For a student studying 6 hours with 70% attendance, the predicted probability of passing is **0.454**.

## GRAPH

The ROC curve is generated using the training data.

![ROC Curve](../plots/exp7_roc.png)

**Figure 7.1:** ROC curve of the logistic regression model.

## CONCEPT EXPLANATION
Logistic regression is a classification technique used to predict outcomes with two possible classes. It converts a linear combination of input variables into a probability between 0 and 1.

The confusion matrix measures correct and incorrect classifications. Accuracy measures overall correctness, precision measures the reliability of positive predictions, and recall measures how many actual positive cases are identified. AUC evaluates how well the model separates the two classes.

## RESULT
The logistic regression model successfully predicted student Pass/Fail outcomes. It achieved an accuracy of **0.833**, precision of **1.000**, recall of **0.667** and test AUC of **1.000**. The predicted probability for a student with 6 study hours and 70% attendance was **0.454**.