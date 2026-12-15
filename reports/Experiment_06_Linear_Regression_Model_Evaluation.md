# EXPERIMENT 6 – LINEAR REGRESSION AND CHOOSING AND EVALUATING MODELS

## AIM
To build simple and multiple linear regression models in R, evaluate their performance using test data and select the better model using R-squared, RMSE and AIC.

## QUESTION
A teacher wants to predict student marks using hours studied and attendance. Build two regression models, evaluate them on unseen data and select the better model.

## ALGORITHM
1. Create a dataset containing 15 students.
2. Divide the dataset into training and testing sets.
3. Build a simple linear regression model using Hours.
4. Build a multiple linear regression model using Hours and Attendance.
5. Calculate R-squared, adjusted R-squared, RMSE and AIC.
6. Predict marks for a new student.
7. Generate a regression line and residual plot.

## PROGRAM DESCRIPTION
The program uses the `lm()` function to build two linear regression models. The first model predicts marks using study hours, while the second model uses both study hours and attendance.

The models are compared using statistical evaluation measures. Finally, predictions are generated and two graphs are created to analyse model performance.

## OUTPUT

**1. Model 1 – Simple Linear Regression**

Equation:

Marks = 25.4870 + 5.2925 × Hours

**2. Model 2 – Multiple Linear Regression**

Equation:

Marks = -2.0063 + 3.8050 × Hours + 0.4860 × Attendance

**3. Model Evaluation**

| Evaluation Metric | Model 1 | Model 2 |
|---|---:|---:|
| R-squared | 0.9634 | 0.9978 |
| Adjusted R-squared | 0.9598 | 0.9973 |
| Training RMSE | 3.202 | 0.783 |
| Test RMSE | 2.127 | 1.001 |
| AIC | 67.98 | 36.20 |

**4. New Student Prediction**

For a student who studies 9 hours and has 80% attendance:

Predicted marks using Model 2 = **71.12**

**5. Test Set Actual vs Predicted – Model 1**

| Actual Marks | Predicted Marks |
|---:|---:|
| 48 | 46.66 |
| 72 | 73.12 |
| 54 | 57.24 |

## GRAPHS

The program generates two graphs:

1. Regression Line – Model 1
2. Residual Plot

![Regression line and residual plot](../plots/exp6_plots.png)

**Figure 6.1:** Regression line and residual plot of Model 1.

## CONCEPT EXPLANATION
Linear regression is a statistical method used to predict numerical values based on one or more independent variables. Simple linear regression uses one predictor, whereas multiple linear regression uses two or more predictors.

R-squared measures how much variation in marks is explained by the model. RMSE measures prediction error, and AIC helps compare model fit while considering complexity. A lower RMSE and AIC generally indicate a better model.

## RESULT
Both simple and multiple linear regression models were successfully developed and evaluated. Model 2 was selected because it achieved a higher adjusted R-squared of 0.9973, lower test RMSE of 1.001 and lower AIC of 36.20. It predicted **71.12 marks** for a student with 9 study hours and 80% attendance.