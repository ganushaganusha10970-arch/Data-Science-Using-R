# EXPERIMENT 1 – Introduction, Applications and Process of Data Science
**Date:** 07/12/2026
## AIM:

To understand the data science process and its real-world applications by analysing student performance data in R.

## QUESTION:

A college wants to use data science to understand how attendance affects the academic performance of its students. Using R, build a small end-to-end workflow that follows the stages of the data science process: problem definition, data collection, data cleaning, exploration, and interpretation of results.

The program must:

1. Create vectors for at least 10 students (Roll_No, Name, Department, Attendance %, Marks) and combine them into a data frame.
2. Inspect the data using str(), head(), dim(), names() and summary().
3. Add a derived column "Result" (Pass/Fail, with 40 as the pass mark) using ifelse(), and a column "Attendance_Level" (Low/High).
4. Print one line for each stage of the data science process, stating what the program did at that stage.
5. Display the number of passed and failed students using table(), and find the average marks of each department using aggregate() or tapply().
6. List three applications of data science (for example healthcare, retail, finance) and explain how the above workflow could be extended to one of them.

## ALGORITHM:

**Step 1:** Start.

**Step 2:** Define the problem: find out whether attendance affects marks.

**Step 3:** Collect the data: create the vectors Roll_No, Name, Department, Attendance and Marks for 10 students and combine them using data.frame().

**Step 4:** Inspect the data using str(), head(), dim(), names() and summary().

**Step 5:** Prepare the data: create the column Result using ifelse() (Marks >= 40 gives "Pass", otherwise "Fail") and the column Attendance_Level (Attendance >= 75 gives "High", otherwise "Low").

**Step 6:** Explore the data: count passes and fails with table(), find the department-wise average marks with aggregate(), the average marks per attendance level with tapply(), and the correlation between Attendance and Marks with cor().

**Step 7:** Interpret the results and print one line for each stage of the process.

**Step 8:** Stop.

## PROGRAM (R):

```r
# Experiment 1: Introduction, Applications and Process of Data Science

# Stage 1: Problem definition
cat("Stage 1 - Problem definition: Does attendance affect student marks?\n")

# Stage 2: Data collection (data typed in as vectors)
Roll_No    <- 101:110

Name <- c(
  "Asha", "Bala", "Charan", "Divya", "Eswar",
  "Farah", "Gopal", "Hema", "Imran", "Janani"
)

Department <- c(
  "CSE", "IT", "CSE", "ECE", "IT",
  "CSE", "ECE", "IT", "ECE", "CSE"
)

Attendance <- c(92, 78, 85, 60, 95, 70, 55, 88, 65, 98)
Marks      <- c(81, 55, 68, 32, 90, 47, 28, 74, 39, 93)

students <- data.frame(Roll_No, Name, Department, Attendance, Marks)

cat(
  "Stage 2 - Data collection: data frame with",
  nrow(students), "students created\n\n"
)

# Inspect the data
str(students)
head(students, 3)
dim(students)
names(students)
summary(students)

# Stage 3: Data cleaning / preparation (derived columns)
students$Result <- ifelse(
  students$Marks >= 40, "Pass", "Fail"
)

students$Attendance_Level <- ifelse(
  students$Attendance >= 75, "High", "Low"
)

cat("\nStage 3 - Data cleaning: added Result and Attendance_Level columns\n")
print(students)

# Stage 4: Exploration
cat("\nStage 4 - Exploration: summary tables\n")

print(table(students$Result))

print(
  aggregate(
    Marks ~ Department,
    data = students,
    FUN = mean
  )
)

print(tapply(students$Marks, students$Attendance_Level, mean))

cat(
  "Correlation (Attendance, Marks):",
  round(cor(students$Attendance, students$Marks), 3),
  "\n"
)

# Stage 5: Interpretation
cat(
  "\nStage 5 - Interpretation: students with High attendance score higher on average\n"
)
```

## SAMPLE OUTPUT:

```text
Stage 1 - Problem definition: Does attendance affect student marks?
Stage 2 - Data collection: data frame with 10 students created

'data.frame': 10 obs. of 5 variables:
 $ Roll_No   : int 101 102 103 104 105 106 107 108 109 110
 $ Name      : chr "Asha" "Bala" "Charan" "Divya" ...
 $ Department: chr "CSE" "IT" "CSE" "ECE" ...
 $ Attendance: num 92 78 85 60 95 70 55 88 65 98
 $ Marks     : num 81 55 68 32 90 47 28 74 39 93

  Roll_No   Name Department Attendance Marks
1     101   Asha        CSE         92    81
2     102   Bala         IT         78    55
3     103 Charan        CSE         85    68

[1] 10 5

[1] "Roll_No" "Name" "Department" "Attendance" "Marks"

      Roll_No           Name            Department          Attendance
 Min.   :101.0   Length:10          Length:10          Min.   :55.00
 1st Qu.:103.2  Class :character   Class :character   1st Qu.:66.25
 Median :105.5  Mode :character    Mode :character    Median :81.50
 Mean   :105.5                                        Mean   :78.60
 3rd Qu.:107.8                                        3rd Qu.:91.00
 Max.   :110.0                                        Max.   :98.00

       Marks
 Min.   :28.00
 1st Qu.:41.00
 Median :61.50
 Mean   :60.70
 3rd Qu.:79.25
 Max.   :93.00

Stage 3 - Data cleaning: added Result and Attendance_Level columns

   Roll_No   Name Department Attendance Marks Result Attendance_Level
1      101   Asha        CSE         92    81   Pass             High
2      102   Bala         IT         78    55   Pass             High
3      103 Charan        CSE         85    68   Pass             High
4      104  Divya        ECE         60    32   Fail              Low
5      105  Eswar         IT         95    90   Pass             High
6      106  Farah        CSE         70    47   Pass              Low
7      107  Gopal        ECE         55    28   Fail              Low
8      108   Hema         IT         88    74   Pass             High
9      109  Imran        ECE         65    39   Fail              Low
10     110 Janani        CSE         98    93   Pass             High

Stage 4 - Exploration: summary tables

Fail Pass
   3    7

  Department Marks
1        CSE 72.25
2        ECE 33.00
3         IT 73.00

    High      Low
76.83333 36.50000

Correlation (Attendance, Marks): 0.993

Stage 5 - Interpretation: students with High attendance score higher on average
```

## CONCEPT EXPLANATION:

Data science is the practice of extracting useful knowledge from data using statistics, programming and domain knowledge. It is applied in:

1. **Healthcare:** Disease prediction and patient risk analysis.
2. **Retail:** Product recommendations and demand forecasting.
3. **Finance:** Fraud detection and credit scoring.

The data science process is a cycle of stages:

1. Problem definition.
2. Data collection.
3. Data cleaning and preparation.
4. Exploratory analysis.
5. Modelling.
6. Interpretation and communication of results.

This experiment follows every stage except formal modelling, which is replaced by a correlation check.

R is a language built for statistics. A data frame is its main structure for tabular data: each column is a variable (a vector) and each row is an observation. ifelse() creates a new column from a condition, table() counts categories, aggregate() and tapply() calculate a statistic for each group, and cor() measures the strength of the linear relationship between two variables on a scale from -1 to +1.

The same workflow can be extended to healthcare: replace students with patients, attendance with lifestyle variables, and marks with a health indicator, and then use the findings to flag high-risk patients.

## RESULT:

The data science process was carried out in R on the data of 10 students. 7 students passed and 3 failed. The average marks were 72.25 (CSE), 33.00 (ECE) and 73.00 (IT). Students with high attendance scored 76.83 on average against 36.50 for low attendance, and the correlation between attendance and marks was 0.993, which shows that higher attendance goes with higher marks in this sample.
