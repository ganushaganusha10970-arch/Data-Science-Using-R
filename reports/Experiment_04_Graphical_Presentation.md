# EXPERIMENT 4 – Graphical Presentation and Classification of Data

## AIM:

To classify data into types and class intervals, and present it using suitable graphs in R.

## QUESTION:

The marks of 40 students in a Data Science test, along with their grade and department, are available. Classify the data, build a frequency distribution, and present it graphically using the base R plotting functions.

The program must:

1. Create or simulate the data (Marks, Grade, Department) and classify each variable as qualitative (nominal or ordinal) or quantitative (discrete or continuous).
2. Construct a frequency distribution of Marks using class intervals (cut() and table()) and add relative frequency and cumulative frequency columns.
3. Draw a histogram with the chosen class intervals, and add a frequency polygon or ogive using lines().
4. Draw a bar chart for Department counts and a pie chart for Grade percentages.
5. Draw a boxplot of Marks grouped by Department and a scatter plot of Marks against Attendance.
6. Give every graph a title, axis labels and colours, arrange the plots in one window using par(mfrow = c(2, 3)), and explain which graph suits which type of data.

## ALGORITHM:

**Step 1:** Start.

**Step 2:** Simulate the data for 40 students: Marks, Attendance, Department and Grade (set.seed() is used so that the results can be repeated).

**Step 3:** Classify each variable as qualitative (nominal/ordinal) or quantitative (discrete/continuous).

**Step 4:** Divide Marks into class intervals of width 10 using cut(), count the values in each class using table(), and compute the relative frequency (frequency / total) and the cumulative frequency (cumsum()).

**Step 5:** Open a graphics device and divide it into a 2 × 3 grid using par(mfrow = c(2, 3)).

**Step 6:** Draw the histogram with a frequency polygon, the bar chart of Department, the pie chart of Grade, the boxplot of Marks by Department, the scatter plot of Marks against Attendance and the ogive.

**Step 7:** Add titles, axis labels and colours to every graph and close the device.

**Step 8:** Stop.

## PROGRAM (R):

```r
# Experiment 4: Graphical Presentation and Classification of Data

set.seed(123)
n <- 40

Marks <- round(pmin(pmax(rnorm(n, mean = 62, sd = 15), 20), 100))

Attendance <- round(
  pmin(pmax(Marks + rnorm(n, 10, 8), 40), 100)
)

Department <- sample(
  c("CSE", "IT", "ECE"),
  n,
  replace = TRUE
)

Grade <- cut(
  Marks,
  breaks = c(0, 40, 60, 80, 101),
  labels = c("D", "C", "B", "A"),
  right = FALSE,
  ordered_result = TRUE
)

students <- data.frame(Marks, Attendance, Department, Grade)

# Display data structure
str(students)

# Classification of variables
cat("\nMarks      : Quantitative - discrete\n")
cat("Attendance : Quantitative - continuous (measured as a percentage)\n")
cat("Department : Qualitative - nominal\n")
cat("Grade      : Qualitative - ordinal\n")

# Frequency distribution with class intervals
classes <- cut(
  students$Marks,
  breaks = seq(20, 100, by = 10),
  right = FALSE,
  include.lowest = TRUE
)

freq <- table(classes)

fd <- data