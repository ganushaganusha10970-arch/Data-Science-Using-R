# EXPERIMENT 4 – Graphical Presentation and Classification of Data
**Date:** 07/12/2026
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

fd <- data.frame(
  Class = names(freq),
  Frequency = as.vector(freq)
)

fd$Relative <- round(fd$Frequency / sum(fd$Frequency), 3)
fd$Cumulative <- cumsum(fd$Frequency)

cat("\nFrequency distribution of Marks:\n")
print(fd)

# Graphical presentation: six graphs
png("plots/exp4_plots.png", width = 1400, height = 800, res = 120)

par(mfrow = c(2, 3))

# 1. Histogram with frequency polygon
h <- hist(
  students$Marks,
  breaks = seq(20, 100, by = 10),
  right = FALSE,
  col = "skyblue",
  main = "Histogram of Marks",
  xlab = "Marks",
  ylab = "Frequency"
)

lines(
  c(h$mids[1] - 10, h$mids, tail(h$mids, 1) + 10),
  c(0, h$counts, 0),
  type = "b",
  col = "red"
)

# 2. Bar chart
barplot(
  table(students$Department),
  col = c("tomato", "gold", "seagreen"),
  main = "Students per Department",
  xlab = "Department",
  ylab = "Count"
)

# 3. Pie chart
g <- table(students$Grade)

pie(
  g,
  labels = paste0(
    names(g), " (", round(100 * g / sum(g)), "%)"
  ),
  col = rainbow(length(g)),
  main = "Grade Distribution"
)

# 4. Boxplot
boxplot(
  Marks ~ Department,
  data = students,
  col = c("tomato", "gold", "seagreen"),
  main = "Marks by Department",
  xlab = "Department",
  ylab = "Marks"
)

# 5. Scatter plot
plot(
  students$Attendance,
  students$Marks,
  pch = 19,
  col = "purple",
  main = "Marks vs Attendance",
  xlab = "Attendance (%)",
  ylab = "Marks"
)

abline(
  lm(Marks ~ Attendance, data = students),
  col = "black"
)

# 6. Ogive (cumulative frequency curve)
plot(
  seq(20, 100, by = 10),
  c(0, cumsum(h$counts)),
  type = "b",
  col = "darkgreen",
  lwd = 2,
  main = "Ogive (Cumulative Frequency)",
  xlab = "Upper class limit",
  ylab = "Cumulative frequency"
)

invisible(dev.off())

cat("\nSix graphical plots saved to plots/exp4_plots.png\n")
```

## SAMPLE OUTPUT:

```text
'data.frame': 40 obs. of 4 variables:
 $ Marks      : num 54 59 85 63 64 88 69 43 52 55 ...
 $ Attendance : num 58 67 85 90 84 89 76 49 68 64 ...
 $ Department : chr "ECE" "IT" "IT" "IT" ...
 $ Grade      : Ord.factor w/ 4 levels "D"<"C"<"B"<"A": 2 2 4 3 3 4 3 2 2 2 ...

Marks      : Quantitative - discrete
Attendance : Quantitative - continuous (measured as a percentage)
Department : Qualitative - nominal
Grade      : Qualitative - ordinal

Frequency distribution of Marks:
     Class Frequency Relative Cumulative
1  [20,30)         0    0.000          0
2  [30,40)         2    0.050          2
3  [40,50)         4    0.100          6
4  [50,60)        12    0.300         18
5  [60,70)        10    0.250         28
6  [70,80)         7    0.175         35
7  [80,90)         5    0.125         40
8 [90,100]         0    0.000         40

Six graphical plots saved to plots/exp4_plots.png
```

## GRAPHICAL OUTPUT:

The following six graphs were generated using R base graphics and arranged in a single window using a 2 × 3 layout.

![Experiment 4 – Graphical Presentation of Student Marks](../plots/exp4_plots.png)

**Description of the graphs:**

1. **Histogram with Frequency Polygon:** Displays the distribution and frequency pattern of student marks.
2. **Bar Chart:** Compares the number of students in CSE, IT and ECE departments.
3. **Pie Chart:** Displays the percentage distribution of student grades.
4. **Boxplot:** Compares the spread and distribution of marks across departments.
5. **Scatter Plot:** Shows the relationship between student attendance and marks, with a fitted regression line.
6. **Ogive:** Displays the cumulative frequency of marks across class intervals.

## CONCEPT EXPLANATION:

Data can be classified as qualitative (categorical) or quantitative (numerical). Qualitative data is nominal when there is no order (Department) and ordinal when there is an order (Grade D < C < B < A). Quantitative data is discrete when it takes counted values (Marks as whole numbers) and continuous when it can take any value in a range (Attendance percentage, height, weight).

A frequency distribution groups numerical data into class intervals and counts the observations in each class. The relative frequency is the share of each class in the total, and the cumulative frequency is the running total. Here the intervals are left-closed, so [50,60) includes 50 but not 60.

The graph must suit the data type: a histogram for the distribution of continuous or grouped numeric data, a frequency polygon to compare shapes, an ogive to read medians and percentiles from the cumulative frequency, a bar chart for counts of categories, a pie chart for parts of a whole (use only for a few categories), a boxplot to compare spread and outliers across groups, and a scatter plot to see the relationship between two numeric variables.

par(mfrow = c(2, 3)) arranges six plots in 2 rows and 3 columns in a single window so that they can be compared easily.

## RESULT:

The variables were classified (Marks: discrete, Attendance: continuous, Department: nominal, Grade: ordinal) and the Marks of 40 students were grouped into a frequency distribution in which the modal class is 50–60 with 12 students. The histogram, frequency polygon, bar chart, pie chart, boxplot, scatter plot and ogive were drawn in one window, and the scatter plot shows a strong positive relationship between attendance and marks.