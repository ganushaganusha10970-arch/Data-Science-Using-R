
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
