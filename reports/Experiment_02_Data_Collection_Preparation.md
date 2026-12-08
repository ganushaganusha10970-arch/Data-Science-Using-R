# EXPERIMENT 2 – Data Collection and Preparation
**Date:** 07/12/2026
## AIM:

To collect data from different sources in R and prepare it for analysis by handling missing and duplicate values.

## QUESTION:

A retail store has gathered customer feedback through a paper survey and an online form. The records were typed into a CSV file, but some entries are missing, duplicated, or stored with the wrong data type. Write an R program to collect and prepare this data.

The program must:

1. Create a data frame of at least 12 survey responses (Customer_ID, Age, Gender, Purchase_Amount, Rating) that contains some NA values and at least one duplicate row.
2. Save the data to a CSV file using write.csv() and read it back using read.csv(); confirm the import with head() and str().
3. Count the missing values in each column using is.na() and colSums().
4. Treat the missing values in two different ways: remove them with na.omit(), and replace them with the column mean or median. Compare the number of rows before and after.
5. Detect and remove duplicate records using duplicated() or unique().
6. Convert Gender to a factor and Rating to an ordered factor, then save the cleaned data to a new CSV file.
7. Explain why data quality matters and how the choice of data collection method (survey, sensors, web, databases) can introduce bias.

## ALGORITHM:

**Step 1:** Start.

**Step 2:** Create a data frame of survey responses that contains missing values (NA) and one duplicate row.

**Step 3:** Save the data to a CSV file with write.csv() and read it back with read.csv().

**Step 4:** Count the missing values in every column using colSums(is.na()).

**Step 5:** Method 1: remove the incomplete rows using na.omit() and compare the number of rows before and after.

**Step 6:** Method 2: fill the missing values: mean for Age, median for Purchase_Amount and Rating, and the most frequent value for Gender.

**Step 7:** Find the duplicate rows using duplicated() and remove them.

**Step 8:** Convert Gender to a factor and Rating to an ordered factor.

**Step 9:** Write the cleaned data to a new CSV file and display its summary.

**Step 10:** Stop.

## PROGRAM (R):

```r
# Experiment 2: Data Collection and Preparation

survey <- data.frame(
  Customer_ID     = c(1,2,3,4,5,6,7,8,9,10,11,12,5),
  Age             = c(25,34,NA,45,29,52,38,NA,41,23,31,47,29),
  Gender          = c("M","F","F","M","F","M",NA,"F","M","F","M","F","F"),
  Purchase_Amount = c(1200,850,NA,2300,640,1800,950,1500,NA,430,1100,2000,640),
  Rating          = c(4,5,3,4,2,5,4,3,4,NA,5,4,2)
)

cat("Raw survey data:\n")
print(survey)

# Save and read back
write.csv(survey, "data/survey_raw.csv", row.names = FALSE)
raw <- read.csv("data/survey_raw.csv")

cat("\nData imported from CSV:\n")
print(head(raw))
str(raw)

# Missing values
cat("\nMissing values per column:\n")
print(colSums(is.na(raw)))

# Method 1: Remove rows with NA
dropped <- na.omit(raw)

cat(
  "\nRows before:", nrow(raw),
  "| after na.omit():", nrow(dropped), "\n"
)

# Method 2: Impute missing values
imputed <- raw

imputed$Age[is.na(imputed$Age)] <-
  round(mean(imputed$Age, na.rm = TRUE))

imputed$Purchase_Amount[is.na(imputed$Purchase_Amount)] <-
  median(imputed$Purchase_Amount, na.rm = TRUE)

imputed$Rating[is.na(imputed$Rating)] <-
  median(imputed$Rating, na.rm = TRUE)

imputed$Gender[is.na(imputed$Gender)] <-
  names(which.max(table(imputed$Gender)))

cat("Missing values after imputation:", sum(is.na(imputed)), "\n")

# Duplicate detection and removal
cat("\nDuplicate rows found:", sum(duplicated(imputed)), "\n")

clean <- imputed[!duplicated(imputed), ]

cat("Rows after removing duplicates:", nrow(clean), "\n")

# Correct data types
clean$Gender <- factor(clean$Gender, levels = c("F","M"))

clean$Rating <- factor(
  clean$Rating,
  levels = 1:5,
  ordered = TRUE
)

str(clean)

# Save cleaned data
write.csv(clean, "data/survey_clean.csv", row.names = FALSE)

cat("\nCleaned data saved to data/survey_clean.csv\n")
print(summary(clean))
```

## SAMPLE OUTPUT:

```text
Raw survey data:
   Customer_ID Age Gender Purchase_Amount Rating
1            1  25      M            1200      4
2            2  34      F             850      5
3            3  NA      F              NA      3
4            4  45      M            2300      4
5            5  29      F             640      2
6            6  52      M            1800      5
7            7  38   <NA>             950      4
8            8  NA      F            1500      3
9            9  41      M              NA      4
10          10  23      F             430     NA
11          11  31      M            1100      5
12          12  47      F            2000      4
13           5  29      F             640      2

Missing values per column:
Customer_ID  Age  Gender  Purchase_Amount  Rating
          0    2       1                2       1

Rows before: 13 | after na.omit(): 8
Missing values after imputation: 0

Duplicate rows found: 1
Rows after removing duplicates: 12

Cleaned data saved to data/survey_clean.csv

'data.frame': 12 obs. of 5 variables:
 $ Customer_ID     : int 1 2 3 4 5 6 7 8 9 10 ...
 $ Age             : num 25 34 36 45 29 52 38 36 41 23 ...
 $ Gender          : Factor w/ 2 levels "F","M"
 $ Purchase_Amount : int 1200 850 1100 2300 640 1800 950 1500 1100 430 ...
 $ Rating          : Ord.factor w/ 5 levels "1"<"2"<"3"<"4"<.. 

Summary:
  Customer_ID         Age        Gender Purchase_Amount Rating
 Min.   : 1.00   Min.   :23.00   F:7    Min.   : 430    1:0
 1st Qu.: 3.75   1st Qu.:30.50   M:5    1st Qu.: 925    2:1
 Median : 6.50   Median :36.00          Median :1100    3:2
 Mean   : 6.50   Mean   :36.42          Mean   :1248    4:6
 3rd Qu.: 9.25   3rd Qu.:42.00          3rd Qu.:1575    5:3
 Max.   :12.00   Max.   :52.00          Max.   :2300
```

## CONCEPT EXPLANATION:

Data collection is the process of gathering data from sources such as surveys, sensors, web pages, databases and files. Raw data is rarely ready for analysis: it usually has missing values, duplicates and wrong data types, so it must be cleaned before it is used. Poor quality data leads to poor conclusions ("garbage in, garbage out").

Missing values (NA) can be handled by deletion or by imputation. na.omit() removes every row that has an NA; it is simple but loses data (here 5 of 13 rows). Imputation fills the gaps with the mean or median for numeric columns and with the mode for categories. The median is preferred when the data has outliers because it is not pulled by extreme values.

Duplicate records, for example the same form submitted twice, inflate counts and bias the results. duplicated() marks repeated rows, and they are removed with !duplicated().

A factor stores a categorical variable with fixed levels, and an ordered factor also keeps the order of the levels (1 < 2 < 3 < 4 < 5), which is correct for ratings. The collection method also introduces bias: a paper survey may miss online customers and an online form may miss people without internet access, which is called sampling bias.

## RESULT:

The raw survey data of 13 records was imported from CSV and cleaned. The missing values were counted (Age 2, Gender 1, Purchase_Amount 2, Rating 1). na.omit() reduced the data from 13 to 8 rows, while imputation kept all rows with 0 missing values. 1 duplicate record was removed, leaving 12 clean records with Gender as a factor and Rating as an ordered factor, saved to survey_clean.csv.