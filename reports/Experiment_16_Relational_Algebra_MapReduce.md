# EXPERIMENT 16 – Relational Algebra Operations using MapReduce

## AIM

To implement selection, projection, union, intersection and difference on large tables with MapReduce.

## QUESTION

The `babynames` data records every name given to at least five US babies of each sex per year from 1880 to 2017 (1.9 million rows). Treat the 1990 and 2015 records as two relations `(name, sex, count)`. Find the names given more than 5,000 times in 1990, a duplicate-free list of names regardless of sex, and the names used in both years, in either year, and in 1990 but not in 2015.

The program must:

1. Selection: write a map-only job that keeps the 1990 rows with a count above 5,000.
2. Projection: map each row to its name and remove duplicates in the reducer, since many names are used for both sexes.
3. Union and intersection: tag each record with its year, and combine or match records by name in the reducer.
4. Difference: output the names whose reducer input carries only the 1990 tag.
5. Show the intermediate key-value pairs for each operation, and check every result with base R (`subset`, `unique`, `union`, `intersect`, `setdiff`).

## ALGORITHM

1. Load the `babynames` package and convert the dataset into a data frame.
2. Extract the records for 1990 as relation R and the records for 2015 as relation S.
3. Create a MapReduce engine that performs mapping, shuffle-sort and reduction.
4. Implement selection by filtering records where the number of babies is greater than 5,000.
5. Verify selection using the base R `subset()` function.
6. Implement projection by mapping each record to its name and removing duplicates in the reducer.
7. Verify projection using `unique()`.
8. Implement a tagged mapper that identifies whether a name belongs to relation R or relation S.
9. Calculate the union by emitting every distinct name appearing in either year.
10. Calculate the intersection by emitting names containing both R and S tags.
11. Calculate the difference by emitting names containing only the R tag.
12. Verify union, intersection and difference using `union()`, `intersect()` and `setdiff()`.
13. Identify popular names in 1990 that disappeared by 2015.
14. Construct a summary table comparing MapReduce results with base R results.
15. Generate a bar graph showing names unique to 1990, shared names and names unique to 2015.

## PROGRAM

**R script:** `experiments/Experiment_16_Relational_Algebra_MapReduce.R`

```r
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 16 - Relational Algebra Operations using MapReduce
# Data: babynames, relations for 1990 and 2015
# ============================================================================

suppressPackageStartupMessages({
  library(babynames)
})

cat("EXPERIMENT 16 - Relational Algebra Operations using MapReduce\n")
cat("=============================================================\n\n")

dir.create("plots", showWarnings = FALSE)

# Load the baby names dataset
bn <- as.data.frame(babynames)

cat(
  "babynames:",
  format(nrow(bn), big.mark = ","),
  "rows,",
  min(bn$year),
  "-",
  max(bn$year),
  "\n"
)

# Create relations for 1990 and 2015
R90 <- bn[
  bn$year == 1990,
  c("name", "sex", "n")
]

S15 <- bn[
  bn$year == 2015,
  c("name", "sex", "n")
]

cat(
  "Relation R (1990):",
  nrow(R90),
  "tuples | Relation S (2015):",
  nrow(S15),
  "tuples\n"
)

cat("\nFirst three records of R:\n")
print(head(R90, 3), row.names = FALSE)


# ============================================================================
# MAPREDUCE ENGINE
# Map -> Shuffle-Sort -> Reduce
# ============================================================================

run_mapreduce <- function(input, mapper, reducer = NULL, show = TRUE) {

  pairs <- mapper(input)

  if (show) {

    cat(
      "\nMap output (first 4 of",
      nrow(pairs),
      "pairs):\n"
    )

    print(
      head(pairs, 4),
      row.names = FALSE
    )
  }

  # Map-only job
  if (is.null(reducer)) {
    return(pairs)
  }

  # Shuffle-sort
  pairs <- pairs[
    order(pairs$key, method = "radix"),
  ]

  groups <- split(
    pairs$value,
    pairs$key
  )

  if (show) {
    cat(
      "Shuffle:",
      length(groups),
      "distinct keys\n"
    )
  }

  # Reduce
  out <- Filter(
    Negate(is.null),
    Map(
      reducer,
      names(groups),
      groups
    )
  )

  unlist(
    out,
    use.names = FALSE
  )
}


# ============================================================================
# STEP 1: SELECTION - MAP-ONLY JOB
# Find names used more than 5000 times in 1990
# ============================================================================

cat("\n[1] Selection: sigma(n > 5000)(R)\n")

sel <- run_mapreduce(
  R90,
  function(d) {

    keep <- d[d$n > 5000, ]

    data.frame(
      key = paste(
        keep$name,
        keep$sex,
        sep = "/"
      ),
      value = keep$n
    )
  }
)

cat(
  "Tuples selected:",
  nrow(sel),
  "\n"
)

# Verify using base R subset()
check_sel <- subset(
  R90,
  n > 5000
)

cat(
  "Matches base R subset():",
  nrow(sel) == nrow(check_sel),
  "\n"
)

cat("\nTop five selected records:\n")

print(
  head(
    sel[order(-sel$value), ],
    5
  ),
  row.names = FALSE
)


# ============================================================================
# STEP 2: PROJECTION - REMOVE DUPLICATE NAMES
# ============================================================================

cat(
  "\n[2] Projection: pi(name)(R) - duplicate elimination\n"
)

proj <- run_mapreduce(
  R90,

  function(d) {

    data.frame(
      key = d$name,
      value = d$name
    )
  },

  function(k, v) {
    k
  }
)

cat(
  "Tuples in R:",
  nrow(R90),
  "| distinct names after projection:",
  length(proj),
  "| duplicates removed:",
  nrow(R90) - length(proj),
  "\n"
)

cat(
  "Matches base R unique():",
  setequal(
    proj,
    unique(R90$name)
  ),
  "\n"
)

# Examples of names used by both sexes
both_sex <- intersect(
  R90$name[R90$sex == "F"],
  R90$name[R90$sex == "M"]
)

cat(
  "Examples of names used for both sexes:",
  paste(
    head(both_sex, 8),
    collapse = ", "
  ),
  "\n"
)


# ============================================================================
# STEP 3: UNION AND INTERSECTION
# ============================================================================

tagged_mapper <- function(d) {

  data.frame(
    key = c(
      d$R$name,
      d$S$name
    ),
    value = c(
      rep("R", nrow(d$R)),
      rep("S", nrow(d$S))
    )
  )
}

input <- list(
  R = R90,
  S = S15
)


# ---- UNION ----

cat(
  "\n[3] Union: pi(name)(R) U pi(name)(S)\n"
)

uni <- run_mapreduce(
  input,
  tagged_mapper,
  function(k, v) {
    k
  }
)

cat(
  "Names in either year:",
  length(uni),
  "| matches union():",
  setequal(
    uni,
    union(R90$name, S15$name)
  ),
  "\n"
)


# ---- INTERSECTION ----

cat(
  "\nIntersection: pi(name)(R) intersect pi(name)(S)\n"
)

inter <- run_mapreduce(
  input,
  tagged_mapper,
  function(k, v) {

    if (all(c("R", "S") %in% v)) {
      k
    } else {
      NULL
    }
  }
)

cat(
  "Names in both years:",
  length(inter),
  "| matches intersect():",
  setequal(
    inter,
    intersect(R90$name, S15$name)
  ),
  "\n"
)


# ============================================================================
# STEP 4: DIFFERENCE
# Names used in 1990 but not in 2015
# ============================================================================

cat(
  "\n[4] Difference: pi(name)(R) - pi(name)(S)\n"
)

diff_rs <- run_mapreduce(
  input,
  tagged_mapper,
  function(k, v) {

    if (all(v == "R")) {
      k
    } else {
      NULL
    }
  }
)

cat(
  "Names used in 1990 but not in 2015:",
  length(diff_rs),
  "| matches setdiff():",
  setequal(
    diff_rs,
    setdiff(R90$name, S15$name)
  ),
  "\n"
)

# Most popular names that disappeared
gone <- aggregate(
  n ~ name,
  data = R90[R90$name %in% diff_rs, ],
  FUN = sum
)

cat(
  "\nMost popular 1990 names that had disappeared by 2015:\n"
)

print(
  head(
    gone[order(-gone$n), ],
    10
  ),
  row.names = FALSE
)

# Reverse difference
new15 <- setdiff(
  S15$name,
  R90$name
)

cat(
  "(Reverse difference, new in 2015:",
  length(new15),
  "names)\n"
)


# ============================================================================
# STEP 5: SUMMARY AND BASE R VERIFICATION
# ============================================================================

summary_tab <- data.frame(

  operation = c(
    "Selection n > 5000",
    "Projection on name",
    "Union",
    "Intersection",
    "Difference R - S"
  ),

  mapper_emits = c(
    "(name/sex, n) if n > 5000",
    "(name, name)",
    "(name, tag)",
    "(name, tag)",
    "(name, tag)"
  ),

  reducer_rule = c(
    "none (map-only)",
    "emit key once",
    "emit key once",
    "emit if tags R and S",
    "emit if only tag R"
  ),

  result_size = c(
    nrow(sel),
    length(proj),
    length(uni),
    length(inter),
    length(diff_rs)
  ),

  base_R_size = c(
    nrow(check_sel),
    length(unique(R90$name)),
    length(union(R90$name, S15$name)),
    length(intersect(R90$name, S15$name)),
    length(setdiff(R90$name, S15$name))
  ),

  stringsAsFactors = FALSE
)

cat("\n[5] Summary of all relational algebra operations:\n")

print(
  summary_tab,
  right = FALSE,
  row.names = FALSE
)

all_match <- all(
  summary_tab$result_size ==
    summary_tab$base_R_size
)

cat(
  "\nAll results agree with base R:",
  all_match,
  "\n"
)


# ============================================================================
# STEP 6: GRAPHICAL PRESENTATION
# Compare names unique to each year and names common to both
# ============================================================================

vals <- c(
  "Only 1990" = length(diff_rs),
  "Both years" = length(inter),
  "Only 2015" = length(new15)
)

# Save high-resolution graph
png(
  "plots/exp16_babynames_set_operations.png",
  width = 1800,
  height = 1200,
  res = 180
)

par(
  mar = c(5, 5, 4, 2)
)

barplot(
  vals,
  col = c(
    "salmon",
    "mediumpurple",
    "lightblue"
  ),
  ylab = "Number of distinct names",
  xlab = "Set operation result",
  main = "Baby Names: Comparison Between 1990 and 2015",
  ylim = c(0, max(vals) * 1.15)
)

dev.off()


# Display graph in RStudio
par(
  mar = c(5, 5, 4, 2)
)

barplot(
  vals,
  col = c(
    "salmon",
    "mediumpurple",
    "lightblue"
  ),
  ylab = "Number of distinct names",
  xlab = "Set operation result",
  main = "Baby Names: Comparison Between 1990 and 2015",
  ylim = c(0, max(vals) * 1.15)
)


# ============================================================================
# FINAL SUMMARY
# ============================================================================

cat("\n=============================================================\n")
cat("EXPERIMENT 16 COMPLETED SUCCESSFULLY\n")
cat("=============================================================\n")

cat(
  "\nTotal babynames records:",
  format(nrow(bn), big.mark = ","),
  "\n"
)

cat(
  "1990 relation tuples:",
  nrow(R90),
  "\n"
)

cat(
  "2015 relation tuples:",
  nrow(S15),
  "\n"
)

cat(
  "Selection result:",
  nrow(sel),
  "\n"
)

cat(
  "Projection result:",
  length(proj),
  "\n"
)

cat(
  "Union result:",
  length(uni),
  "\n"
)

cat(
  "Intersection result:",
  length(inter),
  "\n"
)

cat(
  "Difference result:",
  length(diff_rs),
  "\n"
)

cat(
  "All five operations verified against base R:",
  all_match,
  "\n"
)

cat("\nGenerated graph:\n")
cat("1. plots/exp16_babynames_set_operations.png\n")

cat(
  "\nAll five relational algebra operations have been executed.\n"
)
```

## OUTPUT

### 1. Dataset and relations

```text
babynames: 1,924,665 rows, 1880 - 2017

Relation R (1990): 24719 tuples
Relation S (2015): 33098 tuples

First three records of R:

     name sex     n
  Jessica   F 46475
   Ashley   F 45558
 Brittany   F 36538
```

### 2. Selection operation

The selection operation identifies names with more than 5,000 occurrences in 1990.

```text
[1] Selection: sigma(n > 5000)(R)

Map output (first 4 of 145 pairs):

        key value
  Jessica/F 46475
   Ashley/F 45558
 Brittany/F 36538
   Amanda/F 34408

Tuples selected: 145

Matches base R subset(): TRUE
```

**Top five selected records:**

| Name/Sex | Count |
|---|---:|
| Michael/M | 65,282 |
| Christopher/M | 52,332 |
| Jessica/F | 46,475 |
| Ashley/F | 45,558 |
| Matthew/M | 44,800 |

### 3. Projection operation

Projection extracts distinct names regardless of sex.

```text
[2] Projection: pi(name)(R)

Tuples in R: 24719
Distinct names after projection: 22678
Duplicates removed: 2041

Matches base R unique(): TRUE
```

Examples of names used for both sexes:

`Jessica, Ashley, Brittany, Amanda, Samantha, Sarah, Stephanie, Jennifer`

### 4. Union and intersection operations

**Union:** Names appearing in either 1990 or 2015.

```text
[3] Union: pi(name)(R) U pi(name)(S)

Map output (first 4 of 57817 pairs):

      key value
  Jessica     R
   Ashley     R
 Brittany     R
    Amanda     R

Shuffle: 40537 distinct keys

Names in either year: 40537
Matches union(): TRUE
```

**Intersection:** Names appearing in both years.

```text
Intersection: pi(name)(R) intersect pi(name)(S)

Names in both years: 12724
Matches intersect(): TRUE
```

### 5. Difference operation

Difference identifies names used in 1990 but not in 2015.

```text
[4] Difference: pi(name)(R) - pi(name)(S)

Names used in 1990 but not in 2015: 9954

Matches setdiff(): TRUE

Reverse difference, new in 2015: 17859 names
```

**Most popular 1990 names that had disappeared by 2015:**

| Name | Count |
|---|---:|
| Shaniqua | 842 |
| Brittni | 746 |
| Kirstie | 537 |
| Keshia | 385 |
| Shante | 375 |
| Britni | 370 |
| Latifah | 300 |
| Brittnee | 294 |
| Shanika | 288 |
| Cassondra | 287 |

### 6. Summary of all relational algebra operations

| Operation | Map output | Reducer rule | Result size | Base R size |
|---|---|---|---:|---:|
| Selection n > 5000 | (name/sex, n) | Map-only | 145 | 145 |
| Projection on name | (name, name) | Emit key once | 22,678 | 22,678 |
| Union | (name, tag) | Emit key once | 40,537 | 40,537 |
| Intersection | (name, tag) | Emit if tags R and S | 12,724 | 12,724 |
| Difference R − S | (name, tag) | Emit if only tag R | 9,954 | 9,954 |

```text
All results agree with base R: TRUE
```

## GRAPHICAL OUTPUT

### Figure 16.1 – Baby Names: Comparison Between 1990 and 2015

![Experiment 16 – Baby Names Set Operations](../plots/exp16_babynames_set_operations.png)

The bar graph compares the three set-operation results:

1. Only 1990: 9,954 names.
2. Both years: 12,724 names.
3. Only 2015: 17,859 names.

It visually represents how the distinct names changed between the two selected years.

## CONCEPT EXPLANATION

**1. Relational algebra:** Relational algebra is a collection of operations used to retrieve, manipulate and combine data stored in relations or tables.

**2. Relation:** A relation is a table containing rows and columns. In this experiment, the 1990 and 2015 baby-name records are treated as two separate relations.

**3. MapReduce:** MapReduce is a data-processing model that divides a task into mapping, shuffle-sort and reducing stages.

**4. MapReduce engine:** The `run_mapreduce()` function simulates a small MapReduce execution framework by accepting mapper and reducer functions.

**5. Selection:** Selection filters rows based on a condition. In this experiment, records with a baby-name count greater than 5,000 in 1990 are selected. The base R function `subset()` verifies the result.

**6. Projection:** Projection extracts particular columns from a relation. Here, only the name column is retained, and duplicate names are eliminated using the reducer.

**7. Duplicate elimination:** Duplicate elimination removes repeated records. This is necessary because a name may appear separately for female and male babies.

**8. Union:** Union combines the distinct names from both relations. It returns names appearing in 1990 or 2015 or in both years.

**9. Intersection:** Intersection returns only names present in both relations. It identifies names shared between the two selected years.

**10. Difference:** Difference returns names that occur in one relation but not in the other. The experiment identifies names used in 1990 but not in 2015.

**11. Tagged records:** Tagged records identify the source relation of each name. The labels R and S allow the reducer to determine whether a name belongs to one year or both.

**12. Shuffle-sort:** Shuffle-sort groups all intermediate records having the same key. This allows the reducer to process each distinct name together.

**13. Reducer:** The reducer applies the required rule to grouped values and produces the final result for each key.

**14. Base R verification:** The built-in functions `subset()`, `unique()`, `union()`, `intersect()` and `setdiff()` provide reference results for checking the MapReduce operations.

**15. Set comparison:** The `setequal()` function checks whether two collections contain the same elements, irrespective of their ordering.

**16. Data visualization:** A bar graph represents the number of names exclusive to 1990, shared between both years and exclusive to 2015.

## RESULT

The `babynames` dataset containing 1,924,665 records was successfully processed using MapReduce-style relational algebra operations. The 1990 relation contained 24,719 tuples, while the 2015 relation contained 33,098 tuples.

Selection identified 145 records with counts greater than 5,000. Projection reduced 24,719 records to 22,678 distinct names, eliminating 2,041 duplicates.

The union operation produced 40,537 names, the intersection identified 12,724 names shared by both years, and the difference operation identified 9,954 names used in 1990 but not in 2015. The reverse difference contained 17,859 names new in 2015.

All five relational algebra operations were successfully verified against their corresponding base R functions. The comparison graph was generated and saved in the plots folder.

Thus, selection, projection, union, intersection and difference were successfully implemented and evaluated using MapReduce techniques in R.