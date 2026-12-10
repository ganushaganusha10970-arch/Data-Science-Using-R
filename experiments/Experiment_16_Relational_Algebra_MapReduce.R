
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
