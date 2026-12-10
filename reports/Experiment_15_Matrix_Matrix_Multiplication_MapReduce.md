# EXPERIMENT 15 – Matrix–Matrix Multiplication using MapReduce

## AIM

To multiply two large sparse matrices with MapReduce using the two-pass and one-pass methods.

## QUESTION

The MovieLens 100k data holds 99,392 ratings from 943 users on 1,664 movies, plus 19 genre flags for each movie. Treat the ratings as a sparse user × movie matrix R and the genre flags as a movie × genre matrix G, so that P = RG gives each user's total rating weight for each genre. Compute P with MapReduce and compare the two standard algorithms.

The program must:

1. Extract the non-zero entries of R and G as (matrix, i, j, value) records from `MovieLense` and `MovieLenseMeta`.
2. Two-pass method, job 1: map both matrices on the shared movie index j, and multiply the matching pairs in the reducer.
3. Two-pass method, job 2: group the products by (user, genre) and add them.
4. One-pass method: send each entry to every (user, genre) cell it contributes to, and compute each cell in a single reducer.
5. Verify both results against R's `%*%` operator, compare the number of key–value pairs each method produces, and report each user's top genre.

## ALGORITHM

1. Load the required packages: `recommenderlab` and `Matrix`.
2. Load the built-in `MovieLense` dataset and convert it into a sparse matrix R.
3. Extract the 19 genre columns from `MovieLenseMeta` and create the movie-genre matrix G.
4. Extract non-zero entries of R and G into triplet records containing their row, column and value.
5. For the first MapReduce job, map both matrices using the shared movie index j as the key.
6. Join matching R and G records and multiply their values to generate intermediate products.
7. For the second MapReduce job, group the intermediate products by user and genre and calculate their sums.
8. Construct the complete 943 × 19 output matrix using the two-pass results.
9. Implement the one-pass method for the first 200 users by sending matrix entries to the output cells they contribute to.
10. Join matching records by user, genre and movie index, and aggregate the products by user and genre.
11. Verify the two-pass and one-pass results against the direct matrix multiplication operation `R_sp %*% G`.
12. Calculate and compare the intermediate key–value pair counts and number of MapReduce jobs.
13. Determine the top-rated genre for every user and calculate the genre profile for the first user.
14. Generate and save a bar graph showing the total rating weight of all genres.

## PROGRAM

**R script:** `experiments/Experiment_15_Matrix_Matrix_Multiplication_MapReduce.R`

```r
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 15 - Matrix-Matrix Multiplication using MapReduce
# Data: MovieLense and MovieLenseMeta (recommenderlab)
# ============================================================================

suppressPackageStartupMessages({
  library(recommenderlab)
  library(Matrix)
})

cat("EXPERIMENT 15 - Matrix-Matrix Multiplication using MapReduce\n")
cat("============================================================\n\n")

dir.create("plots", showWarnings = FALSE)

# Load MovieLens data and metadata
data(MovieLense, package = "recommenderlab")

# ---- Step 1: Sparse records of R and G ----

R_sp <- as(MovieLense, "dgCMatrix")

genre_cols <- setdiff(
  names(MovieLenseMeta),
  c("title", "year", "url")
)

G <- as.matrix(
  MovieLenseMeta[, genre_cols]
)

storage.mode(G) <- "numeric"

rownames(G) <- colnames(R_sp)

# Extract non-zero triplets
Rt <- summary(R_sp)

R_rec <- data.frame(
  m = "R",
  i = Rt$i,
  j = Rt$j,
  v = Rt$x
)

Gnz <- which(
  G != 0,
  arr.ind = TRUE
)

G_rec <- data.frame(
  m = "G",
  j = Gnz[, 1],
  k = Gnz[, 2],
  v = G[Gnz]
)

cat(
  "[1] R: ", nrow(R_sp),
  " users x ", ncol(R_sp),
  " movies, ", nrow(R_rec),
  " non-zero ratings (",
  round(
    100 * nrow(R_rec) / prod(dim(R_sp)),
    2
  ),
  "% filled)\n",
  sep = ""
)

cat(
  "    G: ", nrow(G),
  " movies x ", ncol(G),
  " genres, ", nrow(G_rec),
  " non-zero genre flags\n",
  sep = ""
)

cat(
  "Genres:",
  paste(genre_cols, collapse = ", "),
  "\n"
)

cat("First records of R:\n")
print(head(R_rec, 3), row.names = FALSE)

cat("First records of G:\n")
print(head(G_rec, 3), row.names = FALSE)


# ---- Step 2: Two-pass method, job 1 - join on movie j ----

t0 <- Sys.time()

map1 <- rbind(
  data.frame(
    key = R_rec$j,
    tag = "R",
    idx = R_rec$i,
    v = R_rec$v
  ),
  data.frame(
    key = G_rec$j,
    tag = "G",
    idx = G_rec$k,
    v = G_rec$v
  )
)

cat(
  "\n[2] Job 1 map: every entry keyed by its movie index j ->",
  nrow(map1),
  "pairs\n"
)

Rpart <- map1[map1$tag == "R", ]

Gpart <- map1[map1$tag == "G", ]

# Reducer: join matching movie indices and multiply
joined <- merge(
  Rpart,
  Gpart,
  by = "key",
  suffixes = c(".R", ".G")
)

job1_out <- data.frame(
  i = joined$idx.R,
  k = joined$idx.G,
  prod = joined$v.R * joined$v.G
)

cat(
  "Job 1 reduce: products r_ij * g_jk emitted =",
  nrow(job1_out),
  "\n"
)

print(head(job1_out, 4), row.names = FALSE)


# ---- Step 3: Two-pass method, job 2 - group by (i, k) ----

key2 <- paste(
  job1_out$i,
  job1_out$k
)

sums <- rowsum(
  job1_out$prod,
  key2
)

ik <- do.call(
  rbind,
  strsplit(rownames(sums), " ")
)

P_two <- matrix(
  0,
  nrow(R_sp),
  ncol(G),
  dimnames = list(
    rownames(R_sp),
    genre_cols
  )
)

P_two[
  cbind(
    as.integer(ik[, 1]),
    as.integer(ik[, 2])
  )
] <- sums[, 1]

t_two <- as.numeric(
  difftime(
    Sys.time(),
    t0,
    units = "secs"
  )
)

cat(
  "\n[3] Job 2 reduce: cells of P computed =",
  nrow(sums),
  "in",
  round(t_two, 2),
  "seconds\n"
)

cat("\nFirst five users and six genres:\n")
print(P_two[1:5, 1:6])


# ---- Step 4: One-pass method (first 200 users) ----

users <- 200

Rs <- R_rec[
  R_rec$i <= users,
]

t0 <- Sys.time()

# Mapper for R: send each rating to every genre
map_R <- data.frame(
  i = rep(Rs$i, each = ncol(G)),
  k = rep(
    seq_len(ncol(G)),
    times = nrow(Rs)
  ),
  tag = "R",
  j = rep(Rs$j, each = ncol(G)),
  v = rep(Rs$v, each = ncol(G))
)

# Mapper for G: send each genre flag to every selected user
map_G <- data.frame(
  i = rep(
    seq_len(users),
    times = nrow(G_rec)
  ),
  k = rep(
    G_rec$k,
    each = users
  ),
  tag = "G",
  j = rep(
    G_rec$j,
    each = users
  ),
  v = rep(
    G_rec$v,
    each = users
  )
)

cat(
  "\n[4] One-pass map (first",
  users,
  "users): R entries sent to",
  ncol(G),
  "cells each, G entries to",
  users,
  "cells each ->",
  nrow(map_R) + nrow(map_G),
  "pairs\n"
)

# Reducer: match both matrix records on user, genre and movie
cell <- merge(
  map_R,
  map_G,
  by = c("i", "k", "j")
)

P_one <- matrix(
  0,
  users,
  ncol(G),
  dimnames = list(
    rownames(R_sp)[1:users],
    genre_cols
  )
)

agg <- aggregate(
  cbind(p = v.x * v.y) ~ i + k,
  data = cell,
  FUN = sum
)

P_one[
  cbind(agg$i, agg$k)
] <- agg$p

t_one <- as.numeric(
  difftime(
    Sys.time(),
    t0,
    units = "secs"
  )
)

cat(
  "One-pass reduce done in",
  round(t_one, 2),
  "seconds\n"
)


# ---- Step 5: Verify against R's matrix multiplication ----

P_true <- as.matrix(
  R_sp %*% G
)

two_ok <- isTRUE(
  all.equal(
    P_two,
    P_true,
    check.attributes = FALSE
  )
)

one_ok <- isTRUE(
  all.equal(
    P_one,
    P_true[1:users, ],
    check.attributes = FALSE
  )
)

cat(
  "\n[5] Two-pass result equals R %*% G:",
  two_ok,
  "\n"
)

cat(
  "One-pass result equals R %*% G (first",
  users,
  "users):",
  one_ok,
  "\n"
)


# ---- Compare key-value pairs and number of jobs ----

nR <- nrow(R_rec)

nG <- nrow(G_rec)

pairs_tab <- data.frame(
  method = c(
    "Two-pass (2 jobs)",
    "One-pass (1 job)"
  ),
  map_pairs_full_data = c(
    nR + nG + nrow(job1_out),
    nR * ncol(G) + nG * nrow(R_sp)
  ),
  jobs = c(2, 1)
)

cat(
  "\nKey-value pairs sent through the shuffle for the full 943 x 19 product:\n"
)

print(
  format(
    pairs_tab,
    big.mark = ","
  ),
  row.names = FALSE
)


# ---- Top genre for each user ----

top_genre <- genre_cols[
  apply(
    P_true,
    1,
    which.max
  )
]

cat(
  "\nEach user's top genre by total rating weight (number of users):\n"
)

print(
  sort(
    table(top_genre),
    decreasing = TRUE
  )
)


# ---- User 1 genre profile ----

share <- P_true / rowSums(P_true)

cat("\nUser 1 genre profile (share of rating weight):\n")

print(
  round(
    sort(
      share[1, ],
      decreasing = TRUE
    )[1:6],
    3
  )
)


# ---- Step 6: Save a high-resolution genre graph ----

png(
  "plots/exp15_genre_rating_weight.png",
  width = 1800,
  height = 1200,
  res = 180
)

par(
  mar = c(7, 4.5, 4, 2)
)

barplot(
  colSums(P_true) / 1000,
  las = 2,
  col = "slateblue",
  ylab = "Total rating weight (thousands)",
  main = "Column sums of P = R G (all users)"
)

dev.off()


# Display graph in RStudio

par(
  mar = c(7, 4.5, 4, 2)
)

barplot(
  colSums(P_true) / 1000,
  las = 2,
  col = "slateblue",
  ylab = "Total rating weight (thousands)",
  main = "Column sums of P = R G (all users)"
)

par(
  mar = c(5, 4, 4, 2) + 0.1
)


# ---- Final summary ----

cat("\n============================================================\n")
cat("EXPERIMENT 15 COMPLETED SUCCESSFULLY\n")
cat("============================================================\n")

cat(
  "\nRatings matrix:",
  nrow(R_sp), "users x",
  ncol(R_sp), "movies\n"
)

cat(
  "Non-zero ratings:",
  nR,
  "\n"
)

cat(
  "Movie-genre matrix:",
  nrow(G), "movies x",
  ncol(G), "genres\n"
)

cat(
  "Non-zero genre flags:",
  nG,
  "\n"
)

cat(
  "Two-pass verification:",
  two_ok,
  "\n"
)

cat(
  "One-pass verification:",
  one_ok,
  "\n"
)

cat(
  "Two-pass intermediate pair count:",
  format(nR + nG + nrow(job1_out), big.mark = ","),
  "\n"
)

cat(
  "One-pass intermediate pair count:",
  format(nR * ncol(G) + nG * nrow(R_sp), big.mark = ","),
  "\n"
)

cat("\nGenerated graph:\n")
cat("1. plots/exp15_genre_rating_weight.png\n")

cat("\nAll five MapReduce matrix multiplication tasks have been executed.\n")
```

## OUTPUT

### 1. Sparse matrix records

```text
[1] R: 943 users x 1664 movies, 99392 non-zero ratings (6.33% filled)

G: 1664 movies x 19 genres, 2863 non-zero genre flags

Genres:
unknown, Action, Adventure, Animation, Children's, Comedy,
Crime, Documentary, Drama, Fantasy, Film-Noir, Horror,
Musical, Mystery, Romance, Sci-Fi, Thriller, War, Western

First records of R:

 m i j v
 R 1 1 5
 R 2 1 4
 R 5 1 4

First records of G:

 m    j k v
 G 267  1 1
 G 1363 1 1
 G 2    2 1
```

### 2. Two-pass MapReduce – Job 1

```text
[2] Job 1 map: every entry keyed by its movie index j -> 102255 pairs

Job 1 reduce: products r_ij * g_jk emitted = 211478

 i k prod
 1 6    5
 1 5    5
 1 4    5
 2 6    4
```

### 3. Two-pass MapReduce – Job 2

```text
[3] Job 2 reduce: cells of P computed = 14236

First five users and six genres:

  unknown Action Adventure Animation Children's Comedy
1       4    250       123        40         55    316
2       0     38        13         4         12     61
3       0     39        14         0          0     31
4       0     31        14         0          0     20
5       4    176       107        53         71    246
```

### 4. One-pass MapReduce

```text
[4] One-pass map (first 200 users):

R entries sent to 19 cells each,
G entries to 200 cells each.

Total intermediate pairs = 945209

One-pass reduce completed successfully.
```

### 5. Verification against direct matrix multiplication

```text
[5] Two-pass result equals R %*% G: TRUE

One-pass result equals R %*% G (first 200 users): TRUE
```

Both MapReduce implementations produced results matching R's direct matrix multiplication.

### 6. Comparison of intermediate key-value pairs

| Method | Intermediate pairs | Number of jobs |
|---|---:|---:|
| Two-pass | 313,733 | 2 |
| One-pass | 4,588,257 | 1 |

The two-pass method generated substantially fewer intermediate pairs than the one-pass method.

### 7. Top genre distribution among users

| Genre | Number of users |
|---|---:|
| Drama | 615 |
| Action | 128 |
| Comedy | 105 |
| Thriller | 72 |
| Romance | 11 |
| Horror | 7 |
| Adventure | 3 |
| Children's | 2 |

Drama was the top genre for the largest number of users.

### 8. User 1 genre profile

```text
Genre       Share of rating weight
Drama               0.201
Comedy              0.153
Action              0.121
Thriller            0.091
Sci-Fi              0.083
Romance             0.081
```

## GRAPHICAL OUTPUT

### Figure 15.1 – Column Sums of P = RG (All Users)

![Experiment 15 – Genre Rating Weight](../plots/exp15_genre_rating_weight.png)

The bar graph represents the total rating weight contributed by all 943 users for each of the 19 movie genres. Drama has the highest total rating weight, followed by Comedy and Action. This graph provides an overall view of genre preferences in the MovieLens dataset.

## CONCEPT EXPLANATION

**1. Matrix multiplication:** Matrix multiplication combines two compatible matrices. For matrices R and G, each element of the result is calculated by multiplying corresponding elements and adding their products.

**2. Sparse matrix:** A sparse matrix contains mostly zero values. It stores only non-zero entries efficiently, reducing memory requirements when datasets contain many missing or zero values.

**3. MovieLens dataset:** The MovieLens dataset contains movie ratings provided by users. In this experiment, ratings form a user-by-movie matrix.

**4. Movie-genre matrix:** The genre matrix represents whether a movie belongs to a particular genre. Each row corresponds to a movie and each column represents a genre.

**5. Matrix dimensions:** Matrix R has dimensions 943 × 1,664, and matrix G has dimensions 1,664 × 19. Their multiplication produces P with dimensions 943 × 19.

**6. Non-zero entries:** Non-zero entries represent actual ratings or genre memberships. They are extracted to create triplet records containing row index, column index and value.

**7. MapReduce:** MapReduce is a distributed processing model that divides computations into mapping and reducing operations. It is used to process large datasets efficiently.

**8. Two-pass MapReduce:** The two-pass algorithm uses two MapReduce jobs. The first job joins entries using the shared movie index and calculates products. The second job groups products by user and genre and sums them.

**9. Shared movie index:** The movie index j is the common dimension between the rating matrix and the genre matrix. Matching entries are joined using this index.

**10. One-pass MapReduce:** The one-pass algorithm computes the output cells in a single MapReduce job by sending matrix entries to the cells they contribute to.

**11. Intermediate key-value pairs:** Intermediate pairs are generated during the mapping and joining processes. Their number indicates the amount of data that must be processed during the shuffle operation.

**12. Reducer:** The reducer groups intermediate values with matching output keys and calculates their final sum.

**13. Matrix multiplication using `%*%`:** R's `%*%` operator performs direct matrix multiplication. It was used as the reference result to verify the correctness of both MapReduce implementations.

**14. Top genre:** The top genre for a user is the genre with the highest total rating weight in the user's output row of matrix P.

**15. Genre profile:** A genre profile expresses each genre's rating weight as a proportion of the user's total rating weight.

**16. Computational efficiency:** The number of intermediate key-value pairs helps compare the amount of intermediate data generated by different algorithms. Fewer pairs can reduce shuffle and communication overhead.

## RESULT

The 943 × 1,664 MovieLens rating matrix containing 99,392 non-zero ratings was multiplied by the 1,664 × 19 movie-genre matrix containing 2,863 non-zero genre flags.

The two-pass method, which joins entries using the shared movie index and then sums products by user and genre, produced 313,733 intermediate key-value pairs. The one-pass method generated 4,588,257 intermediate pairs for the full product.

Both methods were verified successfully against R's direct matrix multiplication operator `%*%`. The two-pass method required two MapReduce jobs, while the one-pass method required one job. Drama was identified as the top genre for 615 of the 943 users.

Thus, sparse matrix–matrix multiplication using two-pass and one-pass MapReduce methods was successfully implemented and verified using R.