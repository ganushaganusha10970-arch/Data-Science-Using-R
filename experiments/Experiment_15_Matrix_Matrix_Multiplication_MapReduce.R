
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
