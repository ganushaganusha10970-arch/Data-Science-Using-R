# EXPERIMENT 13 – MapReduce Phases, Combiners and Partitioners in R

## AIM

To implement the map, shuffle-sort and reduce phases in R, and study how combiners and partitioners affect correctness and load balance.

## QUESTION

The `nycflights13` weather table holds 26,115 hourly readings from New York's three airports in 2013, and the flights table holds 336,776 departures to 105 destinations.

Compute the maximum, minimum and mean temperature for each airport and month using MapReduce logic written in R. Then measure how combiners and a partitioner change the work performed during the shuffle phase and by each reducer.

The program must:

1. Divide the weather table into six input splits and implement a mapper that emits airport-month and temperature pairs.
2. Shuffle and sort the pairs by key and reduce each key to its maximum, minimum and mean.
3. Implement a combiner, demonstrate why averaging averages is incorrect, and fix it by using sum-count pairs.
4. Compare intermediate pairs without a combiner, with a combiner and with in-mapper combining.
5. Implement a hash partitioner that distributes flights by destination across three reducers, examine load imbalance and test key salting as a remedy.

## ALGORITHM

1. Load the `nycflights13` package and extract airport, month and temperature columns from the weather dataset.
2. Divide the 26,115 weather records into six input splits.
3. Define a mapper function that removes missing temperatures and creates airport-month keys.
4. Apply the mapper to every split using `lapply()`.
5. Combine the mapper outputs and sort all pairs by key.
6. Group the temperature values by airport-month using `split()`.
7. Define a reducer using `Reduce()` to calculate maximum, minimum, mean and record count.
8. Verify the reducer's mean against R's `aggregate()` function.
9. Implement two combiners: one that calculates local averages and another that emits sum-count pairs.
10. Compare the average-of-averages result with the true weighted mean.
11. Implement in-mapper combining using a hash environment to reduce intermediate data.
12. Compare the number and approximate memory size of intermediate pairs from all three methods.
13. Extract flight destinations and calculate the number of flights for each destination.
14. Implement a hash partitioner to distribute destination keys across three reducers.
15. Measure reducer loads and calculate the maximum-to-average load imbalance.
16. Apply key salting to the ten busiest destinations and compare it with plain hashing and load-aware partitioning.
17. Generate and save a three-panel graph showing reducer loads under different partitioning strategies.

## PROGRAM

**R script:** `experiments/Experiment_13_MapReduce_Combiners_Partitioners.R`

```r
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# EXPERIMENT 13 - MAPREDUCE PHASES, COMBINERS AND PARTITIONERS
# Data: weather and flights (nycflights13)
# ============================================================================

suppressPackageStartupMessages(
  library(nycflights13)
)

cat("EXPERIMENT 13 - MapReduce Phases, Combiners and Partitioners in R\n")
cat("=================================================================\n\n")

dir.create("plots", showWarnings = FALSE)

wx <- as.data.frame(
  weather[, c("origin", "month", "temp")]
)

cat(
  "Weather records:", nrow(wx),
  "| airports:", paste(unique(wx$origin), collapse = ", "),
  "\n"
)


# ============================================================================
# STEP 1: INPUT SPLITS AND MAP PHASE
# ============================================================================

n_splits <- 6

split_id <- cut(
  seq_len(nrow(wx)),
  n_splits,
  labels = FALSE
)

splits <- split(wx, split_id)

cat("\n[1] Records per input split:\n")
print(sapply(splits, nrow))

mapper <- function(chunk) {

  chunk <- chunk[!is.na(chunk$temp), ]

  data.frame(
    key = sprintf("%s-%02d", chunk$origin, chunk$month),
    value = chunk$temp
  )
}

mapped <- lapply(splits, mapper)

cat("\nPairs emitted by each mapper:\n")
print(sapply(mapped, nrow))

cat("\nFirst pairs from mapper 1:\n")
print(head(mapped[[1]], 4), row.names = FALSE)


# ============================================================================
# STEP 2: SHUFFLE-SORT AND REDUCE
# ============================================================================

pairs <- do.call(rbind, mapped)

pairs <- pairs[order(pairs$key), ]

groups <- split(
  pairs$value,
  pairs$key
)

cat(
  "\n[2] After shuffle-sort:",
  length(groups),
  "keys\n"
)

cat("Values for key EWR-01 (first 8):\n")
print(head(groups[["EWR-01"]], 8))

reducer <- function(v) {

  c(
    max = Reduce(max, v),
    min = Reduce(min, v),
    mean = Reduce(`+`, v) / length(v),
    n = length(v)
  )
}

result <- t(
  sapply(groups, reducer)
)

cat("\nReducer output (first 6 keys, temperature in F):\n")
print(round(head(result, 6), 2))

check <- aggregate(
  temp ~ origin + month,
  data = wx,
  FUN = mean
)

cat(
  "Means match aggregate():",
  isTRUE(
    all.equal(
      unname(result[, "mean"]),
      check$temp[
        order(
          sprintf(
            "%s-%02d",
            check$origin,
            check$month
          )
        )
      ]
    )
  ),
  "\n"
)


# ============================================================================
# STEP 3: COMBINERS - WRONG AVERAGE AND CORRECT SUM/COUNT
# ============================================================================

combiner_avg <- function(m) {

  a <- tapply(
    m$value,
    m$key,
    mean
  )

  data.frame(
    key = names(a),
    value = as.vector(a)
  )
}

combiner_sumcount <- function(m) {

  s <- tapply(
    m$value,
    m$key,
    sum
  )

  n <- tapply(
    m$value,
    m$key,
    length
  )

  data.frame(
    key = names(s),
    sum = as.vector(s),
    count = as.vector(n)
  )
}

c_avg <- do.call(
  rbind,
  lapply(mapped, combiner_avg)
)

mean_of_means <- tapply(
  c_avg$value,
  c_avg$key,
  mean
)

c_sc <- do.call(
  rbind,
  lapply(mapped, combiner_sumcount)
)

true_mean <- tapply(
  c_sc$sum,
  c_sc$key,
  sum
) /
  tapply(
    c_sc$count,
    c_sc$key,
    sum
  )

cmp <- data.frame(
  key = names(true_mean),
  true_mean = as.vector(true_mean),
  avg_of_avgs = as.vector(
    mean_of_means[names(true_mean)]
  )
)

cmp$error <- cmp$avg_of_avgs - cmp$true_mean

spread <- table(c_avg$key)

cat(
  "\n[3] Keys that span more than one split:",
  sum(spread > 1),
  "\n"
)

cat("Keys where averaging the averages is wrong:\n")

print(
  head(
    cmp[abs(cmp$error) > 1e-9, ],
    8
  ),
  digits = 4,
  row.names = FALSE
)

cat(
  "Sum/count combiner equals the true mean for every key:",
  isTRUE(
    all.equal(
      as.vector(true_mean),
      unname(result[, "mean"])
    )
  ),
  "\n"
)


# ============================================================================
# STEP 4: INTERMEDIATE DATA WITH AND WITHOUT COMBINING
# ============================================================================

in_mapper <- function(chunk) {

  h <- new.env(hash = TRUE)

  chunk <- chunk[!is.na(chunk$temp), ]

  keys <- sprintf(
    "%s-%02d",
    chunk$origin,
    chunk$month
  )

  for (i in seq_along(keys)) {

    cur <- h[[keys[i]]]

    h[[keys[i]]] <- if (is.null(cur)) {
      c(chunk$temp[i], 1)
    } else {
      cur + c(chunk$temp[i], 1)
    }
  }

  hash_keys <- ls(h)

  data.frame(
    key = hash_keys,
    sum = sapply(hash_keys, function(k) h[[k]][1]),
    count = sapply(hash_keys, function(k) h[[k]][2]),
    row.names = NULL
  )
}

im <- do.call(
  rbind,
  lapply(splits, in_mapper)
)

cat("\n[4] Pairs sent to the shuffle:\n")

shuffle <- data.frame(
  method = c(
    "no combiner",
    "combiner (sum, count)",
    "in-mapper combining"
  ),
  pairs = c(
    nrow(pairs),
    nrow(c_sc),
    nrow(im)
  ),
  size_KB = round(
    c(
      object.size(pairs),
      object.size(c_sc),
      object.size(im)
    ) / 1024,
    1
  )
)

print(shuffle, row.names = FALSE)

cat(
  "In-mapper result equals reducer result:",
  isTRUE(
    all.equal(
      as.vector(
        tapply(im$sum, im$key, sum) /
          tapply(im$count, im$key, sum)
      ),
      unname(result[, "mean"])
    )
  ),
  "\n"
)


# ============================================================================
# STEP 5: HASH PARTITIONER AND REDUCER SKEW
# ============================================================================

hash_key <- function(k) {

  sum(
    utf8ToInt(k) *
      31^(seq_len(nchar(k)) - 1)
  ) %% 2147483647
}

partition <- function(keys, R) {

  sapply(keys, hash_key) %% R + 1
}

fl_keys <- flights$dest

dest_counts <- sort(
  table(fl_keys),
  decreasing = TRUE
)

cat(
  "\n[5] Flights:", length(fl_keys),
  "records, keyed by", length(dest_counts),
  "destinations\n"
)

cat("\nBusiest destinations:\n")
print(head(dest_counts, 5))

R <- 3

part_of_key <- partition(
  names(dest_counts),
  R
)

load <- tapply(
  as.vector(dest_counts),
  part_of_key,
  sum
)

cat("\nRecords per reducer (3 reducers):\n")
print(load)

cat(
  "Imbalance (max / mean load) =",
  round(max(load) / mean(load), 2),
  "\n"
)

cat("\nKeys per reducer:\n")
print(table(part_of_key))

cat("\nBusiest destination on each reducer:\n")

print(
  tapply(
    names(dest_counts),
    part_of_key,
    function(z) z[1]
  )
)


# Reducer-load helper using hash partitioning
reducer_load <- function(counts, R) {

  l <- tapply(
    as.vector(counts),
    factor(
      partition(names(counts), R),
      levels = 1:R
    ),
    sum
  )

  ifelse(is.na(l), 0, l)
}


# Salt the busiest destination keys
salt <- function(keys, hot, R) {

  ifelse(
    keys %in% hot,
    paste0(
      keys,
      "#",
      seq_along(keys) %% R + 1
    ),
    keys
  )
}


# Load-aware partitioning
greedy_load <- function(counts, R) {

  l <- numeric(R)

  for (v in as.vector(counts)) {

    j <- which.min(l)

    l[j] <- l[j] + v
  }

  l
}

imb <- function(l) {
  max(l) / mean(l)
}

hot <- names(dest_counts)[1:10]

skew <- do.call(
  rbind,
  lapply(
    c(3, 6, 12, 20, 30),
    function(R) {

      data.frame(
        reducers = R,
        plain_hash = imb(
          reducer_load(dest_counts, R)
        ),
        salted_top10 = imb(
          reducer_load(
            table(salt(fl_keys, hot, R)),
            R
          )
        ),
        load_aware = imb(
          greedy_load(dest_counts, R)
        ),
        ORD_vs_mean_load =
          as.vector(dest_counts[1]) /
          (length(fl_keys) / R)
      )
    }
  )
)

cat("\nImbalance (max / mean load) as reducers grow:\n")

print(
  skew,
  digits = 3,
  row.names = FALSE
)

cat(
  "\nWith 3 reducers the plain hash is already close to even.",
  "With 20 or more, one hot key (ORD) carries more than",
  "an average reducer's share, so only splitting the key helps.\n"
)

R20 <- 20

l_plain <- reducer_load(dest_counts, R20)

l_salt <- reducer_load(
  table(salt(fl_keys, hot, R20)),
  R20
)

l_greedy <- greedy_load(
  dest_counts,
  R20
)

cat(
  sprintf(
    "\n20 reducers - busiest reducer: plain hash %d | salted %d | load-aware %d records\n",
    max(l_plain),
    max(l_salt),
    max(l_greedy)
  )
)

cat(
  "(After salting, a second small job merges the sub-keys,",
  "e.g. ORD#1..ORD#20 -> ORD.)\n"
)


# ============================================================================
# STEP 6: SAVE THE MAPREDUCE PARTITIONING GRAPH
# ============================================================================

plot_mapreduce <- function() {

  old_par <- par(no.readonly = TRUE)

  on.exit(par(old_par))

  par(
    mfrow = c(1, 3),
    mar = c(4.5, 4.5, 3, 1)
  )

  ylim <- c(0, max(l_plain) * 1.05)

  barplot(
    load,
    names.arg = paste0("R", 1:R),
    col = "grey70",
    ylab = "Records",
    main = "3 reducers, plain hash"
  )

  barplot(
    l_plain,
    names.arg = 1:R20,
    col = "salmon",
    ylim = ylim,
    ylab = "Records",
    las = 2,
    main = "20 reducers, plain hash"
  )

  abline(h = mean(l_plain), lty = 2)

  barplot(
    l_salt,
    names.arg = 1:R20,
    col = "darkseagreen",
    ylim = ylim,
    ylab = "Records",
    las = 2,
    main = "20 reducers, top 10 keys salted"
  )

  abline(h = mean(l_salt), lty = 2)
}

png(
  "plots/exp13_mapreduce_partitioning.png",
  width = 2400,
  height = 1000,
  res = 180
)

plot_mapreduce()

dev.off()

# Display graph in RStudio
plot_mapreduce()


# ============================================================================
# FINAL SUMMARY
# ============================================================================

cat("\n============================================================\n")
cat("EXPERIMENT 13 COMPLETED SUCCESSFULLY\n")
cat("============================================================\n")

cat("\nKey findings:\n")

cat(
  "Weather records:",
  nrow(wx),
  "| input splits:",
  n_splits,
  "\n"
)

cat(
  "Number of airport-month keys:",
  length(groups),
  "\n"
)

cat(
  "No-combiner pairs:",
  nrow(pairs),
  "| sum/count combiner pairs:",
  nrow(c_sc),
  "| in-mapper pairs:",
  nrow(im),
  "\n"
)

cat(
  "Three-reducer imbalance:",
  round(imb(load), 2),
  "\n"
)

cat(
  "20-reducer plain hash imbalance:",
  round(imb(l_plain), 2),
  "| salted:",
  round(imb(l_salt), 2),
  "| load-aware:",
  round(imb(l_greedy), 2),
  "\n"
)

cat("\nGenerated graph:\n")
cat("1. plots/exp13_mapreduce_partitioning.png\n")

cat("\nAll five MapReduce experiment tasks have been executed.\n")
```

## OUTPUT

### 1. Weather records and Map phase

```text
Weather records: 26115 | airports: EWR, JFK, LGA

[1] Records per input split:
4353 4352 4353 4352 4352 4353

Pairs emitted by each mapper:
4353 4351 4353 4352 4352 4353

First pairs from mapper 1:

    key value
  EWR-01 39.02
  EWR-01 39.02
  EWR-01 39.02
  EWR-01 39.92
```

### 2. Shuffle-sort and Reduce phase

```text
[2] After shuffle-sort: 36 keys

Values for key EWR-01 (first 8):
39.02 39.02 39.02 39.92 39.02 37.94 39.02 39.92

Reducer output (first 6 keys, temperature in F):

          max   min  mean    n
EWR-01  64.40 10.94 35.56  742
EWR-02  55.94 15.98 34.26  669
EWR-03  60.08 26.06 40.12  743
EWR-04  84.02 30.92 52.98  720
EWR-05  93.02 42.98 63.32  744
EWR-06  93.92 55.04 73.27  720

Means match aggregate(): TRUE
```

### 3. Combiner comparison

```text
[3] Keys that span more than one split: 5

Keys where averaging the averages is wrong:

    key true_mean avg_of_avgs  error
  EWR-07     80.70       78.20 -2.507
  JFK-01     35.39       37.20  1.812
  JFK-07     78.73       76.05 -2.683
  LGA-01     35.96       37.94  1.978
  LGA-07     80.76       78.02 -2.742

Sum/count combiner equals the true mean for every key: TRUE
```

### 4. Intermediate pair comparison

| Method | Intermediate pairs | Size (KB) |
|---|---:|---:|
| No combiner | 26,114 | 2,042.9 |
| Combiner (sum, count) | 41 | 6.3 |
| In-mapper combining | 41 | 6.4 |

```text
In-mapper result equals reducer result: TRUE
```

### 5. Hash partitioning and reducer load

```text
[5] Flights: 336776 records, keyed by 105 destinations

Busiest destinations:

ORD    ATL    LAX    BOS    MCO
17283  17215  16174  15508  14082

Records per reducer (3 reducers):
121315 102345 113116

Imbalance (max / mean load) = 1.08

Keys per reducer:
40 23 42

Busiest destination on each reducer:
ATL ORD CLT
```

**Reducer imbalance as the number of reducers increases:**

| Reducers | Plain hash | Top 10 salted | Load-aware | ORD / average load |
|---:|---:|---:|---:|---:|
| 3 | 1.08 | 1.11 | 1.00 | 0.154 |
| 6 | 1.28 | 1.18 | 1.00 | 0.308 |
| 12 | 1.77 | 1.37 | 1.00 | 0.616 |
| 20 | 2.67 | 1.70 | 1.03 | 1.026 |
| 30 | 3.65 | 2.16 | 1.54 | 1.540 |

```text
20 reducers - busiest reducer:
plain hash 44947
salted 28607
load-aware 17283 records
```

## GRAPHICAL OUTPUT

### Figure 13.1 – MapReduce Partitioning and Reducer Load Distribution

![Experiment 13 – MapReduce partitioning graph](../plots/exp13_mapreduce_partitioning.png)

The three-panel graph compares:

1. The distribution of records across three reducers using plain hashing.
2. Reducer load across 20 reducers using plain hashing.
3. Reducer load across 20 reducers after salting the ten busiest destination keys.

The dashed horizontal lines indicate the average reducer load in the corresponding plain-hash and salted comparisons.

## CONCEPT EXPLANATION

**1. MapReduce:** MapReduce is a distributed data-processing model that divides a large task into mapping, shuffling and reducing operations.

**2. Input splits:** Input splits divide the dataset into smaller parts so that multiple mapper tasks can process them independently.

**3. Mapper:** A mapper transforms input records into intermediate key-value pairs. In this experiment, each mapper emits an airport-month key and its temperature value.

**4. Shuffle and sort:** The shuffle phase groups intermediate values with identical keys. Sorting places matching keys together for the reducer.

**5. Reducer:** A reducer processes the values belonging to each key and produces the required summary statistics, such as maximum, minimum and mean temperature.

**6. Combiner:** A combiner performs local aggregation on mapper output before data is transferred to the reducer. It reduces the number of intermediate records.

**7. Average-of-averages problem:** Averaging local averages without considering their sample sizes can produce incorrect results when the groups have different numbers of observations.

**8. Sum-count combiner:** A correct mean combiner emits both the sum and count for each key. The final mean is calculated by dividing the total sum by the total count.

**9. In-mapper combining:** In-mapper combining performs aggregation within the mapper itself, using a hash environment to retain intermediate sums and counts.

**10. Hash partitioner:** A partitioner determines which reducer receives a particular key. A hash function distributes keys among the available reducers.

**11. Data skew:** Data skew occurs when some keys contain substantially more records than other keys, creating an uneven workload across reducers.

**12. Key salting:** Key salting divides a frequently occurring key into multiple sub-keys so its workload can be distributed among several reducers. A second aggregation stage combines the sub-keys.

**13. Load-aware partitioning:** Load-aware partitioning assigns large workloads to the reducer with the smallest current load, aiming to balance total processing work.

**14. Load imbalance ratio:** The maximum reducer load divided by the average reducer load measures how unevenly the work is distributed. A value closer to 1 indicates better balance.

## RESULT

The 26,115 weather records were processed in six input splits using the Map, Shuffle-Sort and Reduce phases. The reducer calculated maximum, minimum and mean temperatures for 36 airport-month keys, and its mean values matched R's `aggregate()` function.

Averaging local averages produced errors for five keys that spanned multiple input splits, with errors reaching approximately 2.7°F. The sum-count combiner produced the correct mean for every key. Both ordinary combining and in-mapper combining reduced the intermediate shuffle records from 26,114 to 41.

The hash partitioner distributed the 336,776 flights across three reducers with an imbalance ratio of 1.08. With 20 reducers, plain hashing produced an imbalance of 2.67. Key salting reduced it to 1.70, while load-aware partitioning reduced it to 1.03.

Thus, MapReduce phases, combiners, hash partitioning, key salting and reducer load balancing were successfully implemented and evaluated using R.