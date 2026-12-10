# EXPERIMENT 14 – Hadoop Streaming Mapper and Reducer Scripts in R for an Inverted Index

## AIM

To write Hadoop Streaming-compatible mapper and reducer scripts in R that build an inverted index, and run them through a local split–map–sort–reduce pipeline.

## QUESTION

A digital library wants a search index for Jane Austen's six novels (about 73,000 lines). Write mapper and reducer scripts in R that Hadoop Streaming could run unchanged, to build an inverted index that maps each word to the books and lines where it appears, with its document frequency.

Run the whole job on the student's own system by imitating how Hadoop splits, maps, sorts and reduces the data, then use the index to answer search queries.

The program must:

1. Write the novels to a text file (book, line number and text on each line), and cut it into fixed-size input splits the way HDFS cuts a file into blocks.
2. Write `mapper.R`, which reads lines from standard input, lower-cases them, drops stop words and writes `word<TAB>book:line` for every remaining word.
3. Write `reducer.R`, which reads the sorted mapper output and builds each word's posting list, document frequency and total count, relying only on consecutive equal keys.
4. Drive the job from R with `system2()`: one mapper run per split, then sort and merge the outputs, then run the reducer.
5. Load the index into R, answer one-word and two-word (AND) queries, rank books for a query by TF-IDF, and write the Hadoop jar command that would run the same scripts on a cluster.

## ALGORITHM

1. Load the required packages: `janeaustenr` and `tm`.
2. Create an output directory for the local Hadoop Streaming simulation.
3. Load the six Jane Austen novels using `austen_books()`.
4. Assign a short book code to every novel and calculate its line number.
5. Remove empty text lines and write the book code, line number and text into an input file.
6. Generate an English stop-word file using `stopwords()`.
7. Divide the input file into fixed-size 1 MB splits, similar to HDFS blocks.
8. Create `mapper.R` to read standard input, convert text to lowercase, remove punctuation and stop words, and emit word–book-line pairs.
9. Create `reducer.R` to process sorted pairs and build posting lists, document frequency and total word frequency.
10. Run the mapper once for every input split using `system2()`.
11. Combine mapper outputs and sort them by word key.
12. Run the reducer on the sorted intermediate data to generate the inverted index.
13. Load the index into R and display frequent words.
14. Perform a single-word search for "pride" and a two-word AND search for "elizabeth darcy".
15. Retrieve sample matching book lines for the AND query.
16. Calculate TF-IDF scores for the query "navy captain" and rank the six novels.
17. Generate a bar graph showing the book ranking and display the Hadoop cluster command.

## PROGRAM

**R script:** `experiments/Experiment_14_Hadoop_Streaming_Inverted_Index.R`

```r
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 14 - Hadoop Streaming Mapper and Reducer Scripts in R
#                 for an Inverted Index
# Data: austen_books() (janeaustenr); stop words from tm
# ============================================================================

suppressPackageStartupMessages({
  library(janeaustenr)
  library(tm)
})

cat("EXPERIMENT 14 - Hadoop Streaming Scripts in R for an Inverted Index\n")
cat("===================================================================\n\n")

job_dir <- file.path("output", "exp14_job")
unlink(job_dir, recursive = TRUE)
dir.create(job_dir, recursive = TRUE)
job_dir <- normalizePath(job_dir, winslash = "/")

rscript <- file.path(R.home("bin"), "Rscript")

# ---- Step 1: write the input file and cut it into input splits ----

books <- austen_books()

codes <- c(
  "Sense & Sensibility" = "SAS",
  "Pride & Prejudice" = "PAP",
  "Mansfield Park" = "MAP",
  "Emma" = "EMM",
  "Northanger Abbey" = "NOA",
  "Persuasion" = "PER"
)

books$code <- codes[as.character(books$book)]

books$line <- ave(
  seq_along(books$text),
  books$book,
  FUN = seq_along
)

books <- books[nzchar(trimws(books$text)), ]

input_file <- file.path(job_dir, "austen_input.txt")

writeLines(
  paste(
    books$code,
    books$line,
    books$text,
    sep = "\t"
  ),
  input_file,
  useBytes = TRUE
)

writeLines(
  stopwords("english"),
  file.path(job_dir, "stopwords.txt")
)

cat(
  "[1] Input file:",
  nrow(books),
  "non-empty lines,",
  round(file.size(input_file) / 1024^2, 2),
  "MB\n"
)

print(table(books$code))

block_size <- 1024 * 1024

all_lines <- readLines(input_file, encoding = "UTF-8")

bytes <- cumsum(
  nchar(all_lines, type = "bytes") + 1
)

split_no <- (bytes - 1) %/% block_size + 1

split_files <- character(0)

for (s in sort(unique(split_no))) {

  f <- file.path(
    job_dir,
    sprintf("split_%02d.txt", s)
  )

  writeLines(
    all_lines[split_no == s],
    f,
    useBytes = TRUE
  )

  split_files <- c(split_files, f)
}

cat("Input splits:\n")

print(
  data.frame(
    split = basename(split_files),
    lines = as.vector(table(split_no)),
    first_line = sapply(
      split(all_lines, split_no),
      function(z) {
        substr(
          gsub("\t", " | ", z[1]),
          1,
          34
        )
      }
    ),
    row.names = NULL
  )
)


# ---- Step 2: mapper.R (reads stdin, writes word<TAB>book:line) ----

mapper_code <- '#!/usr/bin/env Rscript
# mapper.R - Hadoop Streaming mapper

args <- commandArgs(trailingOnly = TRUE)

stop_words <- readLines(
  if (length(args)) args[1] else "stopwords.txt"
)

con <- file("stdin", open = "r")

while (length(lines <- readLines(con, n = 5000, warn = FALSE)) > 0) {

  parts <- strsplit(lines, "\\t", fixed = FALSE)

  id <- vapply(
    parts,
    function(p) paste0(p[1], ":", p[2]),
    character(1)
  )

  text <- vapply(
    parts,
    function(p) if (length(p) >= 3) p[3] else "",
    character(1)
  )

  words <- strsplit(
    gsub("[^a-z]+", " ", tolower(text)),
    " +"
  )

  n <- lengths(words)

  w <- unlist(words)
  ids <- rep(id, n)

  keep <- nchar(w) >= 3 & !(w %in% stop_words)

  if (any(keep)) {
    writeLines(paste0(w[keep], "\\t", ids[keep]))
  }
}

close(con)
'


# ---- Step 3: reducer.R (reads sorted pairs, builds posting lists) ----

reducer_code <- '#!/usr/bin/env Rscript
# reducer.R - Hadoop Streaming reducer

con <- file("stdin", open = "r")

current <- NULL
postings <- character(0)

emit <- function() {

  if (is.null(current)) {
    return(invisible())
  }

  book <- sub(":.*$", "", postings)

  tf <- table(book)

  cat(
    current, "\\t",
    length(tf), "\\t",
    length(postings), "\\t",
    paste(names(tf), as.vector(tf), sep = "=", collapse = ","), "\\t",
    paste(postings, collapse = " "),
    "\\n",
    sep = ""
  )
}

while (length(lines <- readLines(con, n = 20000, warn = FALSE)) > 0) {

  key <- sub("\\t.*$", "", lines)

  val <- sub("^[^\\t]*\\t", "", lines)

  r <- rle(key)

  ends <- cumsum(r$lengths)

  starts <- ends - r$lengths + 1

  for (i in seq_along(r$values)) {

    v <- val[starts[i]:ends[i]]

    if (!is.null(current) && r$values[i] == current) {

      postings <- c(postings, v)

    } else {

      emit()

      current <- r$values[i]

      postings <- v
    }
  }
}

emit()

close(con)
'

writeLines(
  mapper_code,
  file.path(job_dir, "mapper.R")
)

writeLines(
  reducer_code,
  file.path(job_dir, "reducer.R")
)

cat("\n[2] mapper.R and [3] reducer.R written to output/exp14_job\n")


# ---- Step 4: drive the job - map each split, sort, reduce ----

t0 <- Sys.time()

map_out <- character(0)

for (f in split_files) {

  out <- sub("split_", "map_out_", f)

  status <- system2(
    rscript,
    c(
      shQuote(file.path(job_dir, "mapper.R")),
      shQuote(file.path(job_dir, "stopwords.txt"))
    ),
    stdin = f,
    stdout = out
  )

  if (!identical(status, 0L)) {
    stop("Mapper failed for input split: ", f)
  }

  map_out <- c(map_out, out)
}

pairs <- unlist(
  lapply(
    map_out,
    readLines,
    encoding = "UTF-8"
  )
)

cat(
  "\n[4] Map phase:",
  length(map_out),
  "mappers emitted",
  length(pairs),
  "pairs\n"
)

cat("Sample mapper output:\n")
print(head(pairs, 5))

keys <- sub("\t.*$", "", pairs)

sorted <- pairs[
  order(keys, method = "radix")
]

sorted_file <- file.path(
  job_dir,
  "sorted_pairs.txt"
)

writeLines(
  sorted,
  sorted_file,
  useBytes = TRUE
)

index_file <- file.path(
  job_dir,
  "inverted_index.txt"
)

status <- system2(
  rscript,
  shQuote(file.path(job_dir, "reducer.R")),
  stdin = sorted_file,
  stdout = index_file
)

if (!identical(status, 0L)) {
  stop("Reducer failed.")
}

cat(
  "Shuffle-sort done; reduce phase wrote",
  length(readLines(index_file)),
  "index entries in",
  round(
    as.numeric(
      difftime(Sys.time(), t0, units = "secs")
    ),
    1
  ),
  "seconds\n"
)


# ---- Step 5: use the index - queries and TF-IDF ranking ----

idx <- read.delim(
  index_file,
  header = FALSE,
  quote = "",
  stringsAsFactors = FALSE,
  col.names = c(
    "word", "df", "total", "tf", "postings"
  )
)

cat(
  "\n[5] Index entries:",
  nrow(idx),
  "| most frequent words:\n"
)

print(
  head(
    idx[
      order(-idx$total),
      c("word", "df", "total", "tf")
    ],
    8
  ),
  row.names = FALSE
)

lookup <- function(w) {

  hit <- idx$postings[idx$word == w]

  if (length(hit) == 0) {
    return(character(0))
  }

  strsplit(hit[1], " ", fixed = TRUE)[[1]]
}

cat("\nQuery 'pride':\n")

print(
  idx[
    idx$word == "pride",
    c("word", "df", "total", "tf")
  ],
  row.names = FALSE
)

both <- intersect(
  lookup("elizabeth"),
  lookup("darcy")
)

cat(
  "\nAND query 'elizabeth darcy': lines containing both words =",
  length(both),
  "\n"
)

show <- head(both, 3)

for (p in show) {

  b <- sub(":.*", "", p)

  l <- as.integer(
    sub(".*:", "", p)
  )

  cat(
    " ",
    p,
    "->",
    substr(
      books$text[
        books$code == b &
          books$line == l
      ],
      1,
      70
    ),
    "\n"
  )
}


# TF-IDF ranking

tfidf_rank <- function(query) {

  terms <- strsplit(
    tolower(query),
    " ",
    fixed = TRUE
  )[[1]]

  score <- setNames(
    numeric(length(codes)),
    codes
  )

  for (t in terms[terms %in% idx$word]) {

    row <- idx[idx$word == t, ]

    tf <- strsplit(
      strsplit(row$tf, ",", fixed = TRUE)[[1]],
      "=",
      fixed = TRUE
    )

    idf <- log(length(codes) / row$df)

    for (z in tf) {

      score[z[1]] <- score[z[1]] +
        as.numeric(z[2]) * idf
    }
  }

  sort(score, decreasing = TRUE)
}

q <- "navy captain"

cat(
  sprintf(
    "\nTF-IDF ranking of books for the query '%s':\n",
    q
  )
)

ranking <- tfidf_rank(q)

print(round(ranking, 2))


# ---- Save the TF-IDF graph ----

png(
  "plots/exp14_tfidf_book_ranking.png",
  width = 1800,
  height = 1200,
  res = 180
)

barplot(
  ranking,
  col = "steelblue",
  ylab = "TF-IDF score",
  main = sprintf(
    "Books ranked for the query '%s'",
    q
  )
)

dev.off()


# ---- Display the graph in RStudio ----

barplot(
  ranking,
  col = "steelblue",
  ylab = "TF-IDF score",
  main = sprintf(
    "Books ranked for the query '%s'",
    q
  )
)


# ---- Hadoop cluster command ----

cat("\nCommand to run the same job on a Hadoop cluster:\n")

cat("hdfs dfs -put austen_input.txt /user/student/austen/\n")

cat(
  "hadoop jar $HADOOP_HOME/share/hadoop/tools/lib/hadoop-streaming-*.jar \\\n",
  " -files mapper.R,reducer.R,stopwords.txt \\\n",
  " -input /user/student/austen/austen_input.txt -output /user/student/austen_index \\\n",
  " -mapper \"Rscript mapper.R stopwords.txt\" -reducer \"Rscript reducer.R\"\n",
  sep = ""
)


# ============================================================================
# FINAL SUMMARY
# ============================================================================

cat("\n============================================================\n")
cat("EXPERIMENT 14 COMPLETED SUCCESSFULLY\n")
cat("============================================================\n")

cat(
  "\nBooks processed:",
  length(codes),
  "\n"
)

cat(
  "Non-empty input lines:",
  nrow(books),
  "\n"
)

cat(
  "Input splits:",
  length(split_files),
  "\n"
)

cat(
  "Mapper output pairs:",
  length(pairs),
  "\n"
)

cat(
  "Inverted index entries:",
  nrow(idx),
  "\n"
)

cat(
  "AND query Elizabeth + Darcy:",
  length(both),
  "matching lines\n"
)

cat(
  "Top book for 'navy captain':",
  names(ranking)[1],
  "\n"
)

cat("\nGenerated graph:\n")
cat("1. plots/exp14_tfidf_book_ranking.png\n")

cat("\nAll five Hadoop Streaming tasks have been executed.\n")
```

## OUTPUT

### 1. Preparing the input file and input splits

```text
[1] Input file: 62279 non-empty lines, 4.43 MB

  EMM   MAP   NOA   PAP   PER   SAS
13683 13410 6659 10721 7210 10596

Input splits:

         split       lines
1 split_01.txt   14495
2 split_02.txt   14219
3 split_03.txt   14105
4 split_04.txt   14170
5 split_05.txt    5290
```

The six novels processed were:

| Code | Novel | Non-empty lines |
|---|---|---:|
| EMM | Emma | 13,683 |
| MAP | Mansfield Park | 13,410 |
| NOA | Northanger Abbey | 6,659 |
| PAP | Pride & Prejudice | 10,721 |
| PER | Persuasion | 7,210 |
| SAS | Sense & Sensibility | 10,596 |
| **Total** | **Six novels** | **62,279** |

### 2. Mapper and reducer scripts

```text
[2] mapper.R and [3] reducer.R written to output/exp14_job

[4] Map phase: 5 mappers emitted 320751 pairs

Sample mapper output:

"sense    SAS:1"
"sensibility    SAS:1"
"jane    SAS:3"
"austen    SAS:3"
"chapter    SAS:10"

Shuffle-sort done; reduce phase wrote 13548 index entries.
```

### 3. Most frequent words in the inverted index

| Word | Document frequency | Total frequency |
|---|---:|---:|
| mrs | 6 | 2,448 |
| will | 6 | 2,239 |
| must | 6 | 2,085 |
| said | 6 | 2,043 |
| much | 6 | 1,937 |
| one | 6 | 1,896 |
| miss | 6 | 1,860 |
| well | 6 | 1,525 |

### 4. Single-word and AND search queries

**Single-word query – "pride":**

```text
word       df    total
pride      6     116

TF:
EMM=18, MAP=11, NOA=14, PAP=48, PER=17, SAS=8
```

**Two-word AND query – "elizabeth darcy":**

```text
AND query 'elizabeth darcy':
lines containing both words = 24

Sample matching lines:

PAP:343  -> Mr. Bingley followed his advice. Mr. Darcy walked off; and Elizabeth

PAP:850  -> "Mr. Darcy is all politeness," said Elizabeth, smiling.

PAP:1489 -> Mr. Darcy with a very expressive smile. Elizabeth, for the sake of
```

### 5. TF-IDF book ranking

Query: `navy captain`

| Rank | Book code | TF-IDF score |
|---:|---|---:|
| 1 | PER | 64.25 |
| 2 | NOA | 5.11 |
| 3 | MAP | 4.89 |
| 4 | PAP | 0.73 |
| 5 | SAS | 0.69 |
| 6 | EMM | 0.55 |

The book with the highest TF-IDF score for the query "navy captain" was **Persuasion (PER)**.

### 6. Hadoop cluster command

```text
hdfs dfs -put austen_input.txt /user/student/austen/

hadoop jar $HADOOP_HOME/share/hadoop/tools/lib/hadoop-streaming-*.jar \
  -files mapper.R,reducer.R,stopwords.txt \
  -input /user/student/austen/austen_input.txt \
  -output /user/student/austen_index \
  -mapper "Rscript mapper.R stopwords.txt" \
  -reducer "Rscript reducer.R"
```

## GRAPHICAL OUTPUT

### Figure 14.1 – TF-IDF Ranking of Jane Austen's Novels

![Experiment 14 – TF-IDF Book Ranking](../plots/exp14_tfidf_book_ranking.png)

The bar graph compares the six novels using their TF-IDF scores for the query "navy captain". Persuasion receives the highest score, followed by Northanger Abbey and Mansfield Park. The graph illustrates how the inverted index supports document ranking for a search query.

## CONCEPT EXPLANATION

**1. Hadoop Streaming:** Hadoop Streaming is a Hadoop utility that allows mapper and reducer programs written in languages such as R to process data through standard input and standard output.

**2. Inverted index:** An inverted index maps each word to the documents and locations where the word appears. It supports efficient searching without reading every document for each query.

**3. Input splitting:** Large input files are divided into smaller blocks or splits. Each split can be processed independently by a mapper.

**4. Mapper:** The mapper reads each input line, converts text to lowercase, removes punctuation and stop words, and emits a word followed by its book and line identifier.

**5. Stop words:** Stop words are common words such as "the", "is" and "and". Removing them reduces unnecessary index entries and focuses the index on more informative words.

**6. Key-value pairs:** The mapper generates intermediate records in the format `word<TAB>book:line`. The word is the key, and its location is the value.

**7. Shuffle and sort:** The shuffle-sort phase groups and sorts mapper outputs by word key. This ensures that all records for the same word are consecutive before reduction.

**8. Reducer:** The reducer processes consecutive equal keys and constructs the posting list for each word. It also calculates document frequency and total frequency.

**9. Posting list:** A posting list stores the locations where a particular word occurs. In this experiment, each posting contains a book code and a line number.

**10. Document frequency:** Document frequency measures the number of distinct documents containing a word. It helps measure how widely a word appears across the novels.

**11. Term frequency:** Term frequency measures how often a word appears in a particular document. It is used as one part of the TF-IDF ranking calculation.

**12. AND query:** An AND query returns locations or documents containing both search terms. The `intersect()` function was used to find lines containing both "elizabeth" and "darcy".

**13. TF-IDF:** Term Frequency–Inverse Document Frequency is a ranking technique that combines how often a term occurs in a document with how rare it is across the document collection.

**14. Inverse document frequency:** Inverse document frequency is calculated as the logarithm of the number of documents divided by the document frequency. It gives greater importance to terms that appear in fewer documents.

**15. system2():** The `system2()` function runs external programs from R. It was used to execute the mapper and reducer scripts as separate processes.

**16. Standard input and standard output:** The mapper receives its input through standard input and writes intermediate records to standard output. The reducer receives sorted records and writes the final index to standard output. This is the interface used by Hadoop Streaming.

## RESULT

The six Jane Austen novels were processed successfully, producing an input file containing 62,279 non-empty lines and approximately 4.43 MB of text. The file was divided into five 1 MB input splits.

The `mapper.R` and `reducer.R` scripts were generated and executed through R using `system2()`. The mapper emitted 320,751 intermediate word–location pairs, and the reducer produced an inverted index containing 13,548 word entries with document frequencies and posting lists.

The single-word query "pride" returned a document frequency of 6 and a total frequency of 116. The AND query "elizabeth darcy" identified 24 matching lines. TF-IDF ranking for the query "navy captain" ranked Persuasion first with a score of 64.25.

The Hadoop Streaming command for running the same mapper and reducer scripts on a cluster was also generated successfully. The TF-IDF ranking graph was saved in the plots folder.

Thus, Hadoop Streaming-compatible mapper and reducer scripts, inverted-index construction, search queries and TF-IDF document ranking were successfully implemented and tested using R.