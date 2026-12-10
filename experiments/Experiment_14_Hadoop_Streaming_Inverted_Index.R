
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
