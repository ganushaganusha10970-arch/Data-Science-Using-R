
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# EXPERIMENT 11 - READING DATA, NESTED LISTS AND S3 CLASS FOR DATA QUALITY
#
# Data: readr example files, sw_people and sw_planets
# ============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(repurrrsive)
})

cat("EXPERIMENT 11 - Reading Data into R, Nested Lists and an S3 Class\n")
cat("=================================================================\n\n")

dir.create("output", showWarnings = FALSE)
dir.create("plots", showWarnings = FALSE)


# ============================================================================
# STEP 1: READ FILES WITH DIFFERENT DATA LAYOUTS
# ============================================================================

cat("[1] Example files shipped with readr:\n")
print(readr_example())


# ---- (a) Fixed-width sample file ----

fwf <- read.fwf(
  readr_example("fwf-sample.txt"),
  widths = c(20, 10, 12),
  col.names = c("name", "state", "code"),
  strip.white = TRUE
)

cat("\n(a) fwf-sample.txt:\n")
print(fwf)


# ---- (b) EPA 1978 fixed-width vehicle file ----

epa_lines <- readLines(readr_example("epa78.txt"))

cat("\n(b) epa78.txt: line lengths:\n")
print(unique(nchar(epa_lines)))

cat("First two lines:\n")
writeLines(epa_lines[1:2])

epa <- read.fwf(
  readr_example("epa78.txt"),
  widths = c(37, 2, 4, 3, 6, 3, 5, 3, 5, 3, -8, 21, 8),
  col.names = c(
    "model",
    "class",
    paste0(c("pass", "lugg"), rep(1:4, each = 2)),
    "model_again",
    "record_id"
  ),
  strip.white = TRUE,
  colClasses = c(
    "character",
    "integer",
    rep("integer", 8),
    "character",
    "character"
  )
)

# Extract manufacturer code and identify manufacturer header rows
epa$maker_code <- substr(epa$record_id, 3, 5)

is_maker <- as.integer(substr(epa$record_id, 6, 8)) < 50

makers <- setNames(
  epa$model[is_maker],
  epa$maker_code[is_maker]
)

epa$maker <- makers[epa$maker_code]

# Keep actual vehicle records
cars <- epa[!is_maker & !is.na(epa$class), ]

# Calculate maximum passenger + luggage volume
cars$max_volume <- apply(
  cars[, paste0("pass", 1:4)] +
    cars[, paste0("lugg", 1:4)],
  1,
  function(v) {
    if (all(is.na(v))) NA else max(v, na.rm = TRUE)
  }
)

cat(
  "\nModel name repeated correctly on every line:",
  all(epa$model == epa$model_again),
  "\n"
)

cat(
  "Car lines:", nrow(cars),
  "| maker header lines:", sum(is_maker), "\n"
)

print(
  cars[, c(
    "maker", "model", "class",
    "pass1", "lugg1", "pass2", "lugg2", "max_volume"
  )],
  row.names = FALSE
)

size_names <- c(
  "two-seater", "minicompact", "subcompact",
  "compact", "mid-size", "large",
  "small wagon", "mid-size wagon", "large wagon"
)

vc <- cars[!is.na(cars$max_volume), ]

vol_by_class <- data.frame(
  class = sort(unique(vc$class)),
  size_class = size_names[sort(unique(vc$class))],
  models = as.vector(table(vc$class)),
  min_volume = as.vector(tapply(vc$max_volume, vc$class, min)),
  max_volume = as.vector(tapply(vc$max_volume, vc$class, max))
)

cat("\nEPA size class and largest interior volume:\n")
print(vol_by_class, row.names = FALSE)


# ---- (c) challenge.csv: demonstrate incorrect type guessing ----

f_ch <- readr_example("challenge.csv")

first1000 <- read.csv(
  f_ch,
  nrows = 1000,
  colClasses = "character"
)

guess <- sapply(first1000, guess_parser)

cat(
  "\n(c) challenge.csv: types guessed from first 1000 rows:\n"
)
print(guess)

# Intentionally demonstrate the incorrect logical guess
bad <- suppressWarnings(
  read_csv(
    f_ch,
    col_types = cols(
      x = col_double(),
      y = col_logical()
    )
  )
)

cat(
  "\nReading with guessed types gives",
  nrow(problems(bad)),
  "parsing problems. First three:\n"
)

print(as.data.frame(head(problems(bad), 3)))

cat(
  "Non-missing y values after incorrect read:",
  sum(!is.na(bad$y)),
  "of", nrow(bad), "\n"
)

# Correct read using explicit column types
good <- read_csv(
  f_ch,
  col_types = cols(
    x = col_double(),
    y = col_date()
  )
)

cat(
  "\nFix 1 (readr with explicit col_types): problems =",
  nrow(problems(good)),
  "| y class =",
  class(good$y),
  "| non-missing y =",
  sum(!is.na(good$y)),
  "\n"
)

# Correct read using base R
ch <- read.table(
  f_ch,
  sep = ",",
  skip = 1,
  col.names = c("x", "y"),
  na.strings = "NA",
  colClasses = c("numeric", "Date")
)

cat("\nFix 2 (base R read.table):\n")
str(ch)

cat(
  "Both fixes agree:",
  isTRUE(
    all.equal(
      as.data.frame(good),
      ch,
      check.attributes = FALSE
    )
  ),
  "\n"
)


# ---- (d) Read and parse a web-server log file ----

log_lines <- readLines(readr_example("example.log"))

pat <- paste0(
  '^(\\S+) \\S+ (\\S+) \\[([^]]+)\\] ',
  '"(\\S+) (\\S+) [^"]*" (\\d{3}) (\\d+)$'
)

m <- regmatches(
  log_lines,
  regexec(pat, log_lines)
)

web_log <- as.data.frame(
  do.call(
    rbind,
    lapply(m, `[`, -1)
  )
)

names(web_log) <- c(
  "ip", "user", "time", "method",
  "path", "status", "bytes"
)

web_log$time <- as.POSIXct(
  web_log$time,
  format = "%d/%b/%Y:%H:%M:%S %z",
  tz = "UTC"
)

web_log$status <- as.integer(web_log$status)
web_log$bytes <- as.integer(web_log$bytes)

cat("\n(d) Web-server log parsed using readLines() and regex:\n")
print(web_log)


# ============================================================================
# STEP 2: FLATTEN NESTED STAR WARS LISTS
# ============================================================================

cat("\n\n[2] NESTED STAR WARS DATA\n")

cat(
  "sw_people:", length(sw_people), "people\n",
  "sw_planets:", length(sw_planets), "planets\n"
)

cat("\nField lengths for Luke Skywalker:\n")
print(lengths(sw_people[[1]]))


# Convert numeric text into valid numeric values
to_num <- function(s) {
  s[s %in% c("unknown", "n/a", "none", "")] <- NA
  as.numeric(gsub(",", "", s))
}


# Extract a named field from each nested person list
field <- function(lst, name) {
  vapply(
    lst,
    function(p) p[[name]],
    character(1)
  )
}


# Flatten people data
people <- data.frame(
  name = field(sw_people, "name"),
  height = to_num(field(sw_people, "height")),
  mass = to_num(field(sw_people, "mass")),
  gender = field(sw_people, "gender"),
  homeworld = field(sw_people, "homeworld"),
  n_films = vapply(
    sw_people,
    function(p) length(p$films),
    integer(1)
  ),
  n_vehicles = vapply(
    sw_people,
    function(p) length(p$vehicles),
    integer(1)
  ),
  stringsAsFactors = FALSE
)

jabba <- which(people$name == "Jabba Desilijic Tiure")

cat(
  "\nJabba's original mass:",
  dQuote(sw_people[[jabba]]$mass, FALSE),
  "-> converted mass:",
  people$mass[jabba],
  "\n"
)

cat(
  "Unknown masses converted to NA:",
  sum(is.na(people$mass)),
  "\n"
)


# Flatten planet data using lapply() and do.call()
planet_rows <- lapply(
  sw_planets,
  function(p) {
    data.frame(
      planet = p$name,
      planet_url = p$url,
      climate = p$climate,
      population = to_num(p$population),
      diameter = to_num(p$diameter),
      n_residents = length(p$residents),
      stringsAsFactors = FALSE
    )
  }
)

planets <- do.call(rbind, planet_rows)

cat(
  "Planets flattened using lapply() and do.call():",
  nrow(planets),
  "rows\n"
)


# Calculate BMI using mapply()
bmi <- mapply(
  function(h, m) {
    if (is.na(h) || is.na(m)) {
      NA
    } else {
      m / (h / 100)^2
    }
  },
  people$height,
  people$mass
)

people$bmi <- round(bmi, 1)

cat("\nThree highest BMI values:\n")

print(
  head(
    people[
      order(-people$bmi),
      c("name", "height", "mass", "bmi")
    ],
    3
  ),
  row.names = FALSE
)


# ============================================================================
# STEP 3: MERGE, SUMMARISE AND RESHAPE DATA
# ============================================================================

cat("\n\n[3] MERGING AND RESHAPING DATA\n")

# Merge each person with their home planet
sw <- merge(
  people,
  planets,
  by.x = "homeworld",
  by.y = "planet_url",
  all.x = TRUE
)

sw$homeworld <- NULL

cat(
  "Merged data:", nrow(sw), "rows and",
  ncol(sw), "columns\n"
)

cat("\nFirst five merged records:\n")

print(
  head(
    sw[
      order(sw$name),
      c("name", "planet", "climate", "height", "mass")
    ],
    5
  ),
  row.names = FALSE
)


# Count people per home planet
cat("\nPeople per home planet (top five):\n")

print(
  head(
    sort(table(sw$planet), decreasing = TRUE),
    5
  )
)


# Aggregate mean height and mass by gender
cat("\nMean height and mass by gender using aggregate():\n")

print(
  aggregate(
    cbind(height, mass) ~ gender,
    data = sw,
    FUN = function(v) round(mean(v), 1)
  )
)


# Split-apply-combine: tallest person on busy planets
cat("\nTallest person on each busy planet:\n")

busy <- names(
  which(table(sw$planet) >= 3)
)

busy_data <- sw[sw$planet %in% busy, ]

tallest <- do.call(
  rbind,
  lapply(
    split(busy_data, busy_data$planet),
    function(d) {
      d[
        which.max(d$height),
        c("planet", "name", "height")
      ]
    }
  )
)

print(tallest, row.names = FALSE)


# Convert data from wide to long format
long <- reshape(
  people[1:3, c("name", "height", "mass", "bmi")],
  direction = "long",
  varying = c("height", "mass", "bmi"),
  v.names = "value",
  timevar = "measure",
  times = c("height", "mass", "bmi"),
  idvar = "name"
)

cat("\nLong format:\n")
print(
  long[order(long$name), ],
  row.names = FALSE
)


# Convert data back to wide format
wide <- reshape(
  long,
  direction = "wide",
  idvar = "name",
  timevar = "measure"
)

cat("\nBack to wide format:\n")
print(wide, row.names = FALSE)


# ============================================================================
# STEP 4: CREATE AN S3 CLASS FOR DATA QUALITY REPORTS
# ============================================================================

cat("\n\n[4] S3 CLASS: dqreport\n")


# Constructor
new_dqreport <- function(x = list()) {
  stopifnot(is.list(x))
  structure(x, class = "dqreport")
}


# Validator
validate_dqreport <- function(r) {
  
  need <- c("dataset", "n_rows", "columns")
  
  if (!all(need %in% names(r))) {
    stop(
      "dqreport needs: ",
      paste(need, collapse = ", ")
    )
  }
  
  if (!is.data.frame(r$columns) || r$n_rows < 0) {
    stop("Invalid dqreport")
  }
  
  if (any(
    r$columns$pct_missing < 0 |
    r$columns$pct_missing > 100
  )) {
    stop("pct_missing out of range")
  }
  
  r
}


# Generic function
dq <- function(x, ...) {
  UseMethod("dq")
}


# Default method
dq.default <- function(x, ...) {
  stop(
    "dq() needs a data frame, not a ",
    class(x)[1]
  )
}


# Data-frame method
dq.data.frame <- function(
    x,
    name = deparse(substitute(x)),
    ...
) {
  
  cols <- data.frame(
    column = names(x),
    type = vapply(
      x,
      function(v) class(v)[1],
      character(1)
    ),
    n_missing = vapply(
      x,
      function(v) sum(is.na(v)),
      integer(1)
    ),
    n_unique = vapply(
      x,
      function(v) length(unique(v)),
      integer(1)
    ),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
  
  cols$pct_missing <- round(
    100 * cols$n_missing / max(nrow(x), 1),
    1
  )
  
  validate_dqreport(
    new_dqreport(
      list(
        dataset = name,
        n_rows = nrow(x),
        columns = cols,
        duplicate_rows = sum(duplicated(x))
      )
    )
  )
}


# Print method
print.dqreport <- function(x, ...) {
  
  cat(
    sprintf(
      "<dqreport> %s: %d rows x %d columns, %d duplicate rows, %.1f%% cells missing\n",
      x$dataset,
      x$n_rows,
      nrow(x$columns),
      x$duplicate_rows,
      100 * sum(x$columns$n_missing) /
        max(x$n_rows * nrow(x$columns), 1)
    )
  )
  
  invisible(x)
}


# Summary method
summary.dqreport <- function(object, ...) {
  
  cat(
    "Data quality summary for",
    object$dataset,
    "\n"
  )
  
  print(object$columns, row.names = FALSE)
  
  worst <- object$columns[
    which.max(object$columns$pct_missing),
  ]
  
  cat(
    "Column with most missing values:",
    worst$column,
    sprintf(
      "(%.1f%%)\n",
      worst$pct_missing
    )
  )
  
  invisible(object)
}


# Plot method
plot.dqreport <- function(x, ...) {
  
  pm <- setNames(
    x$columns$pct_missing,
    x$columns$column
  )
  
  barplot(
    pm,
    las = 2,
    col = ifelse(
      pm > 20,
      "firebrick",
      ifelse(pm > 0, "orange", "grey70")
    ),
    ylab = "% missing",
    ylim = c(0, 100),
    main = paste("Missing values -", x$dataset),
    ...
  )
  
  abline(h = 20, lty = 2)
}


# Apply the S3 class to all datasets
cat("\nApplying dqreport to all datasets:\n")

datasets <- list(
  fwf_sample = fwf,
  epa78 = cars,
  challenge = ch,
  web_log = web_log,
  sw_people = people,
  sw_planets = planets,
  sw_merged = sw
)

reports <- Map(
  function(d, n) dq(d, name = n),
  datasets,
  names(datasets)
)

invisible(lapply(reports, print))


# Summary of merged data
cat("\nSummary of merged Star Wars data:\n")
summary(reports$sw_merged)


# Show S3 method dispatch
cat(
  "\nMethod dispatch: class =",
  class(reports$sw_merged),
  "| methods:",
  paste(
    sub(
      "\\.dqreport$",
      "",
      as.character(methods(class = "dqreport"))
    ),
    collapse = ", "
  ),
  "\n"
)


# Test default method
res <- tryCatch(
  dq(1:10),
  error = function(e) conditionMessage(e)
)

cat("\ndq(1:10) goes to dq.default:\n")
cat(res, "\n")


# Test validator
res <- tryCatch(
  validate_dqreport(
    new_dqreport(list(dataset = "x"))
  ),
  error = function(e) conditionMessage(e)
)

cat(
  "Validator rejects an incomplete object:",
  res,
  "\n"
)


# Save two data-quality plots in high resolution
png(
  "plots/exp11_data_quality.png",
  width = 2000,
  height = 1200,
  res = 180
)

par(
  mfrow = c(1, 2),
  mar = c(7, 4, 3, 1)
)

plot(reports$sw_merged)
plot(reports$epa78)

dev.off()


# Display the same two plots in RStudio
par(
  mfrow = c(1, 2),
  mar = c(7, 4, 3, 1)
)

plot(reports$sw_merged)
plot(reports$epa78)

par(
  mfrow = c(1, 1),
  mar = c(5, 4, 4, 2) + 0.1
)


# ============================================================================
# STEP 5: COMPARE RDS AND CSV STORAGE
# ============================================================================

cat("\n\n[5] RDS VERSUS CSV STORAGE\n")

# Create a larger dataset for file and load-time comparison
big <- sw[
  rep(seq_len(nrow(sw)), 200),
]

csv_file <- "output/exp11_sw_merged.csv"
rds_file <- "output/exp11_sw_merged.rds"

# Save in CSV and RDS formats
write.csv(
  big,
  csv_file,
  row.names = FALSE
)

saveRDS(
  big,
  rds_file
)


# Measure CSV loading time
t_csv <- system.time(
  for (i in 1:10) {
    back_csv <- read.csv(csv_file)
  }
)["elapsed"] / 10


# Measure RDS loading time
t_rds <- system.time(
  for (i in 1:10) {
    back_rds <- readRDS(rds_file)
  }
)["elapsed"] / 10


# Compare size, loading time and data type preservation
cmp <- data.frame(
  format = c("CSV", "RDS"),
  size_KB = round(
    file.size(c(csv_file, rds_file)) / 1024,
    1
  ),
  load_ms = round(
    1000 * c(t_csv, t_rds),
    1
  ),
  types_kept = c(
    identical(
      sapply(back_csv, class),
      sapply(big, class)
    ),
    identical(back_rds, big)
  )
)

cat(
  "\nSaving",
  nrow(big),
  "rows of the merged table:\n"
)

print(cmp, row.names = FALSE)


# Save and reload all data-quality reports
saveRDS(
  reports,
  "output/exp11_dqreports.rds"
)

again <- readRDS(
  "output/exp11_dqreports.rds"
)

cat(
  "\nReports reloaded with readRDS keep their class:",
  class(again$epa78),
  "\n"
)

print(again$epa78)


# ============================================================================
# FINAL SUMMARY
# ============================================================================

cat("\n============================================================\n")
cat("EXPERIMENT 11 COMPLETED SUCCESSFULLY\n")
cat("============================================================\n")

cat("\nGenerated output files:\n")
cat("1. output/exp11_sw_merged.csv\n")
cat("2. output/exp11_sw_merged.rds\n")
cat("3. output/exp11_dqreports.rds\n")
cat("4. plots/exp11_data_quality.png\n")

cat("\nAll five experiment tasks have been executed.\n")
