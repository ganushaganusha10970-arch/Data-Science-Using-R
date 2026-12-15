
# EXPERIMENT 5: INTRODUCTION TO NoSQL - MONGODB WITH R

# 1. Install and load package
if (!requireNamespace("mongolite", quietly = TRUE)) {
  install.packages("mongolite")
}
library(mongolite)

# 2. Try to start MongoDB automatically on Windows
suppressWarnings(
  try(system("net start MongoDB", intern = TRUE), silent = TRUE)
)
Sys.sleep(3)

# 3. Connect to MongoDB
col <- mongo(
  collection = "students",
  db = "college",
  url = "mongodb://localhost:27017"
)

# Verify connection
connection <- tryCatch(col$count(), error = function(e) NA)

if (is.na(connection)) {
  stop(
    "MongoDB Server is not available. Install MongoDB Community Server and start its service."
  )
}

# 4. Remove previous sample records only
col$remove('{"roll":{"$in":[101,102,103,104,105,106]}}')

# 5. CREATE - Insert student documents
students <- list(
  '{"roll":101,"name":"Asha","dept":"CSE","attendance":92,"marks":81,"skills":["R","SQL"]}',
  '{"roll":102,"name":"Bala","dept":"IT","attendance":78,"marks":55,"skills":["Python"]}',
  '{"roll":103,"name":"Charan","dept":"CSE","attendance":85,"marks":68,"skills":["R","Python"]}',
  '{"roll":104,"name":"Divya","dept":"ECE","attendance":60,"marks":32,"skills":["SQL"]}',
  '{"roll":105,"name":"Eswar","dept":"IT","attendance":95,"marks":90,"skills":["R","SQL","Python"]}'
)

for (student in students) {
  col$insert(student)
}

col$insert(data.frame(
  roll = 106, name = "Farah", dept = "CSE",
  attendance = 70, marks = 47
))

cat("\nDocuments inserted:", col$count(), "\n")

# 6. READ - CSE students
cat("\nCSE students:\n")
print(col$find(
  '{"dept":"CSE"}',
  fields = '{"_id":0,"name":1,"marks":1}'
))

# 7. Retrieve and sort students with marks >= 60
cat("\nStudents with marks >= 60:\n")
print(col$find(
  '{"marks":{"$gte":60}}',
  sort = '{"marks":-1}',
  fields = '{"_id":0,"name":1,"dept":1,"marks":1}'
))

# 8. Count students who know R
cat("\nStudents who know R:", col$count('{"skills":"R"}'), "\n")

# 9. UPDATE - Change Divya's marks
col$update(
  '{"name":"Divya"}',
  '{"$set":{"marks":40}}'
)

cat("\nUpdated Divya's marks:\n")
print(col$find(
  '{"name":"Divya"}',
  fields = '{"_id":0,"name":1,"marks":1}'
))

# 10. AGGREGATION - Department-wise average
pipeline <- paste0(
  '[{"$group":{"_id":"$dept",',
  '"avg_marks":{"$avg":"$marks"},',
  '"students":{"$sum":1}}},',
  '{"$sort":{"_id":1}}]'
)

cat("\nDepartment-wise average marks:\n")
print(col$aggregate(pipeline))

# 11. DELETE - Remove students with marks below 45
col$remove('{"marks":{"$lt":45}}')

cat("\nDocuments after deletion:", col$count(), "\n")

# 12. Analyse remaining records in R
all_students <- col$find(
  fields = '{"_id":0,"name":1,"marks":1}'
)

cat("\nRemaining student records:\n")
print(all_students)

cat("\nAverage marks:",
    round(mean(all_students$marks), 2), "\n")

cat("\nEXPERIMENT 5 COMPLETED.\n")
