# EXPERIMENT 5 – INTRODUCTION TO NoSQL: MONGODB WITH R

## AIM
To understand NoSQL databases and perform Create, Read, Update, Delete and Aggregation operations on a MongoDB collection using R.

## QUESTION
A college stores student records as JSON documents in MongoDB. Perform database operations to insert, retrieve, update, delete and analyse student records using the `mongolite` package.

## ALGORITHM
1. Load the `mongolite` package and connect to the `college` database.
2. Insert six student documents into the `students` collection.
3. Retrieve CSE students and sort students based on marks.
4. Count students who know R.
5. Update Divya's marks using `$set`.
6. Calculate department-wise average marks using aggregation.
7. Delete students with marks below 45.
8. Retrieve the remaining records and calculate their average marks.

## PROGRAM DESCRIPTION
The program connects R to MongoDB using `mongo()`. It uses `insert()` to add student records, `find()` to retrieve data, `count()` to count documents, `update()` to modify marks, `aggregate()` to calculate department-wise averages and `remove()` to delete records.

The remaining documents are loaded into an R data frame for calculating the final average marks.

## OUTPUT

**1. Documents Inserted:** 6

**2. CSE Students**

| Name | Marks |
|---|---:|
| Asha | 81 |
| Charan | 68 |
| Farah | 47 |

**3. Students with Marks 60 or Above**

| Name | Department | Marks |
|---|---|---:|
| Eswar | IT | 90 |
| Asha | CSE | 81 |
| Charan | CSE | 68 |

**4. Students Knowing R:** 3

**5. Updated Marks of Divya:** 40

**6. Department-wise Average Marks**

| Department | Average Marks | Students |
|---|---:|---:|
| CSE | 65.33 | 3 |
| ECE | 40.00 | 1 |
| IT | 72.50 | 2 |

**7. Documents After Deletion:** 5

**8. Average Marks of Remaining Students:** 68.2

## CONCEPT
NoSQL databases store data in flexible document formats rather than fixed relational tables. MongoDB stores records as BSON documents inside collections. The `mongolite` package allows R to perform database operations such as insertion, retrieval, updating, deletion and aggregation.

## RESULT
Successfully connected R with MongoDB and performed CRUD and aggregation operations. Six student records were inserted, Divya's marks were updated, and one record was deleted. The final average marks of the remaining five students was **68.2**.