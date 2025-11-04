file1 <- "C:/Users/Dell/Downloads/diabetes.csv"
file2 <- "C:/Users/Dell/Downloads/netflix_titles.csv"
file3 <- "C:/Users/Dell/Downloads/test.txt"

# -------------------------------
# Reading CSV files
# -------------------------------
diabetes_data <- read.csv(file1, header = TRUE)
netflix_data  <- read.csv(file2, header = TRUE)

# Display first few rows
cat("---- Diabetes Data (Head) ----\n")
print(head(diabetes_data))

cat("\n---- Netflix Data (Head) ----\n")
print(head(netflix_data))

# -------------------------------
# Reading TXT file
# -------------------------------
txt_data <- readLines(file3)   # Line-by-line reading
cat("\n---- First 5 lines of TXT ----\n")
print(head(txt_data, 5))

# =====================================================
# SUBSET OPERATIONS
# =====================================================

cat("\n==== Subset: Diabetes Dataset ====\n")
# 1. Rows where Glucose > 120
high_glucose <- subset(diabetes_data, Glucose > 120)
print(head(high_glucose))

# 2. Select specific columns
glucose_insulin <- subset(diabetes_data, select = c(Glucose, Insulin, Outcome))
print(head(glucose_insulin))

# 3. Age > 40 & Diabetic
older_diabetic <- subset(diabetes_data, Age > 40 & Outcome == 1)
print(head(older_diabetic))

cat("\n==== Subset: Netflix Dataset ====\n")
# 1. Only Movies
movies <- subset(netflix_data, type == "Movie")
print(head(movies))

# 2. Shows released in India
india_shows <- subset(netflix_data, country == "India")
print(head(india_shows))

# 3. Specific columns
title_year_rating <- subset(netflix_data, select = c(title, release_year, rating))
print(head(title_year_rating))

cat("\n==== Subset: Text Data ====\n")
# 1. First 3 lines
first_three <- txt_data[1:3]
print(first_three)

# 2. Lines containing the word "line"
lines_with_line <- grep("line", txt_data, value = TRUE)
print(lines_with_line)

# 3. Remove first line
without_first <- txt_data[-1]
print(without_first)

# =====================================================
# AGGREGATE OPERATIONS
# =====================================================

cat("\n==== Aggregate: Diabetes Data ====\n")
# Mean Glucose by Outcome
glucose_by_outcome <- aggregate(Glucose ~ Outcome, diabetes_data, mean)
print(glucose_by_outcome)

# Average Age by Outcome
age_by_outcome <- aggregate(Age ~ Outcome, diabetes_data, mean)
print(age_by_outcome)

cat("\n==== Aggregate: Netflix Data ====\n")
# Count of shows by type
count_by_type <- aggregate(list(Count = netflix_data$type), by = list(Type = netflix_data$type), length)
print(count_by_type)

# Count of shows by country (top 5)
count_by_country <- aggregate(list(Count = netflix_data$show_id), by = list(Country = netflix_data$country), length)
count_by_country <- head(count_by_country[order(-count_by_country$Count), ], 5)
print(count_by_country)

cat("\n==== Done! ====\n")

# -------------------------------
# Writing datasets to another location
# -------------------------------
dir.create("D:/R_outputs", showWarnings = FALSE)

write.csv(diabetes_data, "D:/R_outputs/diabetes_copy.csv", row.names = FALSE)
write.csv(netflix_data,  "D:/R_outputs/netflix_copy.csv", row.names = FALSE)
writeLines(txt_data, "D:/R_outputs/sample_copy.txt")

