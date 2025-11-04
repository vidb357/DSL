library(readxl)
library(xml2)
library(dplyr)


excel_file <- "C:/Users/Dell/Downloads/kaggle_excel.xlsx"
excel_data <- read_excel(excel_file, sheet = 1)

cat("---- Excel Data (Head) ----\n")
print(head(excel_data))

# Subset Operations on Excel

cat("\n---- Subset Operations on Excel ----\n")

# 1. Select first 3 columns
subset_excel1 <- excel_data %>% select(1:3)
print(head(subset_excel1))

# 2. Filter rows where first column > 50 (adjust threshold)
first_col <- colnames(excel_data)[1]
subset_excel2 <- excel_data %>% filter(.data[[first_col]] > 50)
print(head(subset_excel2))

# 3. Select specific columns if they exist
cols_to_select <- intersect(c("AefWg", "Cleaned Data"), colnames(excel_data))
if (length(cols_to_select) > 0) {
  subset_excel3 <- excel_data %>% select(all_of(cols_to_select))
  print(head(subset_excel3))
}


# 2. Reading XML file

xml_file <- "C:/Users/Dell/Downloads/test.xml"
xml_data <- read_xml(xml_file)

cat("\n---- XML Root Node ----\n")
root <- xml_root(xml_data)
print(xml_name(root))

cat("\n---- XML Child Nodes ----\n")
print(xml_children(root))

cat("\n---- XML Text Content ----\n")
print(xml_text(xml_data))


# Subset Operations on XML

cat("\n---- Subset Operations on XML ----\n")

# Extract all <student> nodes
students <- xml_find_all(xml_data, ".//student")
cat("Number of students:", length(students), "\n")

# Extract names and ages
names <- xml_text(xml_find_all(xml_data, ".//student/name"))
ages  <- xml_text(xml_find_all(xml_data, ".//student/age"))

# Combine into a data frame
student_df <- data.frame(Name = names, Age = as.numeric(ages))
print(student_df)

# Example subset: Students older than 20
older_students <- subset(student_df, Age > 20)
cat("\nStudents older than 20:\n")
print(older_students)
