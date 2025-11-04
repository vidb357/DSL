data(mtcars)
data(cars)


get_mode <- function(v) {
  uniq_vals <- unique(v)
  uniq_vals[which.max(tabulate(match(v, uniq_vals)))]
}


# 1. MTcars Dataset

cat("===== mtcars Dataset =====\n")

# Structure of dataset
cat("\nStructure:\n")
str(mtcars)

# Summary statistics
cat("\nSummary:\n")
print(summary(mtcars))

# Quartiles for numeric columns
cat("\nQuartiles:\n")
print(apply(mtcars, 2, quantile))

# Mean for numeric columns
cat("\nMean:\n")
print(sapply(mtcars, mean))

# Median for numeric columns
cat("\nMedian:\n")
print(sapply(mtcars, median))

# Mode for numeric columns
cat("\nMode:\n")
print(sapply(mtcars, get_mode))

# 2. Cars Dataset

cat("\n===== cars Dataset =====\n")

# Structure of dataset
cat("\nStructure:\n")
str(cars)

# Summary statistics
cat("\nSummary:\n")
print(summary(cars))

# Quartiles for numeric columns
cat("\nQuartiles:\n")
print(apply(cars, 2, quantile))

# Mean for numeric columns
cat("\nMean:\n")
print(sapply(cars, mean))

# Median for numeric columns
cat("\nMedian:\n")
print(sapply(cars, median))

# Mode for numeric columns
cat("\nMode:\n")
print(sapply(cars, get_mode))
