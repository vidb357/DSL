data(iris)

# SUBSET
# Example 1: Select only rows where Species is "setosa"
setosa_data <- subset(iris, Species == "setosa")
cat("Subset - Only Setosa Species:\n")
print(head(setosa_data))

# Example 2: Select rows where Sepal.Length > 5 and only specific columns
long_sepals <- subset(iris, Sepal.Length > 5, select = c(Sepal.Length, Species))
cat("\nSubset - Sepal.Length > 5 (Selected Columns):\n")
print(head(long_sepals))

#using aggregate

# Mean Sepal.Length by Species
mean_sepal <- aggregate(Sepal.Length ~ Species, data = iris, FUN = mean)
cat("\nMean Sepal.Length by Species:\n")
print(mean_sepal)

# Sum Sepal.Length by Species
sum_sepal <- aggregate(Sepal.Length ~ Species, data = iris, FUN = sum)
cat("\nSum of Sepal.Length by Species:\n")
print(sum_sepal)

# Min Sepal.Length by Species
min_sepal <- aggregate(Sepal.Length ~ Species, data = iris, FUN = min)
cat("\nMinimum Sepal.Length by Species:\n")
print(min_sepal)

# Max Sepal.Length by Species
max_sepal <- aggregate(Sepal.Length ~ Species, data = iris, FUN = max)
cat("\nMaximum Sepal.Length by Species:\n")
print(max_sepal)

# Standard deviation Sepal.Length by Species
sd_sepal <- aggregate(Sepal.Length ~ Species, data = iris, FUN = sd)
cat("\nStandard Deviation of Sepal.Length by Species:\n")
print(sd_sepal)

# Median Sepal.Length by Species
median_sepal <- aggregate(Sepal.Length ~ Species, data = iris, FUN = median)
cat("\nMedian Sepal.Length by Species:\n")
print(median_sepal)


multi_fun <- aggregate(. ~ Species, data = iris, 
                       FUN = function(x) c(mean=mean(x), sum=sum(x)))
cat("\nMultiple aggregate functions for all numeric columns:\n")
print(multi_fun)

#aggregate after subset

# Example: Mean Sepal.Length for Setosa only
mean_setosa <- aggregate(Sepal.Length ~ Species, data = setosa_data, FUN = mean)
cat("\nMean Sepal.Length for Setosa only:\n")
print(mean_setosa)

