data(iris)


numeric_data <- iris[, 1:4]


cor_matrix <- cor(numeric_data)


install.packages("corrplot")
library(corrplot)


corrplot(cor_matrix, method = "color", type = "upper",
         tl.cex = 0.9, addCoef.col = "black",
         title = "Correlation Plot for Iris Dataset",
         mar = c(0,0,2,0))

