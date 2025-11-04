
install.packages("corrplot")


library(corrplot)

#a

data <- read.csv("C:\\Users\\Dell\\Downloads\\diabetes.csv")

numeric_data <- data[sapply(data, is.numeric)]


cor_matrix <- cor(numeric_data)

corrplot(cor_matrix, method = "square", tl.cex = 0.8)
