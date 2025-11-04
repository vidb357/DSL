install.packages("ggplot2")
library(ggplot2)

data <- read.csv("C:/Users/Dell/Downloads/diabetes.csv")


par(mfrow=c(3,3))   

boxplot(data$Pregnancies, main="Pregnancies", col="lightblue")
boxplot(data$Glucose, main="Glucose", col="lightgreen")
boxplot(data$BloodPressure, main="Blood Pressure", col="lightpink")
boxplot(data$SkinThickness, main="Skin Thickness", col="lightyellow")
boxplot(data$Insulin, main="Insulin", col="lightgray")
boxplot(data$BMI, main="BMI", col="lightcoral")
boxplot(data$DiabetesPedigreeFunction, main="DPF", col="lightcyan")
boxplot(data$Age, main="Age", col="lightgoldenrod")

par(mfrow=c(1,1))   # reset

#(scatter plots)

install.packages("ggplot2")
library(ggplot2)


data <- read.csv("C:/Users/Dell/Downloads/diabetes.csv")

par(mfrow=c(1,2))   # 1 row × 2 columns

plot(data$Glucose, data$BMI,
     xlab="Glucose", ylab="BMI",
     main="Glucose vs BMI",
     col="blue", pch=19)

plot(data$Age, data$Insulin,
     xlab="Age", ylab="Insulin",
     main="Age vs Insulin",
     col="red", pch=19)

par(mfrow=c(1,1))   # reset
