data <- read.csv("C:/Users/Dell/Downloads/diabetes.csv")


find_outliers <- function(x) {
  return(boxplot.stats(x)$out)
}


par(mfrow=c(3,3)) 

numeric_cols <- c("Pregnancies","Glucose","BloodPressure","SkinThickness",
                  "Insulin","BMI","DiabetesPedigreeFunction","Age")

for(col in numeric_cols) {
  boxplot(data[[col]], main=col, col="lightblue")
}

par(mfrow=c(1,1)) 


for(col in numeric_cols) {
  cat("Outliers in", col, ":\n")
  print(find_outliers(data[[col]]))
  cat("\n")
}

