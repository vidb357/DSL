# DS LAB-6A

# Load libraries
library(caTools)
library(ggplot2)

# Step 1: Read dataset
customer_churn <- read.csv("C:\\Users\\Dell\\Downloads\\WA_Fn-UseC_-Telco-Customer-Churn.csv")

# Step 2: Convert to numeric
customer_churn$tenure <- as.numeric(customer_churn$tenure)
customer_churn$MonthlyCharges <- as.numeric(customer_churn$MonthlyCharges)
customer_churn$TotalCharges <- suppressWarnings(as.numeric(customer_churn$TotalCharges))

# Step 3: Sampling (80-20 split)
set.seed(123)
split <- sample.split(customer_churn$Churn, SplitRatio = 0.8)
train <- subset(customer_churn, split == TRUE)
test  <- subset(customer_churn, split == FALSE)

# Step 4: Covariance & Correlation
cat("Covariance:", cov(train$tenure, train$MonthlyCharges, use = "complete.obs"), "\n")
cat("Correlation:", cor(train$tenure, train$MonthlyCharges, use = "complete.obs"), "\n")

# Step 5: Standard Deviation
cat("SD Tenure:", sd(train$tenure, na.rm=TRUE), "\n")
cat("SD MonthlyCharges:", sd(train$MonthlyCharges, na.rm=TRUE), "\n")

# Step 6: Linear Regression
model <- lm(MonthlyCharges ~ tenure, data = train)
summary(model)

# Step 7: Prediction
pred <- predict(model, newdata = test)

# Step 8: Visualization
ggplot(train, aes(x = tenure, y = MonthlyCharges)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", col = "red") +
  ggtitle("Linear Regression: Tenure vs Monthly Charges")

# Step 9: Model Fit
r2 <- summary(model)$r.squared
cat("R-squared:", r2, "\n")
if(r2 > 0.5){
  cat("Model fits reasonably well.\n")
} else {
  cat("Model is weak (underfitting).\n")
}

# Step 10: Relation between variables
coef_val <- coef(model)
cat("Intercept:", coef_val[1], " | Slope:", coef_val[2], "\n")
if(coef_val[2] > 0){
  cat("As tenure increases, Monthly Charges also increase.\n")
} else {
  cat("As tenure increases, Monthly Charges decrease.\n")
}



