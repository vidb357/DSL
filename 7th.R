# ===============================
# MULTIPLE LINEAR REGRESSION: Graduate Admissions Dataset
# WITH MODEL EVALUATION AND VISUALIZATION
# ===============================

# Load Libraries
library(caTools)
library(ggplot2)
library(reshape2)  # For data reshaping

# Load Dataset (change path as per your system)
admit <- read.csv("C:\\Users\\Dell\\Downloads\\Admission_Predict.csv")

# Split Dataset (80% train, 20% test)
set.seed(123)
split <- sample.split(admit$Chance.of.Admit, SplitRatio = 0.8)
train <- subset(admit, split == TRUE)
test  <- subset(admit, split == FALSE)

# ===============================
# MODEL 1: Full Multiple Regression
model1 <- lm(Chance.of.Admit ~ GRE.Score + TOEFL.Score + University.Rating +
               SOP + LOR + CGPA + Research, data = train)
pred1 <- predict(model1, newdata = test)

# MODEL 2: Reduced Regression (CGPA + GRE.Score)
model2 <- lm(Chance.of.Admit ~ CGPA + GRE.Score, data = train)
pred2 <- predict(model2, newdata = test)

# MODEL 3: Simple Regression (CGPA only)
model3 <- lm(Chance.of.Admit ~ CGPA, data = train)
pred3 <- predict(model3, newdata = test)

# ===============================
# Combine Predictions into one Data Frame
compare_df <- data.frame(
  Actual = test$Chance.of.Admit,
  Model1 = pred1,
  Model2 = pred2,
  Model3 = pred3
)

# Reshape data for ggplot
compare_melt <- melt(compare_df, id.vars = "Actual",
                     variable.name = "Model", value.name = "Predicted")

# ===============================
# Visualization: Actual vs Predicted for all models
ggplot(compare_melt, aes(x = Actual, y = Predicted, color = Model)) +
  geom_point(alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "black") +
  labs(title = "Comparison of Multiple Linear Regression Models",
       x = "Actual Chance of Admit",
       y = "Predicted Chance of Admit") +
  theme_minimal() +
  scale_color_manual(values = c("red", "green", "blue"))

# ===============================
# Evaluate each model (MAE, MSE, RMSE)
residuals1 <- test$Chance.of.Admit - pred1
residuals2 <- test$Chance.of.Admit - pred2
residuals3 <- test$Chance.of.Admit - pred3

mae1 <- mean(abs(residuals1)); mse1 <- mean(residuals1^2); rmse1 <- sqrt(mse1)
mae2 <- mean(abs(residuals2)); mse2 <- mean(residuals2^2); rmse2 <- sqrt(mse2)
mae3 <- mean(abs(residuals3)); mse3 <- mean(residuals3^2); rmse3 <- sqrt(mse3)

cat("MODEL 1 - MAE:", mae1, "MSE:", mse1, "RMSE:", rmse1, "\n")
cat("MODEL 2 - MAE:", mae2, "MSE:", mse2, "RMSE:", rmse2, "\n")
cat("MODEL 3 - MAE:", mae3, "MSE:", mse3, "RMSE:", rmse3, "\n")

# ===============================
# Check Model Fit using R-squared
r1 <- summary(model1)$r.squared
r2 <- summary(model2)$r.squared
r3 <- summary(model3)$r.squared

cat("MODEL 1 R-squared:", r1, "\n")
cat("MODEL 2 R-squared:", r2, "\n")
cat("MODEL 3 R-squared:", r3, "\n")

# Print Fit Statements
if(r1 > 0.7){
  cat("MODEL 1 Fit: GOOD\n")
} else if(r1 < 0.4){
  cat("MODEL 1 Fit: UNDERFITTING\n")
} else {
  cat("MODEL 1 Fit: MODERATE\n")
}

if(r2 > 0.7){
  cat("MODEL 2 Fit: GOOD\n")
} else if(r2 < 0.4){
  cat("MODEL 2 Fit: UNDERFITTING\n")
} else {
  cat("MODEL 2 Fit: MODERATE\n")
}

if(r3 > 0.7){
  cat("MODEL 3 Fit: GOOD\n")
} else if(r3 < 0.4){
  cat("MODEL 3 Fit: UNDERFITTING\n")
} else {
  cat("MODEL 3 Fit: MODERATE\n")
}

# ===============================
# Interpretation
# - MODEL 1 considers all variables, should give highest accuracy.
# - MODEL 2 is reduced: only CGPA and GRE.Score, moderate accuracy.
# - MODEL 3 is simple: only CGPA, likely underfitting.
# - Visualization shows predicted vs actual points; dashed line = perfect prediction.

  
  