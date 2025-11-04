# Load dataset
data(iris)

# Step 1: Binary target: IsSetosa (1 = Setosa, 0 = Non-Setosa)
iris$IsSetosa <- ifelse(iris$Species == "setosa", 1, 0)

# Step 2: Logistic Regression (Petal.Length only for clarity)
model <- glm(IsSetosa ~ Petal.Length, data = iris, family = binomial)

# Step 3: Model summary (coefficients and fit)
summary(model)

# Step 4: Coefficients and Odds Ratio
cat("Intercept:", coef(model)[1], "\n")
cat("Petal.Length coefficient:", coef(model)[2], "\n")
cat("Odds Ratio:", exp(coef(model)), "\n")

# Step 5: Predictions
iris$predicted_prob <- predict(model, type = "response")
iris$predicted_class <- ifelse(iris$predicted_prob > 0.5, 1, 0)

# Step 6: Confusion Matrix and Accuracy
cat("Confusion Matrix:\n")
print(table(Predicted = iris$predicted_class, Actual = iris$IsSetosa))
accuracy <- mean(iris$predicted_class == iris$IsSetosa)
cat("Accuracy:", accuracy, "\n")

# Step 7: MAE and MSE
mae <- mean(abs(iris$IsSetosa - iris$predicted_prob))
mse <- mean((iris$IsSetosa - iris$predicted_prob)^2)
cat("MAE:", mae, "\n")
cat("MSE:", mse, "\n")

# Step 8: Model Fit Statement
if(accuracy >= 0.95 & mae < 0.1){
  cat("Model Fit: GOOD\n")
} else {
  cat("Model Fit: POOR\n")
}

# Step 9: Visualization with logistic curve and decision boundary
library(ggplot2)

# Generate sequence for smooth curve
x_vals <- seq(min(iris$Petal.Length), max(iris$Petal.Length), length.out = 200)
y_pred <- predict(model, newdata = data.frame(Petal.Length = x_vals), type = "response")

# Create data frame for logistic curve
curve_data <- data.frame(
  Petal.Length = x_vals,
  predicted_prob = y_pred
)

# Plot
ggplot(iris, aes(x = Petal.Length, y = IsSetosa, color = factor(IsSetosa))) +
  geom_point(size = 2) +
  geom_line(data = curve_data, aes(x = Petal.Length, y = predicted_prob), 
            color = "black", linewidth = 1) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "red") +  # decision boundary
  labs(title = "Logistic Regression: Petal Length vs Probability of Setosa",
       x = "Petal Length",
       y = "Predicted Probability",
       color = "Is Setosa") +
  theme_minimal()



