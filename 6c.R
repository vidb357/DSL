# Load necessary libraries
library(ggplot2)

# Step 1: Load the Kaggle dataset
admit <- read.csv("C:\\Users\\Dell\\Downloads\\Admission_Predict.csv")  # Update path accordingly

# Step 2: Inspect dataset
head(admit)
str(admit)

# Step 3: Convert 'Chance.of.Admit' to binary outcome
# Admit = 1 if Chance.of.Admit > 0.5, else 0
admit$Admit <- ifelse(admit$Chance.of.Admit > 0.5, 1, 0)

# Step 4: Logistic Regression Model
model <- glm(Admit ~ GRE.Score + TOEFL.Score + University.Rating + SOP + LOR + CGPA + Research,
             data = admit, family = binomial)

# Step 5: Model Summary
summary(model)

# Step 6: Coefficients and Odds Ratios
cat("Coefficients:\n")
print(coef(model))
cat("Odds Ratios:\n")
print(exp(coef(model)))

# Step 7: Predictions
admit$predicted_prob <- predict(model, type = "response")
admit$predicted_class <- ifelse(admit$predicted_prob > 0.5, 1, 0)

# Step 8: Confusion Matrix and Accuracy
cat("Confusion Matrix:\n")
print(table(Predicted = admit$predicted_class, Actual = admit$Admit))
accuracy <- mean(admit$predicted_class == admit$Admit)
cat("Accuracy:", accuracy, "\n")

# Step 9: MAE and MSE
mae <- mean(abs(admit$Admit - admit$predicted_prob))
mse <- mean((admit$Admit - admit$predicted_prob)^2)
cat("MAE:", mae, "\n")
cat("MSE:", mse, "\n")

# Step 10: Model Fit Statement
if(accuracy >= 0.75 & mae < 0.2){
  cat("Model Fit: GOOD\n")
} else {
  cat("Model Fit: POOR\n")
}

# Step 11: Visualization - predicted probability vs GRE.Score
ggplot(admit, aes(x = GRE.Score, y = predicted_prob, color = factor(Admit))) +
  geom_point(size = 2) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "red") +  # decision boundary
  labs(title = "Logistic Regression: GRE vs Probability of Admission",
       x = "GRE Score",
       y = "Predicted Probability of Admission",
       color = "Actual Admit") +
  theme_minimal()
