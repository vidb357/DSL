# --- Step 1: Load Libraries ---
# Install all missing dependencies
install.packages("lava")
install.packages("caret")
install.packages("caTools")
install.packages("e1071")
install.packages("infotheo")
install.packages("ggplot2")
install.packages("lattice")

# Install missing dependency
install.packages("future")

# Reinstall caret cleanly (after dependencies are available)
install.packages("caret", dependencies = TRUE)

# Load all libraries again
library(ggplot2)
library(caret)
library(e1071)
library(caTools)
library(infotheo)
library(lattice)


library(ggplot2)
library(caret)
library(e1071)
library(caTools)
library(infotheo)

# --- Step 2: Load Dataset ---
data <- read.csv("C:\\Users\\Dell\\Downloads\\Admission_Predict.csv")
head(data)
summary(data)
str(data)

# Rename columns for easier reference
colnames(data) <- c("Serial_No", "GRE", "TOEFL", "University_Rating", "SOP", "LOR", "CGPA", "Research", "Chance_of_Admit")

# --- Step 3: EDA and Statistics ---
mean_vals <- sapply(data[,2:9], mean)
median_vals <- sapply(data[,2:9], median)
mode_vals <- sapply(data[,2:9], function(x) names(sort(table(x), decreasing=TRUE))[1])
iqr_vals <- sapply(data[,2:9], IQR)

cat("Mean:\n"); print(mean_vals)
cat("\nMedian:\n"); print(median_vals)
cat("\nMode:\n"); print(mode_vals)
cat("\nIQR:\n"); print(iqr_vals)

# Correlation Heatmap
corr_data <- cor(data[,2:9])
ggplot(data, aes(x=CGPA, y=Chance_of_Admit)) +
  geom_point(color='blue') +
  geom_smooth(method='lm', se=TRUE, color='red') +
  ggtitle("CGPA vs Chance of Admit")

# --- Step 4: Split Data ---
set.seed(123)
split <- sample.split(data$Chance_of_Admit, SplitRatio = 0.7)
train <- subset(data, split==TRUE)
test <- subset(data, split==FALSE)

# --- Step 5: Multiple Linear Regression Model ---
model <- lm(Chance_of_Admit ~ GRE + TOEFL + University_Rating + SOP + LOR + CGPA + Research, data=train)
summary(model)

# --- Step 6: Prediction and Evaluation ---
pred <- predict(model, test)

# Error Metrics
mae <- mean(abs(pred - test$Chance_of_Admit))
mse <- mean((pred - test$Chance_of_Admit)^2)
rmse <- sqrt(mse)
accuracy <- (1 - (mae / mean(test$Chance_of_Admit))) * 100

cat("\nMAE:", mae, "\nMSE:", mse, "\nRMSE:", rmse, "\nAccuracy:", accuracy, "%\n")

# --- Step 7: Model Fit (Underfit / Overfit) ---
train_r2 <- summary(model)$r.squared
test_r2 <- 1 - sum((pred - test$Chance_of_Admit)^2) / sum((mean(test$Chance_of_Admit) - test$Chance_of_Admit)^2)

if (abs(train_r2 - test_r2) < 0.05) {
  cat("Model is well-fit.\n")
} else if (train_r2 > test_r2) {
  cat("Model is likely overfitted.\n")
} else {
  cat("Model is likely underfitted.\n")
}

# --- Step 8: Binary Classification for Entropy, Precision, Recall ---
data$Admitted <- ifelse(data$Chance_of_Admit > 0.75, 1, 0)
log_model <- glm(Admitted ~ GRE + TOEFL + CGPA + University_Rating, data=data, family=binomial)
summary(log_model)

pred_prob <- predict(log_model, type='response')
pred_class <- ifelse(pred_prob > 0.5, 1, 0)

conf_matrix <- confusionMatrix(as.factor(pred_class), as.factor(data$Admitted))
print(conf_matrix)

# --- Step 9: Entropy & Information Gain ---
entropy_before <- entropy(discretize(data$Admitted))
entropy_after <- entropy(discretize(pred_class))
info_gain <- entropy_before - entropy_after

cat("\nEntropy (Before):", entropy_before, "\nEntropy (After):", entropy_after, "\nInformation Gain:", info_gain, "\n")

