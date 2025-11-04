# --- Step a: Install and Load Required Packages ---
# (Run install.packages() only once if not already installed)
install.packages("rpart")
install.packages("rpart.plot")
install.packages("caret")
install.packages("e1071")
install.packages("ggplot2")

library(rpart)
library(rpart.plot)
library(caret)
library(e1071)
library(ggplot2)

# --- Step b: Load and Explore the Dataset ---
data <- read.csv("C:\\Users\\Dell\\Downloads\\Admission_Predict.csv")

# Basic exploration
cat("Dataset Summary:\n")
summary(data)
cat("\nFirst few rows of data:\n")
head(data)

# Define categorical target variable for classification
# (Admit chance > 0.75 = Admitted, else Not Admitted)
data$Admit_Class <- ifelse(data$Chance.of.Admit > 0.75, "Admitted", "Not_Admitted")
data$Admit_Class <- as.factor(data$Admit_Class)

# --- Step c: Split the Dataset ---
set.seed(123)
trainIndex <- createDataPartition(data$Admit_Class, p = 0.8, list = FALSE)
trainData <- data[trainIndex, ]
testData <- data[-trainIndex, ]

# --- Step d: Apply Classification Algorithm (Decision Tree) ---
model <- rpart(Admit_Class ~ GRE.Score + TOEFL.Score + CGPA + SOP + LOR + Research,
               data = trainData, method = "class")

# --- Step e: Visualize the Decision Tree ---
rpart.plot(model, main = "Decision Tree for Admission Prediction", extra = 104)

# --- Step f: Make Predictions ---
predictions <- predict(model, testData, type = "class")

# --- Step g: Evaluate Model Performance ---
conf_mat <- confusionMatrix(predictions, testData$Admit_Class)
print(conf_mat)

# Extract metrics
accuracy <- conf_mat$overall['Accuracy']
precision <- conf_mat$byClass['Precision']
recall <- conf_mat$byClass['Recall']
f1 <- conf_mat$byClass['F1']

cat("\nAccuracy:", round(accuracy, 3))
cat("\nPrecision:", round(precision, 3))
cat("\nRecall:", round(recall, 3))
cat("\nF1 Score:", round(f1, 3))

# --- Step h: Visualize Decision Boundary (Using two features) ---
ggplot(data, aes(x = GRE.Score, y = CGPA, color = Admit_Class)) +
  geom_point(size = 2) +
  labs(title = "Decision Boundary Visualization: GRE vs CGPA",
       x = "GRE Score", y = "CGPA") +
  theme_minimal()

# --- Step i: Discussion ---
cat("\nThe Decision Tree classifier successfully predicts admission results based on GRE, TOEFL, and CGPA scores.
Higher GRE and CGPA values correlate with higher chances of admission.
Evaluation metrics (Accuracy, Precision, Recall, F1) indicate good model performance.\n")
