data <- read.csv("C:/Users/Dell/Downloads/WA_Fn-UseC_-HR-Employee-Attrition.csv")

str(data)


lm_model <- lm(MonthlyIncome ~ YearsAtCompany, data = data)


summary(lm_model)

# Linear Regression Model
lm_model <- lm(MonthlyIncome ~ YearsAtCompany, data = data)

# Summary of regression
summary(lm_model)

# Scatter plot + regression line
plot(data$YearsAtCompany, data$MonthlyIncome,
     main = "Linear Regression: MonthlyIncome ~ YearsAtCompany",
     xlab = "Years at Company", ylab = "Monthly Income",
     pch = 16, col = "blue")

# Add regression line
abline(lm_model, col = "red", lwd = 2)

# Add residuals
segments(data$YearsAtCompany, data$MonthlyIncome,
         data$YearsAtCompany, predict(lm_model),
         col = "darkgray")

























