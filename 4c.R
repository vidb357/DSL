
data <- read.csv("C:/Users/Dell/Downloads/diabetes.csv")


par(mfrow=c(1,3))


hist(data$Glucose,
     main = "Histogram of Glucose",
     xlab = "Glucose Levels",
     ylab = "Frequency",
     col = "lightblue",
     border = "black")


barplot(table(data$Outcome),
        main = "Bar Chart of Outcome",
        names.arg = c("No Diabetes", "Diabetes"),
        col = c("lightgreen", "lightcoral"),
        xlab = "Outcome", ylab = "Count")


pie(table(data$Outcome),
    labels = c("No Diabetes", "Diabetes"),
    main = "Pie Chart of Outcome",
    col = c("lightgreen", "lightcoral"))


par(mfrow=c(1,1))





























