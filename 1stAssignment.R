# With objects
x <- as.numeric(readline("Enter first number: "))
y <- as.numeric(readline("Enter second number: "))

cat("Addition:", x + y, "\n")
cat("Subtraction:", x - y, "\n")
cat("Multiplication:", x * y, "\n")
cat("Division:", x / y, "\n")
cat("Power:", x ^ y, "\n")


#______________________________

repeat {
  choice <- as.numeric(readline(
    "Choose function: 
    1=sqrt, 2=abs, 3=log, 4=log10, 5=sin, 6=cos, 7=tan, 8=round, 9=ceiling, 10=floor, 0=quit: "
  ))
  
  if (choice == 0) {
    cat("Exiting calculator...\n")
    break
  }
  
  num <- as.numeric(readline("Enter number: "))
  
  if (choice == 1) {
    result <- sqrt(num)
  } else if (choice == 2) {
    result <- abs(num)
  } else if (choice == 3) {
    result <- log(num)
  } else if (choice == 4) {
    result <- log10(num)
  } else if (choice == 5) {
    result <- sin(num)
  } else if (choice == 6) {
    result <- cos(num)
  } else if (choice == 7) {
    result <- tan(num)
  } else if (choice == 8) {
    digits <- as.numeric(readline("Enter number of decimal places: "))
    result <- round(num, digits)
  } else if (choice == 9) {
    result <- ceiling(num)
  } else if (choice == 10) {
    result <- floor(num)
  } else {
    result <- "Invalid choice"
  }
  
  cat("Function result:", result, "\n\n")
}
