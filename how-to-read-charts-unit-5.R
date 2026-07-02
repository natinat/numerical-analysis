#Plotting using R
data("mtcars")
propcyl <-table(mtcars$cyl)
pie(propcyl)
plot(mtcars$wt, mtcars$mpg, main="Scatter plot of weight versus mileage", 
     xlab="Weight(1000lbs)", ylab="miles per gallon")
boxplot(mtcars$mpg)

data(BOD)
plot(BOD$Time, BOD$demand, type ="o", 
     main = "Lin graph of Biochemical Oxygen Demand",
     xlab = "Time", ylab="Demand(mg per litre of water)")

#Performing Calculus using R
install.packages("mosaic")
library(mosaic)
f <-makeFun (m*x+b~x, m=3.5, b=10) #assign the output of m*x+b to x
#This does not calculate a numerical answer yet.
#Instead, it creates a function object and stores it in f.
#Conceptually, it's simillar to writing:
#f <- function(x) {
#  3.5*x + 10
#}
#m*x + b ~ x creates a function whose variable is x

f(x=2) #Take the function stored in f and evaluate it at x = 2.

#Practicing derivative functions in R
D(expression(2*x^3), "x")
D(expression(log(x)),"x")
D(expression(a*exp(-b * x)),"x")

#Practicing Ingegration Functions in R
integrate(dnorm,0,Inf)

