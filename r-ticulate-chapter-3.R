#R-ticulate chapter 3 - Distributions and Probabilities

#Finding the best fitting distribution for the sample data
#1. Plotting
#Installing and Loading required package
install.packages("fitdistrplus")
library(fitdistrplus)

#Loading a built-in dataset
data("airquality")

#Creating an NA-free ozone vector
o3 <- as.numeric(na.omit(airquality$Ozone))

#Fit the normal distribution to the ozone data
#It's like asking: "If I assume your data come from a normal distribution, 
#what values of μ (mean) and σ (standard deviation) best describe the data?"
norm <-fitdist(data = o3, distr = dnorm)
norm

#The output indicates that:
#Mean (μ) ≈ 42.13
#Standard deviation (σ) ≈ 32.85

#4-panel figure with the graphical tools for distribution comparisons
plot(norm)

#Comparing the ozone data to the gamma distribution
gamma <- fitdist(data = o3, distr = dgamma)

#Validation plots
plot(gamma)

#2. Running the GOF test
#Installing and Loading required package
install.packages("goftest")
library(goftest)

#Setting a fixed seed of random numbers
set.seed(seed = 123)

#Cramer-von Mises test
#Asking - is Gamma distribution a plausible model for the ozone data?
#Null hypothesis: The data follows a Gamma distribution
cvm.test(x = o3, null = "pgamma", shape = gamma$estimate[1], rate = gamma$estimate[2], estimated = T)

#Probability Functions (d, p, q, r)
#Once we know or assume the distribution parameters, we can calculate probabilities from a known distribution
#So for example, we can use the values we receive from fitting:
gamma <- fitdist(o3, "gamma")
gamma

#As inputs in each of these functions
#Density
dgamma(50,
       shape = 1.6995,
       rate = 0.04035)
#Probability
#Asks: Assuming ozone follows this fitted Gamma distribution, what is the probability that ozone is less than or equal to 50?
pgamma(50,
       shape = 1.6995,
       rate = 0.04035)
#Quantile
qgamma(0.95,
       shape = 1.6995,
       rate = 0.04035)
#Simulation
sim_o3 <- rgamma(116,
       shape = 1.6995,
       rate = 0.04035)

summary(sim_o3)
summary(o3)

#Using the dnorm function to plot a bell curve
#1. Create many x-values
xv <- seq(-4, 4, by = 0.01)

#2. Calculate density at any x-value
yv <- dnorm(x = xv)

#Plot x against y
plot(xv, yv, type = "l") #The argument type= "l" means 'Draw lines'

#Moving to discrete variables, starting with Binomial, we use dbinom to find X = 0 with 10 trials, at a 60% chance of success
dbinom(x = 8, size = 10, prob = 0.6)

#Using dbinom
