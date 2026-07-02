#R-ticulate Chapter 8 - Working with Continuous data

# Correlation Coefficient
cor(1:5, 1:5) # a perfect positive correlation (r = 1)

cor(1:5, c(2, 1, 4, 7, 7)) # a tight positive correlation (r = 0.91)

#Transformations
#First we generate a random skewed data
X <- rchisq(200, df = 6)
#Then we run the transformation
X1 <- sqrt(X)
X2 <- log(X)

#Then we draw histograms and Q-Q plots to compare the two
install.packages("ggplot2")
install.packages("gridExtra")
library(ggplot2)
library(gridExtra)

x <- rchisq(200, df = 6)

d1 <- data.frame(
  x = x,
  x1 = sqrt(x),
  x2 = log(x)
)

p1 <- ggplot(d1, aes(x = x)) + 
  geom_histogram(aes(y = after_stat(density))) + 
  geom_density(alpha = .2, fill = "grey")

p2 <- ggplot(d1, aes(x = x1)) + 
  geom_histogram(aes(y = after_stat(density))) +
  geom_density(alpha = .2, fill = "grey")

p3 <- ggplot(d1, aes(x = x2)) + 
  geom_histogram(aes(y = after_stat(density))) +
  geom_density(alpha = .2, fill = "grey")

p4 <- ggplot(d1, aes(sample = x)) + 
  stat_qq() + 
  stat_qq_line()

p5 <- ggplot(d1, aes(sample = x1)) + 
  stat_qq() + 
  stat_qq_line()

p6 <- ggplot(d1, aes(sample = x2)) + 
  stat_qq() + 
  stat_qq_line()

grid.arrange(p1, p2, p3, p4, p5, p6, nrow = 2)

#Chapter 9 - Linear Regression
data(leaf_resipration_1)