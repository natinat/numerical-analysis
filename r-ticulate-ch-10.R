#Excersies from Chapter 10 in R-Ticulate

#Starting with ANOVA - comparing variance betwen groups to variance within groups
#The following create 3 groups labled A, B and C, with 4 numbers in each group
y <- c(3, 4, 2, 1, 9, 7, 6, 8, 2, 3, 3, 1) # our response variable
f <- gl(n = 3, k = 4, labels = c("A", "B", "C")) # generate a factor with 3 levels and 4 replicates per level using gl()

means <- tapply(y, f, mean) # calculate group means
# extend to vector of length 12. 
#ANOVA R functions prefer working with one response vector (y) and one grouping vector (f)
groupmeans <- rep (means, each = 4) 
grandmean <- mean(y) #The mean bumbers from the 3 groups (4.0833)

#Between group variance
between <- sum((mean(y) - groupmeans)^2) / 2

#Within group variance. There are 3 groups. Each group contributes 4-1 = 3 degrees of freedom (df). 3x3 is 9, which is why we divide by 9
within <- sum((y - groupmeans)^2)/9 #gives: 1.416667
ratio <- between/within #gives: F - statistics = 24.76

#Explanation:
#mean(y) gives 4.0833
#groupmeans gives:
#2.5  2.5  2.5  2.5
#7.5  7.5  7.5  7.5
#2.25 2.25 2.25 2.25

#mean(y) - groupmeans gives apperoximately:
#1.5833 1.5833 1.5833 1.5833
#-3.4167 -3.4167 -3.4167 -3.4167
#1.8333 1.8333 1.8333 1.8333

#(mean(y) - groupmeans)^2 squares the differences, to get rid of the negative numbers
#gives:
#2.5069 2.5069 2.5069 2.5069
#11.6736 11.6736 11.6736 11.6736
#3.3611 3.3611 3.3611 3.3611

#sum((mean(y) - groupmeans)^2) sums everything together. Because each group mean is repeated 4 times, this is:
#4 × (2.5 - 4.0833)^2
#+
#  4 × (7.5 - 4.0833)^2
#+
#  4 × (2.25 - 4.0833)^2
#Which gives: 70.1667

#divided between the groups of degree of freedom, which is 3 groups - 3-1 = 2
#between <- 70.1667 / 2 which gives 35.0833

#Next we repeate the ANOVA calculation 1000 times, but using random data
ratio <- NULL # an object to ‘glue’ the ratios onto
for (i in 1:1000) {
  y1 <- rnorm(n = 12) # create random normally distributed numbers
  means <- tapply(y1, f, mean) # calculate group means
  groupmeans <- rep(means, each = 4) #Repeat each group mean 4 times
  between <- sum((mean(y1) - groupmeans)^2)/2 #calculate the between-group variance
  within <- sum((y1 - groupmeans)^2)/9 #calculate the within-group variance
  ratio <- append(ratio, between/within) # appends the calculated F-ratios for this simulation
  }

hist(ratio) # see Figure 10.3

#We could have done all of this using R's built-in functions for F-distribution
rf(n = 100, df1 = 2, df2 = 9) # producing random F values
qf(p = .5, df1 = 2, df2 = 9) # calculating a quantile for an F distribution. Give 0.7493807
pf(q = 24.76, df1 = 2, df2 = 9) # calculating a probability gives 0.9997

#Or we could use the aov function
m1 <- aov(y ~ f)
summary(m1)
resid(m1)

par(mfrow = c(2, 2)) # because there are four plots to come
plot(m1) # see Figure <link href="#c10-fig-0005"><?LINK 10.5?></link>

#Running the Post-hoc test
#Tukey's HSD test
m1 <- aov(y ~ f)
TukeyHSD(m1)

#Two-way ANOVA and Interactions
set.seed(9) # a made up dataset
d1 <- data.frame(yield = rnorm(40, mean = 20),
                   fert = factor(rep(c('N', 'ctrl'), times = 20)),
                   water = factor(rep(c('water', 'ctrl'), each = 20))
)

#Checking if 'fert' and 'water' are categorical variables that serve as predictors to 'yield'
#We ask 3 questions:
#(i) what is the effect of the fertiliser treatment on crop yield? 
#(ii) What is the effect of irrigation on crop yield? And, 
#(iii), what is the effect of the interaction of fertiliser and irrigation on crop yield?

#Checking if this has an ortogonal design
table(d1[, c('fert', 'water')])

#Running a 2-way ANOVA test
m2 <- aov(yield ~ fert*water, data = d1)
summary(m2)

