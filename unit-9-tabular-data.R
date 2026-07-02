#Unit 9 - tabular data and Chi-Square test

#Creating vectors with data
gender <- c("male", "female", "male", "female", "male", "female")
solution <- c("stick", "stick", "tree", "tree", "failed", "failed")
count <- c(32, 15, 43, 65, 25, 20)

#Creating a data frame with the 3 vectors
Adult <-data.frame(gender, solution, count)
print(Adult)

#Transforming the data frame into a contingency table
tab <-xtabs(count~gender+solution, data = Adult)
tab

#Performing the Chi-square test
sol.chisq<-chisq.test(tab)
sol.chisq

#Chapter 7, R-ticulate
#Simulate a dataset
set.seed(68176916) #create a dataset from the exact same seed
surv <- data.frame(survived = rbinom(132, 1, .4), #generate 132 values, 1 trial per value (for binary values), 40% chance of success
                   genotype = round(runif(132, 0.5, 3.5)), #runif(n, min, max)
                   method = round(runif(132, .8, 3.5)))
#See the data
head(surv)
str(surv)

#Transforming the variables into integers and factor
surv$genotype <- as.integer(surv$genotype)
surv$method <- as.integer(surv$method)
surv$survived <- as.factor(surv$survived)

#Create a table of frequencies
round(prop.table(table(surv[, c('survived', 'method')]), 1) *100, 2)

#Visualising the 3 categorical variables using mosaicplot
mosaicplot(survived ~ method, data = surv, main = '(a) only method')
mosaicplot(survived ~ method + genotype, data = surv, main = '(b) method and genotype')

#Creating a subset of the data
#The table() function here runs through the data and counts all combinations of 
#‘survived’ and ‘methods’. It then sums it up in a table.
method <- table(
  surv[, c('survived', 'method')], #selects 2 columns from the data
  dnn = c('survived', 'method') #Assigns labels for the dimensions of the table
)
method

#Let's do the same for genotype
genotype <- table(
  surv[, c('survived', 'genotype')],
  dnn = c('survived', 'genotype')
)
genotype

#Running the Chi-Square test manually - multiplying each row total by the corresponding column total for 'survival' and 'genotype'
sur0gen1_mod <- 41*81/132
sur0gen2_mod <- 43*81/132
sur0gen3_mod <- 48*81/132
sur1gen1_mod <- 41*51/132
sur1gen2_mod <- 43*51/132
sur1gen3_mod <- 48*51/132

case1 <- (14 - sur0gen1_mod)^2/sur0gen1_mod
case2 <- (27 - sur0gen2_mod)^2/sur0gen2_mod
case3 <- (40 - sur0gen3_mod)^2/sur0gen3_mod
case4 <- (27 - sur1gen1_mod)^2/sur1gen1_mod
case5 <- (16 - sur1gen2_mod)^2/sur1gen2_mod
case6 <- (8 - sur1gen3_mod)^2/sur1gen3_mod
sum(case1, case2, case3, case4, case5, case6)

pchisq(22.62, df = 2, lower.tail = F)


#Generate 10k random Chi-square values
chi_sim <- rchisq(1000, df=2)
#Plot histogram
hist(chi_sim,
     breaks = 50,
     xlim = c(0, 25),
     main = expression(paste("Chi-Squared Distribution (df=2)")),
     xlab = expression(chi^2),
     col = "lightblue")

#Add observed statistic
abline(v = 22.62, col = "red", lwd = 3)

#Adding a continuous variable
set.seed(31129) # so we can reproduce the dataset
surv$size <- round(rnorm(132, mean = 20, sd = 3), digits = 1)
head(surv, n = 3)

#Checking if size and survival are associated
boxplot(size ~ survived, data = surv)

#Splitting the data so that we can have a training and testing set
set.seed(1) # setting a seed so we can reproduce this
split <- sample(1:nrow(surv), 0.8*nrow(surv)) # 80/20 split
trainSplit <- surv[split, ] # the training dataset
testSplit <- surv[-split,] # the test dataset

#Running the model in its default mode
library(rpart)
install.packages("rpart.plot")
library(rpart.plot)

#Running the decision tree model
ml <- rpart(survived ~., data = trainSplit)

#Plotting the output
rpart.plot(ml)

#Check how the model behaves with the test dataset
predictTest <- predict(ml, testSplit, type = "class")
predictTest

table(predictTest, testSplit$survived)

printcp(ml)
