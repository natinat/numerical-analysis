#Accessing arrays
a <- matrix(c(1,2,3,4), 2,2,)
b <- matrix(c(5,6,7,8), 2,2)
foo <- array(c(a,b), c(2,2,2)) 

#Accessing dataframes
name <- c("joe", "rick", "ella")
sex <- c("M", "M", "F")
age <- c(27, 18, 21)
foo <- data.frame(name,sex,age)

#Converting data types:
data <- data.frame(x1=c(1,5,8,2), x2=c(3,2,5,2), x3=c(2,7,1,2))
data$x1 <-factor(data$x1) #first column is a factor
data$x2 <-as.character(data$x2) #second column is a character
data$x3 <-integer(data$3) #third column is an integer

sapply(data,class) #checking the class of each column in our data table
