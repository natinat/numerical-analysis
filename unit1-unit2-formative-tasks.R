library(readr)
covid_data <- read.csv("Covid19 India (Jan 20 - Mar 20).csv")

#Unit 1 formative task:

#How many total variables (columns) are in this dataset?
#Answer: 7 variables
# How many total observations (rows) are in this dataset?
# 270 observations
>str(covid_data) #structure of the data #Answered via str() function
>dim(covid_data) #rows and columns

#What are the names of all variables in the dataset?
#Results
#[1] "Sno"                      "Date"                    
#[3] "State.UnionTerritory"     "ConfirmedIndianNational" 
#[5] "ConfirmedForeignNational" "Cured"                   
#[7] "Deaths"    
>names(covid_data) #variable names

#How many variables are in numeric format?
#Answer: 5
>sum(sapply(covid_data, is.numeric))

#How many variables are in character/text format?
#1 - State.UnionTerritory
>sum(sapply(covid_data, is.factor))

#How many variables are in date format?
#Answer:1
>names(covid_data)[sapply(covid_data, inherits, "Date")] #this returned 0
>sapply(covid_data, class) #ran to check what data type the date variable is. Found out it's defined as character, but there are two variables defined like this
>covid_data$Date <- as.Date(covid_data$Date) #ran to transform the 'date' variable to a 'date' data type
>sum(sapply(covid_data, inherits, "Date")) #ran to check how many variables are 'date' data type

#General statistics summary
#Answer
#Sno              Date            State.UnionTerritory ConfirmedIndianNational
# Min.   :  1.00   Min.   :0001-02-20   Length   :270        Min.   : 0.000         
# 1st Qu.: 68.25   1st Qu.:0010-03-20   N.unique : 27        1st Qu.: 1.000         
# Median :135.50   Median :0015-03-20   N.blank  :  0        Median : 3.000         
# Mean   :135.50   Mean   :0014-05-17   Min.nchar:  5        Mean   : 5.552         
# 3rd Qu.:202.75   3rd Qu.:0019-03-20   Max.nchar: 36        3rd Qu.: 6.000         
# Max.   :270.00   Max.   :0031-01-20                        Max.   :60.000         
# ConfirmedForeignNational     Cured            Deaths       
# Min.   : 0.00            Min.   :0.0000   Min.   :0.00000  
# 1st Qu.: 0.00            1st Qu.:0.0000   1st Qu.:0.00000  
# Median : 0.00            Median :0.0000   Median :0.00000  
# Mean   : 1.33            Mean   :0.6037   Mean   :0.09259  
# 3rd Qu.: 0.00            3rd Qu.:0.0000   3rd Qu.:0.00000  
# Max.   :14.00            Max.   :9.0000   Max.   :1.00000  
>summary(covid_data) #basic stats2

#Unit 2 formative task:
#1. Create a frequency table to count how many daily reports showed recoveries versus no recoveries during this period. Use the table() command.
#Results show 215 daily stats showed no recovery and 55 daily stats showed at least one recovery
>names(covid_data) #First we need to figure out which variable refers to 'recoveries'
>unique(covid_data$Cured) #Then see what values are under this variable
>table(covid_data$Cured > 0) #counting the frequency of Cured > 0. '>0' creates a logical vector and then 'table' counts all catrgories in that vector.


#2. Calculate percentages to understand what proportion of daily state reports included recovery cases.
#3. Create a binary variable called has_recovery that indicates whether any recoveries (cured cases) were reported.
>recovery_counts <- table(covid_data$Cured > 0) #creating a binary variable
>recovery_counts / sum(recovery_counts) * 100 #Results are FALSE: 79.62963 TRUE: 20.37037


