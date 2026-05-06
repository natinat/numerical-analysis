library(readr)
covid_data <- read.csv("Covid19 India (Jan 20 - Mar 20).csv")

#Unit 1 formative task:
str(covid_data) #structure of the data
dim(covid_data) #rows and columns
names(covid_data) #variable names
head(covid_data) #first few rows
summary(covid_data) #basic stats2

#Unit 2 formative task:
#1. Create a frequency table to count how many daily reports showed recoveries versus no recoveries during this period. Use the table() command.
names(covid_data) #First we need to figure out which variable refers to 'recoveries'
unique(covid_data$Cured) #Then see what values are under this variable
table(covid_data$Cured > 0) #counting the frequency of Cured > 0. '>0' creates a logical vector and then 'table' counts all catrgories in that vector.
#Results show 215 daily stats showed no recovery and 55 daily stats showed at least one recovery
#2. Calculate percentages to understand what proportion of daily state reports included recovery cases.
#3. Create a binary variable called has_recovery that indicates whether any recoveries (cured cases) were reported.
recovery_counts <- table(covid_data$Cured > 0) #creating a binary variable
recovery_counts / sum(recovery_counts) * 100 #Results are FALSE: 79.62963 TRUE: 20.37037


