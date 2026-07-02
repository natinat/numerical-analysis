library(readr)
covid_data <- read.csv("Covid19 India (Jan 20 - Mar 20).csv")

#Unit 1 formative task:
str(covid_data) #structure of the data
dim(covid_data) #rows and columns
names(covid_data) #variable names
head(covid_data) #first few rows
summary(covid_data) #basic stats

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

sapply(covid_data, class)
sum(sapply(covid_data, is.character))
covid_data$Date <- as.Date(covid_data$Date)
sum(sapply(covid_data, inherits, "Date"))
summary(covid_data)

#Unit 3
covid_data$has_deaths <- covid_data$Deaths > 0 #create a logical variable with TRUE for has deaths and FALSE for doesn't have deaths
table(covid_data$has_deaths) #returns the number of TRUE and FALSE values in the dataset
#returned: TRUE 245, FALSE 25

#Convert the has_deaths variable to a factor data type and assign labels to its TRUE and FALSE values
covid_data$has_deaths <-factor(
  covid_data$has_deaths, 
  levels = c(FALSE, TRUE),
  labels = c("No Deaths", "Deaths Reported")
)

#Creating a variable called case_level1, that represents all confirmed cases, both Indian and national
covid_data$case_level1 <- covid_data$ConfirmedForeignNational + covid_data$ConfirmedIndianNational

#creating a categorical variable called 'case_level' bsed on the total confirmed cases, with the followign ranges:
#No cases = 0 cases, low cases = 1-5 cases, medium cases = 6-15 cases, high cases = 16+ cases
covid_data$case_level <- ifelse(
  covid_data$case_level1==0, "No cases", 
    ifelse(
      covid_data$case_level1 <=5, "Low cases", 
      ifelse(
        covid_data$case_level1 <=15, "Medium cases", "High cases"
      )
    )
  )
#an optional step is to organise the data using factor
covid_data$case_level <- factor(
  covid_data$case_level,
  levels = c("No cases", "Low cases", "Medium cases", "High cases")
)
#checking the work we did
table(covid_data$case_level)
#got in return
#No cases    Low cases Medium cases   High cases 
#0          177           61           32 

#Creating a frequency table for the state/union territory variable, to see which states had the most frequent reporting
#identifying the top 10 states with the highest number of daily reports in the dataset
#The first thing I do is check the states
table(covid_data$State.UnionTerritory) #I find out that there are some that are duplications, with different spelling

#So first I need to fix the misspellings
covid_data$State.UnionTerritory [covid_data$State.UnionTerritory == "Chattisgarh"] <- "Chhattisgarh"
covid_data$State.UnionTerritory [covid_data$State.UnionTerritory == "Pondicherry"] <- "Puducherry"
covid_data$State.UnionTerritory [covid_data$State.UnionTerritory == "Union Territory of Ladakh"] <- "Ladakh"
covid_data$State.UnionTerritory [covid_data$State.UnionTerritory == "Union Territory of Jammu and Kashmir"] <- "Jammu and Kashmir"
covid_data$State.UnionTerritory [covid_data$State.UnionTerritory == "Union Territory of Chandigarh"] <- "Chandigarh"

#Now we create a variable for the frequency table, and another for the sorted version of it
area_frequency <- table(covid_data$State.UnionTerritory)
sorted <- sort(area_frequency, decreasing = TRUE)
sorted