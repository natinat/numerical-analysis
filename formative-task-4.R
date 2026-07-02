#Data Acticity 4
#Using the COVID-19 India Dataset (January 2020 - March 2020), perform the following simple plotting activities to learn basic data visualization techniques

#Tasks:
#Create a bar chart showing the frequency of COVID-19 reports by state/union territory
#Using variables ConfirmedIndianNational and ConfirmedForeignNational, create a pie chart showing the distribution of case severity levels based on total confirmed cases.
#Create a histogram showing the distribution of recovery numbers
#Create a line chart showing the trend of total cases over time

#Importing libraries
library(ggplot2)
install.packages("ggplot2")
library(readr)
library(dplyr) #allow using %>% to call data into visualisation

#Importing data
covid_data <- read.csv("Covid19 India (Jan 20 - Mar 20).csv")

View(covid_data)
length(unique(covid_data$State.UnionTerritory))

#First create a new column that joins the two 'confimed cases' columns
covid_data$all_confirmed <- covid_data$ConfirmedIndianNational + covid_data$ConfirmedForeignNational

View(covid_data$all_confirmed)

#Creating plot that shows confirmed cases by region
#Since there are 27 countries, some of which duplicated, I'll first organise the data. This drops the number to 23
covid_data$State.UnionTerritory[covid_data$State.UnionTerritory == "Union Territory of Jammu and Kashmir"] <- "Jammu and Kashmir"
covid_data$State.UnionTerritory[covid_data$State.UnionTerritory == "Union Territory of Ladakh"] <- "Ladakh"
covid_data$State.UnionTerritory[covid_data$State.UnionTerritory == "Union Territory of Chandigarh"] <- "Chandigarh"
covid_data$State.UnionTerritory[covid_data$State.UnionTerritory == "Union Territory of Chandigarh"] <- "Chandigarh"
covid_data$State.UnionTerritory[covid_data$State.UnionTerritory == "Chattisgarh"] <- "Chhattisgarh"

#First attempt still generated an unreadable chart, 
#so I'll replace region names with 3 letters and create a legend to help with reading
covid_data$state_short <- substr(
  covid_data$State.UnionTerritory, 1,3)


covid_data %>%
  ggplot(aes(x = state_short, 
             y = all_confirmed, 
             fill = State.UnionTerritory))+
           geom_col(position = "dodge")+
  labs(fill = "Regions:")+
  labs(x = "Regions", 
       y ="Covid-19 cases",
       title="Number of Covid-19 cases by region in India during 2020")+
  theme_bw()+
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))

#Pie chart for severity level of all cases
#We can determine severity by ranages of number of cases in the different regions - e.g. 0 = no cases
covid_data$case_level <- ifelse(
  covid_data$all_confirmed == 0, "No cases",
  ifelse(
    covid_data$all_confirmed <= 5, "Low range",
    ifelse(
      covid_data$all_confirmed <=15, "Medium range", "High Range"
    )
  )
)

#To show the data in a pie chart, I need to store the case level data in a table
severity_counts <- as.data.frame(table(covid_data$case_level))
severity_counts

severity_counts %>%
  ggplot(aes(x = "", y = Freq, fill = Var1))+
  geom_col()+
  coord_polar(theta = "y")+
  labs(title="Distribution of severity level by the number of confirmed Covid-19 cases", 
       fill= "Severity level")+
  theme_void() #this ensures the y values don't show on the chart

#Creating a histogram showing the distribution of recovery numbers
covid_data %>%
  ggplot(aes(x=Cured))+
  geom_histogram(binwidth = 1)+
theme_classic()

#Creating a line graph with the number of cases over time
typeof(covid_data$Date) #check type
head(covid_data$Date) #check format
#Convert to Date type
covid_data$Date <- as.Date(
  covid_data$Date, format ="%d-%m-%Y"
)
class(covid_data$Date) #checking it's a date class

#Checking the number of unique dates
length(unique(covid_data$Date))

#Creating a new table, grouping covid cases by date
by_date <- covid_data %>%
  group_by(Date) %>%
  summarise(
    cases_by_date = sum(all_confirmed)
  )

#Plotting table
by_date %>%
  ggplot(aes(x=Date, y=cases_by_date))+
    geom_line()+
  theme_bw()



  