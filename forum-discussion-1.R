read.csv("Table2-Nottinghamshire1.csv")

mydata <- read.csv("Table2- Nottinghamshire.csv")

install.packages("ggplot2") #installing the package before starting to work
library(ggplot2) #load into current session
install.packages("tidyr")
library(tidyr)
library(dplyr) #allow using %<% to call data into visualisation
library(readr) #Adding so that I can convert the Percent values to numeric values


#Before plotting, I'll rearrange the data to make visualisation easier
notts <- read.csv("Table2-Nottinghamshire1.csv")
notts_long <- pivot_longer(
  notts,
  cols = c("Agree.rate", "Disagre.rate", "No.opinion.rate"),
  names_to = "Response",
  values_to = "Percent"
)

#Ensuring percent is considered a numeric value
notts_long$Percent <- readr::parse_number(notts_long$Percent)

#Starting with visualisation
#GP Views on Women’s Demand for Childbirth Choice
notts_choice <- dplyr::filter(
  notts_long,
  Statement.1 %in% c("Choice of birthplace",
                     "Home birth rights"))

#Controling the order of responses shown in the bars and legend
notts_choice$Response <-factor(
  notts_choice$Response, levels = c(
    "No.opinion.rate", "Disagre.rate", "Agree.rate")
  )
notts_choice %>%
  ggplot(aes(x = Statement.1, 
             y = Percent,
             fill = Response))+
  geom_col(position = "dodge")+
  labs(fill = "Responses:")+
   labs(x="", y = "Percentage of responses", title="GP Views on Women’s Choice in Maternity Care",
        subtitle="Statement: I believe women have a choice on these matters:")+
   scale_fill_manual(values = c("Agree.rate" = "#75E6DA", 
                                "Disagre.rate" = "#87B0E2", 
                                "No.opinion.rate" = "#D1E2F4"),
                     labels = c("Agree.rate"="Agree", "Disagre.rate"="Disagree", "No.opinion.rate"="No opinion"))+
   scale_x_discrete(labels = c("Choice of birthplace" = "Birthplace", "Home birth rights"="Home birth"))+
   theme_bw()+
     theme(
       axis.title.x = element_text(
         size = 12,
         face = "bold",
         margin = margin(t=10)
       ),
       plot.title = element_text(
         size = 14, face = "bold", hjust = 0.5
       ),
       plot.subtitle = element_text(
         size = 12, hjust = 0.5
       )
     )
 
 #Reasons GPs Hesitate to Commit to Intrapartum Care
 notts_barriers <- dplyr::filter(
   notts_long,
   Statement.1 %in% c("Lack of confidence",
                      "Fear of litigation",
                      "Personal life disruption",
                      "Current workload")
 )
 
 #Controling the order of responses shown in the bars and legend
 notts_barriers$Response <-factor(
   notts_barriers$Response, levels = c(
     "No.opinion.rate", "Disagre.rate", "Agree.rate")
 )
 
 notts_barriers %>%
   ggplot(aes(x = Statement.1,
              y = Percent,
              fill = Response,
              group = Response))+
   geom_col(position = position_dodge(width=0.9))+
   labs(fill = "Responses:")+
   labs(x="", y = "Percentage of responses", 
        title = "Factors Discouraging GPs From Performing More Intrapartum Care",
        subtitle = "Statement: I see this as a barrier:")+
   scale_fill_manual(values = c("No.opinion.rate" = "#D1E2F4", 
                                "Disagre.rate" = "#87B0E2", 
                                "Agree.rate" = "#75E6DA"),
                     labels = c("No.opinion.rate"="No opinion", "Disagre.rate"="Disagree", "Agree.rate"="Agree"))+
   theme_bw()+
   theme(
     axis.title.x = element_text(
       size = 12,
       face = "bold",
       margin = margin(t=10)
     ),
     plot.title = element_text(
       size = 14, face = "bold", hjust = 0.5
     ),
     plot.subtitle = element_text(
       size = 12, hjust = 0.5
     )
   )
 
 #Plotting the rate between want to participate more in intrapartum care vs. don't want to
 notts_commit <- dplyr::filter(
   notts_long,
   Statement.1 %in% c("Perform more intrapartum care")
 )
 
 #Controling the order of responses shown in the bars and legend
 notts_commit$Response <-factor(
   notts_commit$Response, levels = c(
     "No.opinion.rate", "Disagre.rate", "Agree.rate")
 )
 
 notts_commit %>%
   ggplot(aes(x = Statement.1,
               y = Percent,
               fill = Response,
               group = Response))+
    geom_col(position = "dodge")+
      labs(fill = "Responses:")+
      labs(x="", y = "Percentage of responses", 
           title = "GP Interest in Providing More Intrapartum Care",
           subtitle = "Statement: I would like to provide more intrapartum care")+
   scale_fill_manual(values = c("No.opinion.rate" = "#D1E2F4", 
                                "Disagre.rate" = "#87B0E2", 
                                "Agree.rate" = "#75E6DA"),
                     labels = c("No.opinion.rate"="No opinion", "Disagre.rate"="Disagree", "Agree.rate"="Agree"))+
   scale_x_discrete(labels = c("Perform more intrapartum care" = 
                                 ""))+
   theme_bw()+
   theme(
     plot.subtitle = element_text(
       size = 12, hjust = 0.5
     ),
     plot.title = element_text(
       size = 14, face = "bold", hjust = 0.5
     )
   )
 
 #An alternative approach to the 'care' plot - one with 'wish' and 'fill confident'
 notts_commit2 <- dplyr::filter(
   notts_long,
   Statement.1 %in% c("Perform more intrapartum care", "Obstetric competence")
 )
 
 notts_commit2$Response <-factor(
   notts_commit2$Response, levels = c(
     "No.opinion.rate", "Disagre.rate", "Agree.rate")
 )
 
 notts_commit2 %>%
   ggplot(aes(x = Statement.1,
              y = Percent,
              fill = Response,
              group = Response)) +
   geom_col(position = "dodge") +
   labs(fill = "Responses:") +
   labs(x = "", y = "Percentage of responses", 
        title = "GPs and Intrapartum Care") +
   scale_fill_manual(values = c("No.opinion.rate" = "#D1E2F4", 
                                "Disagre.rate" = "#87B0E2", 
                                "Agree.rate" = "#75E6DA"),
                     labels = c("No.opinion.rate"="No opinion", "Disagre.rate"="Disagree", "Agree.rate"="Agree"))+
   scale_x_discrete(labels = c(
     "Perform more intrapartum care" = "Wish to perform more care",
     "Obstetric competence" = "Feel competent"
   )) +
   theme_bw() +
   theme(
     axis.title.x = element_text(
       size = 12,
       face = "bold",
       margin = margin(t = 10)
     ),
     plot.title = element_text(
       size = 14,
       face = "bold",
       hjust = 0.5
     )
   )
 
 
  