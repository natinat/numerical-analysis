###data visualisatin
#data
#mapping (aesthetics)
#geometric representation
#statistics
#facet
#coordinate space
#labels
#theme

data() #this gives us all the datasets available in R as a built in dataset
?BOD #gives us information about the dataset and its variables

install.packages("ggplot2") #installing the package before starting to work
library(ggplot2) #load into current session
ggplot(data = BOD, 
       mapping = aes(x = Time, y = demand))+
  geom_point(size = 5)+ #size of the dots
  geom_line(colour = "red") #colour of the line

#There's a shorter way to draw the same graph. The functions already assumes 
#the variables based on their location in the function, so we don't have to declare them
ggplot(BOD, aes(Time, demand))+
  geom_point(size = 5)+
  geom_line(colour = "red")

#Now we'll use another dataset CO2
library(dplyr)
View(CO2)
names(CO2)

#There's another way to call the dataset to be used in the visualisation
CO2 %>%
  ggplot(aes(conc, uptake,
             colour = Treatment))+
  geom_point(size = 3, alpha = 0.5)+
  geom_smooth(method = lm, se = F)+
  facet_wrap(~Type)+
  labs(title = "Concentration of CO2")+ #adding labels
  theme_bw() #adding the black and white theme

#Let's try another one
CO2 %>%
  ggplot(aes(Treatment, uptake))+
  geom_boxplot()+
  geom_point(aes(alpha = 0.5,
    size = conc, colour = Plant))+
  facet_wrap(~Type)+
  coord_flip()+
  theme_bw()+
  labs(title = "Chilled vs. Non-chilled")
  
#Let's do another type of graph
View(mpg)

#We build a graph that shows the engine size as an independent variable, 
#and the city and highway fuel efficiency as the dependent variables
mpg %>%
  filter(cty < 25) %>%
  ggplot(aes(displ, cty))+
  geom_point(aes(colour = drv, size = trans), alpha = 0.5)+
  geom_smooth(method=lm)+
  facet_wrap(~year, nrow = 1)
  labs(x = "Engine size", y = "MPG in the city", title = "Fuel efficiency")+
  theme_bw()
  