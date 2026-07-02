#Scenario-Based Excercise - 95% Confidence Interval
#Finding the mean efficiency of each training vendor to 
#determine which of them shows the heiger signifivance of imporvement in employee efficiency statistically
#at a 95% level.

#First we uploaded the data. Since it's small, we'll do it directly here
df <- data.frame(
  Vendor1 = c(45,29,56,52,45,45,41),
  Vendor2 = c(61,53,41,58,53,47,44),
  Vendor3 = c(35,21,33,27,22,26,30)
)

View(df)

#I can see the data is normally distributed and a quick Shapiro test on one of these groups confirmed it.
#Given that, and given there are 3 groups, we'll use the ANOVA test to prove there is a difference of mean between groups
#We'll then use a post-hoc test to find which is the best performing with a 95% condfidence

#Since ANOVA expect a long format, with one column with values and another with the categorical data, 
efficiency <-c(df$Vendor1, df$Vendor2, df$Vendor3)
vendor <-factor(rep(
  c("Vendor1", "Vendor2", "Vendor3"),
  each = 7
))
long_df <- data.frame(efficiency, vendor)
View(long_df)

#Now we can run the ANOVA test
res <-aov(efficiency ~ vendor, data = long_df)
summary(res)

#Output:
#             Df Sum Sq   Mean Sq   F value   Pr(>F)    
#vendor       2  2031.7   1015.9    19.64     2.98e-05 ***
#Residuals   18  930.9    51.7                     
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
#A p-value of 2.98e-05 wutg *** shows that we can reject the null hypothesis with a 99% confidence level

#Next we run the post-hoc test
TukeyHSD(res)

#Getting the approximate means of each vendor
aggregate(efficiency ~vendor, data = long_df, mean)
