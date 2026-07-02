#Final module presentation - Diabetes Study

library(readr) #To import csv
library(dplyr) #To use the pipe operator

df <- read_csv("diabetes.csv")
View(df)
head(df)

#Starting with exploratory data analysis (EDA)
#Counting the number of individuals and variables included in the sample
nrow(df)
ncol(df)
sum(is.na(df))
colSums(is.na(df))

#Calculating the percentage of people diagnosed with diabetes
positive <- sum(df$Outcome == 1)
percentage_positive <- positive / nrow(df) *100
print(percentage_positive)

#Checking the distribution of the age variable via the Shapiro test
shapiro.test(df$Age)

#and via a histogram
hist(df$Age)

#Pregnant vs. never pregnant
pregnant <- sum(df$Pregnancies != 0)
never_pregnant <- sum(df$Pregnancies == 0)
cat("Women who were never pregnant:", never_pregnant,
        "\nWomen who were pregnant at least once:", pregnant)

#Calculating median, mean, mode, min, max, range and standard deviation
#To do this efficiently for 5 variables, I'll first create a function
#na.rm ensures we exclude NA values
descriptive_stats <- function(x) {
  c(
    Mean = mean(x, na.rm = TRUE),
    Median = median(x, na.rm = TRUE),
    Min = min(x, na.rm = TRUE),
    Max = max(x, na.rm = TRUE),
    Range = max(x, na.rm = TRUE) - min(x, na.rm = TRUE),
    SD = sd(x, na.rm = TRUE)
  )
}

#Running the function for each of the variables
descriptive_stats(df$Age)
descriptive_stats(df$BMI)
descriptive_stats(df$Glucose)
descriptive_stats(df$BloodPressure)
descriptive_stats(df$Pregnancies)

#Visualise the data:
#When we want to visualise more than 2 pairs of variables, we can use the pairs.panels() function
install.packages("psych")
library(psych)
pairs.panels(df) #this gives us way too many charts that are hard to interpret, 
#so we'll take a different approach:

#To help create more customise visualisations, I'll install the ggplot2 package
install.packages("ggplot2")
library(ggplot2)
library(dplyr)

#Boxplot for the pregnancy variable
df %>%
  ggplot(aes(y = Pregnancies))+
  geom_boxplot()+
  theme_bw()

#Histogram function to be applied on all discrete variables
plot_histogram <- function(data, variable, title) {
  ggplot(data, aes(x = .data[[variable]]))+
  geom_histogram(binwidth = 5,
                 fill = "#dbdbdb", 
                 color = "gray")+
  labs(
    title=title,
    x = variable,
    y = frequency)+
  theme_bw()
}


#Using the function cre created to plot all variables in individual plots
plot_histogram(df, "BMI", "Distribution of BMI Measures in Participants" )
plot_histogram(df, "Age", "Distribution of Age Groups in Participants" )
plot_histogram(df, "Glucose", "Distribution of Glucose Levels in Participants" )
plot_histogram(df, "BloodPressure", "Distribution of Blood Pressure in Participants" )
plot_histogram(df, "Pregnancies", "Distribution of Number of Pregnancies in Participants" )

#The histogram isn't informative enough for showing pregnancies frequencies, so I'll use a bar chart instead
df %>%
  ggplot(aes(x = factor(Pregnancies)))+
  geom_bar(fill = "#0764e6")+
  labs(
    title = "Distribution of Number of Pregnancies",
    x = "Number of Pregnancies",
    y = "Frequency"
  )+
  theme_bw()

#I'll create also boxplots, just to see if we learn anything new
#Boxplot for the glucose variable
df %>%
  ggplot(aes(y = Glucose))+
  geom_boxplot()+
  theme_bw()

#Boxplot for the blood pressure variable
df %>%
  ggplot(aes(y = BloodPressure))+
  geom_boxplot()+
  theme_bw()

#Boxplot for the BMI variable
df %>%
  ggplot(aes(y = BMI))+
  geom_boxplot()+
  theme_bw()

#Diabetes rate per age group
#First break the data of the 'Age' variable into groups
df$AgeGroup <- cut(
  df$Age,
  breaks = c(-Inf, 29, 39, 49, Inf),
  labels = c("<30", "30-39", "40-49", "50+")
)

#See result
df %>%
  count(AgeGroup)

#Create a variable that holds the diabetes rate per age group
ageRates <- df %>%
  group_by(AgeGroup) %>%
  summarise(
    Total = n(),
    Diabetes = sum(Outcome == 1),
    DiabetesRate = 100 * mean(Outcome)
  )

#Create a chart that shows the rate per age group
ggplot(ageRates, aes(x = AgeGroup, y = DiabetesRate)) +
geom_col( fill = "#0e326b",
         position = position_dodge(width = 0.1),
         width = 0.5) +
  coord_flip()+
    labs(y="Diabetes Rate", x="Age Group", title="")+
theme_bw()

#Diabetes rate per BMI group
#First we break the data of the 'BMI' variable into groups
df$BMI_Group <- cut(
  df$BMI,
  breaks = c(-Inf, 18.5, 24.9, 29.9, Inf),
  labels = c("Underweight", "Normal Weight", "Overweight", "Obese")
)

#See result
df %>%
  count(BMI_Group)

#Create a variable that holds the diabetes rate by BMI group
BMI_Rates <- df %>%
  group_by(BMI_Group) %>%
  summarise(
    Diabetes = sum(Outcome == 1),
    DiabetesRate2 = 100 * mean(Outcome)
  )

#Create a chart that shows the rate per BMI group
ggplot(BMI_Rates, aes(x = BMI_Group, y = DiabetesRate2)) +
  geom_col( fill = "#0e326b",
            position = position_dodge(width = 0.1),
            width = 0.5) +
  coord_flip()+
  labs(y="Diabetes Rate", x="BMI Group", title="")+
  theme_bw()

#Diabetes rate per BMI group
#First break the data of the 'BMI' variable into groups
df$Preg_Group <- cut(
  df$Pregnancies,
  breaks = c(-Inf, 0, 2, 4, Inf),
  labels = c("0", "1-2", "3-4", "5+")
)

#See results
df%>%
  count(Preg_Group)

#Create a variable that holds the diabetes rate by number of pregnancies
Preg_Rates <- df %>%
  group_by(Preg_Group) %>%
  summarise(
    Diabetes = sum(Outcome == 1),
    DiabetesRate3 = 100 * mean(Outcome)
  )

#Create a chart that shows the rate per pregnancy group
ggplot(Preg_Rates, aes(x = Preg_Group, y = DiabetesRate3))+
  geom_col(fill = "#0e326b",
           position = position_dodge(width = 0.1),
           width = 0.5)+
  coord_flip()+
  labs(y="Diabetes Rates", x="Number of Pregnancies")+
  theme_bw()

#To test my hypothesis that the two variables are interchangeable -
#run a Spearman correlation test on Age and Pregnancies
cor.test(df$Age, df$Pregnancies, method = "spearman")
cor.test(df$Age, df$Pregnancies, method = "pearson")

#Moving to Inferential statistics
#Before we continue, I'll create a clean version of the dataset
#I will remove the zeros we identified earlier as not plausible, and the NA values
clean_df <- df %>%
  mutate(
    Glucose = na_if(Glucose, 0),
    BloodPressure = na_if(BloodPressure, 0),
    SkinThickness = na_if(SkinThickness, 0),
    BMI = na_if(BMI, 0)
  )%>%
  drop_na()

nrow(clean_df)

#Checking if glucose/pregnancies medians differ significantly between diabetes groups (if they are associated)
#Since EDA showed both are not normally distrbuted, we'll use a nonparametric test
wilcox.test(Glucose ~ Outcome, data = clean_df)
wilcox.test(Pregnancies ~ Outcome, data = clean_df)


#Considering CLT, we could have also used a parametric test, as we have more than 30 samples
#Just for the sake of comparison, I'll run this as well and compare the results
t.test(Glucose ~ Outcome, data = clean_df)
t.test(Pregnancies ~ Outcome, data = clean_df)


#Boxplot with both glucose and diabetes variables
ggplot(clean_df, aes(x = factor(Outcome), y = Glucose)) +
  geom_boxplot() +
  labs(x= "Diabetes outcome", y = "Glucose level") +
  theme_bw()

#Boxplot with both pregnancies and diabetes variables
ggplot(clean_df, aes(x = factor(Outcome), y = Pregnancies)) +
  geom_boxplot() +
  labs(x= "Diabetes outcome", y = "Number of Pregnancies") +
  theme_bw()

#Checking association between age group and BMI group with diabetes
#Starting with the Chi-test and then moving to a pairwise post-hoc test
#First I'll recreate the categorical variables with the clean data
clean_df$AgeGroup <- cut(
  clean_df$Age,
  breaks = c(-Inf, 29, 39, 49, Inf),
  labels = c("<30", "30-39", "40-49", "50+")
)

clean_df$BMI_Group <- cut(
  clean_df$BMI,
  breaks = c(-Inf, 18.5, 24.9, 29.9, Inf),
  labels = c("Underweight", "Normal Weight", "Overweight", "Obese")
)

chisq.test(table(clean_df$AgeGroup, clean_df$Outcome))
chisq.test(table(clean_df$BMI_Group, clean_df$Outcome))

#Now we move to the pairwise test
#First creating a contingency table
tab1 <- table(clean_df$AgeGroup, clean_df$Outcome)
tab1

tab2 <-table(clean_df$BMI_Group, clean_df$Outcome)
tab2

#Then performing the pairwise comparisons
pairwise.prop.test(
  x = tab1[,2],          # diabetes cases
  n = rowSums(tab1),     # total per group
  p.adjust.method = "bonferroni"
)

pairwise.prop.test(
  x = tab2[,2],          # diabetes cases
  n = rowSums(tab2),     # total per group
  p.adjust.method = "bonferroni"
)

#Running the Fisher's exact test for the BMI group variable
#First installing the necessary library
fisher.test(tab2)

#Checking if age is a factor in the pregnancy<>Diabetes association via boxplot
ggplot(df, aes(x = Preg_Group, y = Age)) +
  geom_boxplot()

#Checking if the mean of Glucose differ between different Age groups
kruskal.test(Glucose ~ AgeGroup, data = clean_df)

#Post-hoc pairwise test to check which group differs
pairwise.wilcox.test(
  clean_df$Glucose,
  clean_df$AgeGroup,
  p.adjust.method = "holm"
)

#Checking if age is a factor in the pregnancy<>Diabetes association logistic regression
#First running outcome vs. pregnancies
glm(
  Outcome ~ Pregnancies,
  family = binomial,
  data = df
)

#Then running outcome vs. pregnancies and age
glm(
  Outcome ~ Pregnancies + Age,
  family = binomial,
  data = df
)

#Correlation Matrix on Continuous Variables
library(dplyr)
library(ggplot2)
install.packages("corrplot")
library(corrplot)


  

#Creating a dataframe for the continuous variables for convenience
continuous_vars <- clean_df %>%
  dplyr::select(
    Pregnancies,
    Glucose,
    BloodPressure,
    SkinThickness,
    Insulin,
    BMI,
    DiabetesPedigreeFunction,
    Age
  )

correlation_matrix <- cor(
  continuous_vars,
  use = "complete.obs",
  method = "spearman"
)

#Printing the result to validate
correlation_matrix

#Creating a heatmap to visualise the correlations
corrplot(
  correlation_matrix,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  number.cex = 0.7
)


#Fitting a linear model
glucose_model <- lm(
  Glucose ~ Age + BMI + Pregnancies +
    BloodPressure + SkinThickness +
    Insulin + DiabetesPedigreeFunction,
  data = clean_df
)

#Diagnosing the model
summary(glucose_model)
coef_table_glucose_model <-summary(glucose_model)$coefficients
round(coef_table_glucose_model, 3)
#Creating diagnosis plots
par(mfrow = c(2, 2))
plot(glucose_model)

#Creating a logistic regression model to predict diabetes
m1 <- glm(
  Outcome ~ BMI + Age + Glucose,
  family = binomial,
  data = clean_df
)
summary(m1)

#Diagnose the model
#Start with the goodness to fit test, using the Hosmer-Lemeshow test
install.packages("ResourceSelection")
library(ResourceSelection)

#Running the hoslem test
hoslem.test(
  m1$y,
  fitted(m1),
  g = 10
)

#Creating a confusion matrix
#First generating predicted probabilities (between 0 and 1)
pred_prob <- predict(
  m1,
  type = "response"
)

#Convert probabilities into classifications
pred_class <- ifelse(pred_prob > 0.5, 1, 0)

#Create the confusion matrix
model_data <- model.frame(m1)
conf_matrix <- table(
  Actual = model_data$Outcome,
  Predicted = pred_class
)
conf_matrix


#Comparing 2 regression models
#First we load required package
library(MASS)

#Creating a Logistic regression model - model 1
m2 <- glm(
  Outcome ~ BMI + Age + Glucose + Pregnancies,
  family = binomial,
  data = clean_df
)

#To get coefficients so that we can calculate and compare odds ratios
summary(m2)

#Creating a Logistic regression model - model 2
m3 <- glm(
  Outcome ~ BMI + Age + Glucose + Pregnancies + BMI:Age,
  family = binomial,
  data = clean_df
)

#To get coefficients so that we can calculate and compare odds ratios
summary(m3)

anova(m2, m3, test = "LRT")

BMI_object <- clean_df$BMI
Diabetes_object <- clean_df$Outcome
wilcox.test(BMI_object ~ Diabetes_object)


citation("ggplot2")
citation("dplyr")
citation("psych")
citation("corrplot")
citation("ResourceSelection")
citation("MASS")
citation("readr")