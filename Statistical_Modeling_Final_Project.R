#Loading Library
library(readr)
library(dplyr)
library(ggplot2)
library(corrplot)
# Download data from this link
#https://www.kaggle.com/datasets/abdallahwagih/mall-customers-segmentation

#Loading the data
c <- read.csv("C:/Users/patel/Documents/GISMA_DI/R/Mall_Customers.csv")


#
head(c)
str(c)

#missing value checked and remove
colSums(is.na(c))

#removing customer id , not usefull
c <- c %>% select(-CustomerID)

# Checking Duplication 
sum(duplicated(c))


#summary decriptive statistics
summary(c)


# Histogram: Age
hist(c$age,
     main = "Age Distribution",
     xlab = "Age",
     col = "lightblue",
     border = "black")

# Histogram: Annual Income
hist(c$annualIncome,
     main = "Annual Income Distribution",
     xlab = "Annual Income (k$)",
     col = "lightgreen",
     border = "black")

# Histogram: Spending Score
hist(c$spendingscore,
     main = "Spending Score Distribution",
     xlab = "Spending Score (1–100)",
     col = "red",
     border = "black")

# Boxplot: Spending by Gender
boxplot(spendingscore ~ gender,
        data = c,
        main = "Spending Score by Gender",
        col = c("orange", "skyblue"))



#customer by gender 
ggplot(c, aes(x = gender, fill = gender)) + geom_bar() + labs(title="Customer count by gender", x = "Gender" , y = "Count") + theme_minimal()

#Boxplot income by gender
ggplot(c, aes(x = gender, y = annualIncome , fill = gender)) + geom_boxplot() + labs(title="annual income by gender", x = "Gender" , y = "Annual_Income") + theme_minimal()

#Scatterplot with regression line income vs spending
ggplot(c, aes(x = annualIncome, y = spendingscore , color = gender)) + geom_point(alpha=0.8) + geom_smooth(method = "lm", se = FALSE, color = "green")+labs(title="annual income vs Spending Score", x = "Annual Income" , y = "Spending Score") + theme_minimal()

#Correlation Heatmap
num_vars <- c [, c("age", "annualIncome", "spendingscore")]
cor_matrix <- cor(num_vars)
corrplot(cor_matrix, method = "color", addCoef.col = "red", tl.col = "red", tl.srt = 45, title = "correlation heatmap", mat = c(0,0,3,0))

#Hypothesis Test

#1.Gender vs spending Score
   #1.1 T test
t.test(spendingscore ~ gender, data=c)

   #1.2 Regression
summary(lm(spendingscore ~ gender, data=c ))

  #1.3 Anova
summary(aov(spendingscore  ~ gender, data = c))
anova(lm(spendingscore  ~ gender, data = c))

#2. Income vs spending score

    #2.1 T test
#not possible because both are numerical

    #2.2 Regression
summary(lm(spendingscore ~ annualIncome, data=c ))
    
    #2.3 Anova
summary(aov(spendingscore  ~ annualIncome, data = c))
anova(lm(spendingscore  ~ annualIncome, data = c))


#3. Age group vs spending score
        #3.1 T test
#not possible because both are numerical

       #3.2 Regression
summary(lm(spendingscore ~ age, data=c ))

      #3.3 Anova
summary(aov(spendingscore  ~ age, data = c))
anova(lm(spendingscore  ~ age, data = c))


#4. Gender and income
     # 4.1 T-test
t.test(annualIncome ~ gender, data=c)

    #4.2 Regression
summary(lm(annualIncome ~ gender, data=c ))

     #4.3 Anova
summary(aov(annualIncome  ~ gender, data = c))
anova(lm(annualIncome  ~ gender, data = c))

#5. Predicting spending score

    #5.1 T test
#not possible because both are numerical

    #5.2 Regression
summary(lm(spendingscore ~ age, data=c ))

    #5.3 Anova
summary(aov(spendingscore  ~ age, data = c))
anova(lm(spendingscore  ~ age, data = c))












