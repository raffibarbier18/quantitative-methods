# Session 11  : Linear regression analysis 2 

# Working Directory ----

#Download all files from Google Drive and place them in a specific folder

#set up working directory : use the folder as working directory

#change working directory
#Indicate the "Path" below
#setwd()

#how to find the path ? 
# session > Set Working Directory > Choose Directory
# Create manually a folder for this course
# and Use the folder as the Working Directory


# load the data ----
# use readRDS() to read PISA_2018_fr.rds
pisa <- readRDS("PISA_2018_FR_extract_S10.rds")

#load "haven" package needed to avoid errors with pisa data (labelled variables)
#install.packages("haven")
library(haven)

# multiple regression analysis ----
#lm() function can take multiple independent variables in its model
#With a multiple regression model, we try to identify the effect of each variable independently
#Ex) If an immigrant student has a lower score, is it because of the immigrant background?
# or is it because the immigrant students are characterized by a lower social background ?
# ==> is there any specific "immigrant" effect ? 

#lower score of immigrants : 1 = native, 2= second generation (born in the country), 3= first generation(born abroad)
aggregate(pisa$PV1READ ~ pisa$IMMIG, FUN=mean)

#lower ESCS of immigrants
aggregate(pisa$ESCS ~ pisa$IMMIG, FUN=mean)

#correlation between score and ESCS
cor(pisa$ESCS, pisa$PV1READ, use="complete.obs")

#a simple linear regression with only IMMIG
reg_immig<-lm(pisa$PV1READ ~ as.factor(pisa$IMMIG))
summary(reg_immig)

#a multiple linear regression with IMMIG and ESCS : assess the effect of each variable independently 
reg_immig_escs<-lm(pisa$PV1READ ~ as.factor(pisa$IMMIG)+pisa$ESCS)
summary(reg_immig_escs)


#use model summary package ----
#install a package called "modelsummary" & rstudioapi
install.packages("modelsummary")
install.packages("rstudioapi")
library(modelsummary)
#The code below create a "list" object (another type of R object which independently stores multiple R objects)
# The package "modelsummary" uses a list of models to make a table
reg_list<-list(reg_immig, reg_immig_escs)
summary(reg_immig_escs)

#embedded model comparison
msummary(list(reg_immig,reg_immig_escs), stars=T)
## Comparing both: the second model treats 

#we observe that the number of obs is not identical because of the missing values for ESCS
#the comparison is not strict if we are not using the same observations
table(is.na(pisa$ESCS))
#create a subgroup without missing value
sub_pisa<-pisa[is.na(pisa$ESCS)==F,]
nrow(sub_pisa) #6176 obs

#rerun the models
sub_reg_immig<-lm(sub_pisa$PV1READ ~ as.factor(sub_pisa$IMMIG))
sub_reg_immig_escs<-lm(sub_pisa$PV1READ ~ as.factor(sub_pisa$IMMIG)+sub_pisa$ESCS)
msummary(list(sub_reg_immig,sub_reg_immig_escs), stars=T)

# R² in multiple linear regression ----
# R² indicates the % of variance accounted for by the model.
# If we increase the number of independent variables (we take into account more factors in the model),
# R² should increase, as the model will fit the observations better.
# Even a random variable can always "contribute" to improve the model by chance.

#we will check how R² changes when comparing different models
#MLR(multiple linear regression)

# Question ----
# we will be checking the impact of : 
# PARED : parental education 
# HISEI : parental occupation 
# REPEAT : the student repeated a grade

#In order to use the same number of observations, we create a new subset
sub_pisa2<-pisa[!is.na(pisa$PARED)&!is.na(pisa$HISEI)&!is.na(pisa$REPEAT),]

# Q1 ----
# run a linear regression model : PV1MATH explained by PARED
#m1 : only PARED(parental education)
m1<-lm(sub_pisa2$PV1MATH ~ sub_pisa2$PARED)
summary(m1)
# Q2 ----
# run a linear regression model : PV1MATH explained by HISEI
#m2 : only HISEI(parental highest occupational index)
m2<-lm(sub_pisa2$PV1MATH ~ sub_pisa2$HISEI)
summary(m2)

# Q3 ----
#Make a short comment by comparing the previous two results 
modelsummary(model =list(m1,m2),stars = TRUE)
# We observe that the both variables have significant effect on MATH score.
# Since PARED (unit in year) and HISEI (special index) are measured in different units,
# we cannot compare the effect size : 1 year change in PARED = 11.899 v.s. 1 point change in HISEI = 1.805
# we cannot say that PARED has a bigger impact on score. 
# When comparing the R²(6.4% v.s. 18.2%), we actually observe that HISEI is a variable which contributes more to explain the variation in Math scores 

# Q4 ----
# run a multiple linear regression model : PV1MATH explained by PARED & HISEI
#m3 : PARED + HISEI
m3<-lm(sub_pisa2$PV1MATH ~ sub_pisa2$PARED + sub_pisa2$HISEI)
summary(m3)

# Q5 ----
# run a multiple linear regression model : PV1MATH explained by PARED & HISEI & REPEAT
#m4 : PARED + HISEI + REPEAT(repeating grade)
m4<-lm(sub_pisa2$PV1MATH ~ sub_pisa2$PARED + sub_pisa2$HISEI + sub_pisa2$REPEAT)
summary(m4)

# Q6 ----
#make a summary table to compare the previous 4 models and make a short comment especially on the way R² varies from a model to another.
msummary(list(m1, m2, m3, m4), stars=T)
# When PARED is the only varialbe in the model, its effect is esmated to 11.899 (m1). However, in the last model, its effect is only 3.133.
#the way the PARED's coefficient decreases is often described as "captured" by other independent variables.
#This means that due to the correation between PARED and HISEI,
#a part of PARED's effect was captured by HISEI when the latter was introduced in the model
#a rather tight correlation PARED and HISEI
cor(sub_pisa2$HISEI,sub_pisa2$PARED,use="complete.obs")
#a weaker but still non negligeable correlation HISEI and REPEAT
cor(sub_pisa2$HISEI,sub_pisa2$REPEAT,use="complete.obs")

# Concerning R², we see between m2 and m3, the introduction of PARED (m3) in addition to HISEI (m2) does not change a lot.
# It means that (even though each variable has a significant effect), the model's explanatory power remains the same.
# This is mainly because PARED and HISEI cover the same aspect of the issue (= both deals with the social background).
# However, the introduction of REPEAT increases greatly the R² ; this contributes to explain the Math score from another standpoint (student's past experience)

# Collinearity/Multicollinearity of independent variables ----
#Let's say we create a new index by adding CULTPOSS and WEALTH to describe "cultural and economic" characteristics of students.
pisa$new_index <- pisa$CULTPOSS + pisa$WEALTH
#we introduce this variable in a model while keeping CULTPOSS and WEALTH
m5<-lm(pisa$PV1READ ~ pisa$HISEI + pisa$CULTPOSS + pisa$WEALTH + pisa$new_index)
summary(m5)
#==> this is called a perfect collinearity, and a regression model is not capable of finding "new_index"'s effect while keep other variables equal.
#e.g. if two students have wealth =1 and cultposs = 2, those students have necessarily the same new_index.
# We cannot identify the effect of new_index since no variation is observed when wealth and cultposs are fixed.

# Imperfect collinearity
# Even though collinearity is not perfect (one variable can be mathematically and systematically explained by other variables),
# when the relation is close of collinearity, the regression's output might lead to a wrong estimae.
# In PISA, HOMEPOS is an index of household's economic level described by a set of "objects in possession".
# HOMEPOS is constructed both from items of cultural possessions (CULTPOSS) and other objects (used in WEALTH)
# Even though HOMEPOS is not to equal to CULTPOSS + WEALTH, the relation is extremely close to be collinear
# some visual plots
plot(pisa$CULTPOSS, pisa$HOMEPOS)
plot(pisa$WEALTH, pisa$HOMEPOS)
#sum of CULTPOSS and WEALTH
plot(pisa$CULTPOSS+pisa$WEALTH, pisa$HOMEPOS)
cor(pisa$CULTPOSS+pisa$WEALTH, pisa$HOMEPOS,use="complete.obs")

m6<-lm(pisa$PV1READ ~ pisa$CULTPOSS)
m7<-lm(pisa$PV1READ ~  pisa$CULTPOSS + pisa$WEALTH)
m8<-lm(pisa$PV1READ ~ pisa$CULTPOSS + pisa$WEALTH + pisa$HOMEPOS)
msummary(list(m6,m7, m8),stars = T)

#Q7 ----
#test the 3 following models and interpret the result (make a short comment)
#model1 : pisa$PV1READ ~ pisa$ESCS
#model2 : pisa$PV1READ ~ pisa$ESCS + pisa$HOMEPOS
#model3 : pisa$PV1READ ~ pisa$ESCS + pisa$HOMEPOS + pisa$PARED

q7m1 <- lm(pisa$PV1READ ~ pisa$ESCS)
q7m2 <- lm(pisa$PV1READ ~ pisa$ESCS + pisa$HOMEPOS)
q7m3 <- lm(pisa$PV1READ ~ pisa$ESCS + pisa$HOMEPOS + pisa$PARED)
msummary(models = list(q7m1,q7m2,q7m3), stars = T)

#Q8 ----
#The script below tries to see the correlation between PV1READ and "PARED" while keeping the variation of ESCS within a limited range.
#check the distribution of ESCS
summary(pisa$ESCS)
#Create a subset of students whose ESCS is between the median and the mean (the most central values)
middle_escs<-pisa[pisa$ESCS<=-0.02545 & pisa$ESCS>=-0.10931,]
#plot and add regression line
plot(middle_escs$PARED,middle_escs$PV1READ)
abline(lm(middle_escs$PV1READ ~ middle_escs$PARED),col="red")
#Make a short comment by comparing the graph and the regression analysis's output obtained in the previous question 

#we see in the last example that when controlling for ESCS and HOMEPOS, PARED has a 'negative' impact of ESCS
#In the plot above, we "controlled manually for" ESCS, and checked the impact of PARED on READing score among students with more or less the same ESCS.
#we observe that there is a 'negative' effect as showed in the previous example.
# However, this plot also draws our attention since : 
# - actually PARED (highest parental education in years) can take a only a limited number of values 
# - parents with 14 years of education seems to have positive impact while parents with 15 don't : non linear relationship
# - we can also think that depending on the age/generation of parents, the same diploma does not have the same meaning. 

#Q9 ----
# To further question the variable "PARED" ="index of highest education level of parents" which was "recoded into estimated number of years of schooling"
# Check the frequency distribution of "PARED" and make a comment on the limit of this variable.
# (Is this variable a good index/indicator to see the variation among students?)
table(pisa$PARED)

#we see that this variable, which is "quantitative", can actually take a very limited number of values.
# for a quantitative variable, we should normally use "histogram" but for this type of variable (discrete variable with a limited number of values)
# we can use "table()" function, commonly used for a categorical variable.
# this confirms the observation we did in the previous question ; PARED might not be detailed enough to see subtle differences.

#Q10 ----
#Compare the three following models and interpret the effect of gender
#creation of dummy variable for female
pisa$female[pisa$ST004D01T==1]<-1
pisa$female[pisa$ST004D01T==2]<-0
#model 1 
q10m1<-lm(pisa$PV1MATH ~ pisa$female)
#model 2
q10m2<-lm(pisa$PV1MATH ~ pisa$REPEAT)
# write the model 3 which will use both female and REPEAT in the same model
# name the model as q10m3

q10m3 <- lm(pisa$PV1MATH ~ pisa$female + pisa$REPEAT)
#make a regression table which compares 3 models from above and make a short comment
msummary(models= list(q10m1, q10m2,q10m3), stars = T)

#relationship between gender and repeat
prop.table(table(pisa$female, pisa$REPEAT),margin = 1)*100

#the script above shows a relationship between gender and REPEAT. 
#Explain why the effect of "female" increased in the 3rd model of Q9 by taking the result shown by the script above.

#we actually see that repetition of a grade is more frequent among male students compared to female students.
#when we use only 'female' in the model (m1), the effect of female (= 4.5 points in favor of male) is not significant at 0.05 (only significant at 0.1 ~ 10%).
# However, from m2 and m3, we know that REPAT has a negative impact on the score.
# As prop.table shows above, male students experienced more frequently a grade repetition.
# Therefore, in theory, given the higher proportion of REPEAT, male students should have obtained a much lower score.
# After controlling for REPEAT, the independent or pure effect of female should be bigger "-13" instead of "-4" to "compensate" the female students' advantaged situation in terms of REPEAT.
#Q11 -----
#Run the following model and interpret the result (make a short comment on some aspects you find interesting)
# pisa$PV1MATH ~ pisa$ST004D01T(gender) + pisa$IMMIG + pisa$REPEAT  + pisa$ST003D02T (birth month) + pisa$ESCS
# Make sure that the categorical variables are correctly specified (see "use of a categorical variable" above)

m<-lm(pisa$PV1MATH ~ as.factor(pisa$ST004D01T) + as.factor(pisa$IMMIG) + as.factor(pisa$REPEAT)  + pisa$ST003D02T + pisa$ESCS)
summary(m)


