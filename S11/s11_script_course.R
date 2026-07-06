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

#embedded model comparison
msummary(list(reg_immig,reg_immig_escs), stars=T)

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
# only the script to run the model + summary() to check the result (interpretation in Q3)
m1 <- lm(sub_pisa2$PV1MATH ~ sub_pisa2$PARED)
msummary(m1, stars=T)

# Q2 ----
# run a linear regression model : PV1MATH explained by HISEI
#m2 : only HISEI(parental highest occupational index)
m2 <- lm(sub_pisa2$PV1MATH ~ sub_pisa2$HISEI)
msummary(m2, stars = T)

# Q3 ----
#Make a short comment by comparing the previous two results using "modelsummary()"
modelsummary(model = list(m1, m2), stars=T)

# Q4 ----
# run a multiple linear regression model : PV1MATH explained by PARED & HISEI
#m3 : PARED + HISEI
m3 <- lm(sub_pisa2$PV1MATH ~ sub_pisa2$PARED + sub_pisa2$HISEI)
msummary(m3, stars = T)

# Q5 ----
# run a multiple linear regression model : PV1MATH explained by PARED & HISEI & REPEAT
#m4 : PARED + HISEI + REPEAT(repeating grade)
m4 <- lm(sub_pisa2$PV1MATH ~ sub_pisa2$PARED + sub_pisa2$HISEI + sub_pisa2$REPEAT)
msummary(m4, stars = T)



# Q6 ----
#make a summary table to compare the previous 4 models and make a short comment especially on the way R² varies from a model to another.
modelsummary(list(m1,m2,m3,m4), stars = T)
msummary(list(m1,m2,m3,m4), stars = T)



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
# when the relation is close of collinearity, the regression's output might lead to a wrong estimate.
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

model1 <- lm(pisa$PV1READ ~ pisa$ESCS)
model2 <- lm(pisa$PV1READ ~ pisa$ESCS + pisa$HOMEPOS)
model3 <- lm(pisa$PV1READ ~ pisa$ESCS + pisa$HOMEPOS + pisa$PARED)

msummary(list(model1, model2, model3), stars=T)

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
# For the average person, increased parental education actually has a negative impact on PV1READ scores,
# consistent with the graph

#Q9 ----
# To further question the variable "PARED" ="index of highest education level of parents" which was "recoded into estimated number of years of schooling"
# Check the frequency distribution of "PARED" and make a comment on the limit of this variable.
# (Is this variable a good index/indicator to see the variation among students?)
table(pisa$PARED) ##it is discrete, meaning that it may not be the best in ascertaining parental education level effects on student achievement, as it misses out on important nuances.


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
#make a regression table which compares 3 models from above and make a short comment
q10m3 <- lm(pisa$PV1MATH ~ pisa$female + pisa$REPEAT)
msummary(q10m3, stars=T)
msummary(list(q10m1, q10m2, q10m3), stars = T)
prop.table(table(pisa$female, pisa$REPEAT),margin = 1)*100

#Q11 -----
#Run the following model and interpret the result (make a short comment on some aspects you find interesting)
# pisa$PV1MATH ~ pisa$ST004D01T(gender) + pisa$IMMIG + pisa$REPEAT  + pisa$ST003D02T (birth month) + pisa$ESCS
# Make sure that the categorical variables are correctly specified (see "use of a categorical variable" above)
m<-lm(pisa$PV1MATH ~ as.factor(pisa$ST004D01T) + as.factor(pisa$IMMIG) + as.factor(pisa$REPEAT)  + pisa$ST003D02T + pisa$ESCS)
msummary(m)


