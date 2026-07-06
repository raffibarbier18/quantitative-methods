# Session 10 : ----
#change working directory
#Indicate the "Path" below
#setwd()

#Clean everything
rm(list=ls())

# read and save data with R ----
# load the data ----
# install "haven" package necessary to avoid error with the labelled data
install.packages("haven")
library(haven)

# use readRDS() to read PISA_2018_FR_extract_S10.rds
pisa <- readRDS("PISA_2018_FR_extract_S10.rds")

#how to save "pisa" as a new file 
#read.csv() is the function  to read
#write.csv() is the function to write = create a new file
#the function has two important arguments : 
#1 : the R object to be saved
#2 : the file name created with the saved object
# write.csv(pisa, "fr_save_test.csv") ==> we will save fr (R object which exists only within R Studio) as "fr_save_test.csv" file on your local computer.
write.csv(pisa, "fr_save_test.csv")

#Find the saved file : the file is created and saved within the working directory.


## different formats ----
#a) csv : a common format because it can be easily read by statistical softwares: write.csv()
#b) excel (xlsx): a common format, particularly easy to visualize the data
# but Excel is not a free software and specific packages ("writexl","xlsx", etc.)should be installed in R
# install "writexl" to create an excel file
install.packages("writexl")
#load the package in the current session
library(writexl)
#then write_xlsx(pisa, "fr_save_excel.xlsx")
write_xlsx(pisa, "fr_save_excel.xlsx")

#c) rds : a specific format for R : only handled by people using R, but extremely useful because of the store size and the compatibility (type of variables etc.)
#saveRDS(OBJECT_NAME, "filename_to_be_saved.rds")
#saveRDS(pisa, "fr_save_R.rds")
saveRDS(pisa, "fr_save_R.rds")


## read different formats ----
#we also receive data in different formats 
# a) csv : read.csv("filename")
# b) excel: read_xl("filename") from "readxl" package
# ==> we can also convert xlsx into csv using Excel and then read with csv
# c) rds : readRDS("filename")
#example : test<-readRDS("fr_save_R.rds")

# d) other formats coming from other statistical softwares : dta(Stata), sav(SPSS), sas7bdat(SAS)
#==> they are handled with specific and diverse packages : "foreign", "haven", etc..

# e) other specific formats coming from computer science : html, xml, json, txt, etc.
# ==> they can be handled with specific and diverse packages : "rvest", "XML", "jsonlite", etc.

# R Studio integrates a user-friendly function to import a dataset:
# From a tool bar, File > Import Dataset > From ....

## Find the saved rds file in your folder (working directory) ----
# and compare the file size with the original csv data in csv



# Missing values in R ----
# there are different sources of missing value : 
# 1) the question was not asked : error in the software of the questionnaire
# 2) the respondent refused to answer : refusal = explicit no answer
# 3) the respondent did not answer : implicit no answer
# 4) Missing values by default : the question on salary only for those having declared an income
# ==> There are a great number of approaches to do with the missing values, but we would like to store the data as "detailed/complete" as possible
# In ESS, we have "Refusal", "Don't know", "No answer" etc.
# This is important because people with missing values have specific characteristics  ==> a source of bias
# Ex ) No answer on salary : Low salary / High salary
# There is a great number of studies on how to deal with missing values : 

## missing value and NA in R ----
# A great number of surveys use a numerical coding for missing values (8 = Refusal, etc.)
# These values should be filtered for mathematical operations : ex = remember 6666 for netustm etc.
# In R, there is a specific coding for missing values called "NA". 
# NA, written without quotation because it is a predefined value, has a specific behavior in different functions.
# Create an object "x" containing NA
x <-NA
#display x
x
#create a vector v containing 5 NA, 2 "France", and 1 "Italy"
v<-c(NA,NA,NA,NA,NA, "France","France","Italy")
v

#frequency table of v 
table(v, useNA = "always")
#missing values are not displayed by table function by default
?table

#v has a specific argument "useNA" which takes specific options from "no","ifany","always".
table(v, useNA ="ifany")

#another vector v2 with 1 missing value, and a sequence of values from 1 to 5.
v2<-c(NA, 1:5)
v2
#average of this vector 
mean(v2)
#mean function cannot be directly used in presence of NA
?mean
#mean function has an argument "na.rm" = NA remove
# should be TRUE to remove NAs
mean(v2, na.rm =T)

## detecting NA with is.na() function ----
#is.na() function checks if the value is equal to NA
# the answer is returned as TRUE/FALSE
is.na(v)
#table + is.na() to count the NAs
table(is.na(v))

# subset when there are NAs -----
#check if there are missing values in ESCS
table(is.na(pisa$ESCS))
# 132 values

#Create subset with positive ESCS : 
positive <-pisa[pisa$ESCS>0,]

#check if missing values are there in this new positive data.frame
table(is.na(positive$ESCS))
# NA are included by default.....
# Furthermore, it is actually not the inclusion of people with ESCS = NA, but rather NA (all variables) included
# ==> this can be troublesome in some cases 

# Use of "is.na()" to select
positive2<-pisa[pisa$ESCS>0 & is.na(pisa$ESCS)==F, ]

#check 
nrow(positive)
nrow(positive2)

nrow(positive) -nrow(positive2)
# merge ----
# Sometimes, we need to combine two independent datasets : 
# ex : you have a survey data of individuals
# and you want to get information on the local socio-economic context
# Do people living in an area with a high unemployment rate vote less ?
# Those variables describing the local context are usually not included in the survey
# (we do not ask respondents the local unemployment rate)
# But we can find the data from other public institutions 
# and combine the data with your survey
# the process is called "merge" (or join)
# In order to merge two datasets, we need a common "key" or "identifier"
# that uniquely allows to match the two datasets
# in the above case, the key will be the city ID
# we take the respondent's city ID, and find the corresponding ID 
#in the data describing cities
# and then attach the city's unemployment rate to the individual
# this operation is automatically done for all individuals by R
# the function is "merge(A, B , by = "key")
# where A and B are datasets, and by argument requires the key

## load the data "PISA_2018_FR_school.rds" and name it as "school" 
school <-readRDS("PISA_2018_FR_school.rds")

## merge the school data with the individual data 
stu_school <- merge(pisa, school, by = "CNTSCHID")

## using "aggregate" function, find the mean score of PV1MATH 
#according to the private/public status of the school
# the variable is "SC013Q01TA" : 1 = public, 2 = private
aggregate(stu_school$PV1MATH ~ stu_school$SC013Q01TA, FUN = mean)
stu_school$PV1MATH

# linear regression analysis ----
# before any linear regression analysis, it is important to make a visualization with plot()
plot(pisa$ESCS, pisa$PV1MATH)
#lm() : linear models
# Regression anslysis is based on a "model" : "Dep. var ~ Ind. var"
#1) we can give dataframe$variable directly in the model
lm(pisa$PV1MATH ~ pisa$ESCS)

#2) we can only give variables names and then use the argument "data"
lm(PV1MATH ~ ESCS, data=pisa)

#we can add a regression line to the plot
plot(pisa$ESCS, pisa$PV1MATH, pch=16,cex=0.4)
abline(lm(pisa$PV1MATH ~ pisa$ESCS),col="red")


#the default output of lm() is limited
#we save the output as a new object "reg"
reg<-lm(pisa$PV1MATH ~ pisa$ESCS)

#then we use "summary()" to this object to get a detailed output
summary(reg)
## Residuals: How far each value is to the line of best fit
## Standard Error: If you take other samples, what is the likelihood of achieving the same estimate?
 ## A measure of how precise a sample is
## Probability = p value, in this case statistically significant
## R^2: the % of variances the model explains --> the difference between model and obvservation
 ## R^2 = 77% --> ESCS predicts 77% of math score inequality
# Q1 Test a regression model studying the relationship between ESCS and the scores in reading ----
regread <- lm(pisa$PV1MATH ~ pisa$ESCS)
summary(regread)

# Q2 Test a regression model studying the relationship between ESCS and the scores in science ----
regscie <- lm(pisa$PV1SCIE ~ pisa$ESCS)
summary(regscie)
regmath <- lm(pisa$PV1MATH ~ pisa$ESCS)
summary(regmath)



# Q3 Compare the results of 3 models :  MATH~ ESCS, READ ~ ESCS  &  SCIE~ ESCS ----
##==> does the socioeconomic & cultural background matter ?
#==> Is the effect of the socioeconomic & cultural background different according to the subject ?



# Q4 ----
# Compare the following models and interpret the results
# Model 1 : reading score by Parental Occupation Index
regPOI <- lm(pisa$PV1READ ~ pisa$HISEI)
summary(regPOI)
# model 1 : PV1READ ~ HISEI
# Model 2 : reading score by Cultural possession index
# model 2 : PV1READ ~ CULTPOSS
regCULTPOSS <- lm(pisa$PV1READ ~ pisa$CULTPOSS)
summary(regCULTPOSS)
# ==> Interpret the results 



# Unit of analysis ---- 
# The slope in a regression analysis is the change 
# for a 1 unit increase in the independent variable
# One should always be careful and check what a "1 unit increase" really is.

#Ex : We create ESCS on a larger scale by multiplying the value by 100
pisa$ESCS100<-pisa$ESCS*100
summary(lm(pisa$PV1MATH ~ pisa$ESCS)) # coef : 48.415
summary(lm(pisa$PV1MATH ~ pisa$ESCS100)) # coef : 0.4815
# Coefficient : the effect of a 1 unit increase.
# ==> With a new 100 scale, 1 unit increase in ESCS100 is "easier" and therefore has a smaller effect (simply divided by 100)


#Q5 Test a following model and interpret the result: ----
# PV1SCIE ~ Birth Month (pisa$ST003D02T)
summary(lm(pisa$PV1SCIE ~ pisa$ST003D02T))


#Q6 the following code create a random sample of 150 individuals from pisa ----
set.seed(103)
sample<-pisa[sample(1:nrow(pisa), 150),]
#the number of individual in the new subset "sample" is only 150
nrow(sample)
# test the same model as the previous question and interpret the result
#store the regression output as mbms
mbms <- (lm(sample$PV1SCIE ~ sample$ST003D02T))
summary(mbms)
# Q7 compare the result of the previous 2 models : the original sample v.s. 150 sample ----
#Even though the effect is similar in two models, the second one is not significant due to the small sample size.
#This means that when the sample size is small, it is more difficult to be sure of the statistical significance. 

# Use of a categorical variable in regression analysis ----
# As explained above, the coefficient of a regression analysis is the change associated with "1 unit" change.
# This supposes that the change of ESCS from 0 to 1, and the change of ESCS from 2 to 3 has the same effect.
# This mathematical relationship is not valid with a categorical variable where each category is not given on a linear scale.
#Ex : Marital Status : 1 = Single , 2 = married, 3 = divorced, etc.
# For this reason, use of categorical variable in regression analysis is very specific.
# We define a "reference category" (or "baseline category"), and measures the effect of other categories in comparison with the reference
# Ex : Effect of "married" rather than "Single" on the job market participation
# ==> The effect of a specific category is defined relatively to another category

# Use of factor : Since a categorical variable can be coded with numerical values, 
# we need to convert a "integer" class variable into a factor so that the categories are correctly specified in the model.
# Ex : gender = ST004D01T : 1 = female, 2 = male
pisa$factor_gender<-as.factor(pisa$ST004D01T)
levels(pisa$factor_gender)<-c("Female","Male")
reg_gender <-lm(pisa$PV1READ ~ pisa$factor_gender)
summary(reg_gender)

# In the output, "pisa$genderMale" indicates the effect of "category=Male" from the variable "gender" (in comparison with the reference category, which is category=Female).
# The negative and significant value suggests that boys tends to have a significantly lower score in reading than girls.

# In econometrics, we talk about "dummy variables", which is a binary 0/1 coding for categorical variables.
# example "creation of gender dummy variable" : for "female", we give 0 to Male and 1 to Female
pisa$female[pisa$ST004D01T==1] <- 1
pisa$female[pisa$ST004D01T==2] <- 0

# we make a scatterplot of gender and PV1MATH :
plot(pisa$female, pisa$PV1READ)
abline(lm( pisa$PV1READ ~ pisa$female ), col="red")

# Q8. Test the effect of gender on PV1MATH, PV1READ, PV1SCIE with a regression model
# interpret the result
gender_read <- (lm(pisa$PV1READ ~ pisa$female))
summary(gender_read)
gender_math <- (lm(pisa$PV1MATH ~ pisa$female))
summary(gender_math)
gender_scie <- (lm(pisa$PV1SCIE ~ pisa$female))
summary(gender_scie)
  
# Note that a simple linear regression with a categorical variable (with only 2 categories) is mathematically close to t.test()
# check out the p-value for the coefficient of the regression analysis (testing if the effect of gender is different from 0) and
# the p-value for t.test (testing if the difference in the means is different from 0)
t.test(pisa$PV1MATH ~ pisa$female,var.equal=T)


# Q9  Test if the effect of ESCS on school performance in READ is different for native and non-native students ----
# The script below will create a binary coded variable for native students (1 if native, 0 if first or second generations or unknown)
pisa$native[pisa$IMMIG==1]<-1
pisa$native[pisa$IMMIG!=1]<-0
# test the effect of this binary variable on scores in reading annd interpret the result
native_read <- lm(pisa$PV1READ ~ pisa$native)
summary(native_read)
# Q10 Convert the original variable 'IMMIG' into a factor variable, and use is in a regression model and interpret the result ----
pisa$factor_immig <- as.factor(pisa$IMMIG)
native_read_factor <- lm(pisa$PV1READ ~ pisa$factor_immig)
summary(native_read_factor)

table(pisa$factor_immig)
