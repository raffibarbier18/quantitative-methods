# set working directory

# load "haven" library
#install.packages("haven")
library(haven)
# read data for Spain : please download the data from google drive to run the script
esp<-readRDS("2025-01_PISA_ESP_2018_extract_S12.rds")

#BMI : body mass index
esp$STUBMI

#check the number of NA
table(is.na(esp$STUBMI))

#check the distribution
summary(esp$STUBMI)
#max 206 ??

#check ESCS
summary(esp$ESCS)

#create a subset which contains only students with valid BMI & ESCS
esp0<-esp[is.na(esp$ESCS)==F & is.na(esp$STUBMI)==F, ]
summary(esp0$STUBMI)
# with no BMI greater than 50
esp0<-esp0[esp0$STUBMI<50, ]


#check the difference of sample size
nrow(esp)
nrow(esp0)
nrow(esp)-nrow(esp0)
# 10218 students removed


# descriptive statistics for each of variables ----
## PV1MATH ----
# check the scores in MATH
summary(esp0$PV1MATH)
#a bit lower than 500

#histogram
hist(esp0$PV1MATH,breaks=50)

## BMI ----
summary(esp0$STUBMI)

## ESCS ----
summary(esp0$ESCS)
# in average, slightly positive 
hist(esp0$ESCS,breaks=50)


# school performance & BMI ----

cor(esp0$PV1MATH, esp0$STUBMI)

# negative correlation : a higher BMI = lower scores in MATHS

plot(esp0$STUBMI,esp0$PV1MATH,cex = 0.2)
abline(lm(esp0$PV1MATH ~ esp0$STUBMI),col="red")

#a simple regression analysis 
reg_math_bmi<-lm(esp0$PV1MATH ~ esp0$STUBMI)
summary(reg_math_bmi)
#negative effect of bmi on maths

# bmi and escs ----

cor(esp0$STUBMI, esp0$ESCS)

# negative correlation : a higher socio-economic and cultural index = lower BMI

# escs and math score ----
cor(esp0$PV1MATH, esp0$ESCS)
# positive correlation : a higher socio-economic and cultural index = a higher score in Maths
# simple regression 
reg_math_escs <-lm(esp0$PV1MATH ~ esp0$ESCS)
summary(reg_math_escs)

# In the end, a student with a high BMI : 
# 1) tends to get a lower score
# 2) tends to come from a lower social background 
# 3) independently, a student from a lower social background tends to get a lower score
# ==> If the students with a high BMI gets a lower score, is it because of his/her BMI ? or is it because of his/her social background ? 
# we can try to check the independent effect with a linear regression 

# regression analysis ----
reg_math_bmi_escs <-lm(esp0$PV1MATH ~ esp0$STUBMI + esp0$ESCS)
summary(reg_math_bmi_escs)

#we can chech the variation with regression table
library(modelsummary)
msummary(list(reg_math_bmi,reg_math_escs, reg_math_bmi_escs),stars = T)

# what is the conclusion ?

# Another focus : bodyimage
esp0$BODYIMA

summary(esp0$BODYIMA)


esp2<-esp0[!is.na(esp0$BODYIMA),]
# body image and BMI
cor(esp2$BODYIMA,esp2$STUBMI)
#negative correlation

reg_bi <-lm(esp2$PV1MATH ~ esp2$BODYIMA)
summary(reg_bi)

reg_bi_escs <-lm(esp2$PV1MATH ~ esp2$BODYIMA+ esp2$ESCS)
summary(reg_bi_escs)
# To go further ---- 
# does the BMI have a direct impact on school achievement ?
# maybe the BMI increases the risk of being bullied, and this  experience can have a negative effect on school achievement
# BEINGBULLIED is a quantitative index  
# check correlation
cor(esp0$BEINGBULLIED, esp0$STUBMI, use = "complete.obs")
# positive relationship 
#we can integrate a new model with bullied added to the previous model
reg_math_bmi_escs_bullied<-lm(esp0$PV1MATH ~ esp0$STUBMI + esp0$ESCS + esp0$BEINGBULLIED)

summary(reg_math_bmi_escs_bullied)
msummary(list(reg_math_bmi,reg_math_escs, reg_math_bmi_escs,reg_math_bmi_escs_bullied),stars = T)


# another analysis focusing on gender ----
# we can be interested in knowing if the negative effect of BMI is the same for female and male students 
# we can for instance think that the BMI has different social "stigmates" 

#separate the dataset into male and female students
male<-esp0[esp0$ST004D01T ==2, ]
female<-esp0[esp0$ST004D01T ==1, ]

#run the same model for both male and female students
reg_m<-lm(male$PV1MATH ~ male$STUBMI)
summary(reg_m)
reg_f<-lm(female$PV1MATH ~ female$STUBMI)
summary(reg_f)

#and compare the effect 
msummary(list(reg_m,reg_f), stars=T)

# add ESCS ----
reg_m_escs<-lm(male$PV1MATH ~ male$STUBMI + male$ESCS)
summary(reg_m_escs)
reg_f_escs<-lm(female$PV1MATH ~ female$STUBMI + female$ESCS)
summary(reg_f_escs)
msummary(list(reg_m,reg_m_escs,reg_f,reg_f_escs), stars=T)

#Separately : 
aggregate(esp2$BODYIMA ~ esp2$ST004D01T, FUN = mean)
t.test(esp2$BODYIMA ~ esp2$ST004D01T)

reg_m_bi<-lm(male$PV1MATH ~ male$BODYIMA + male$ESCS)
summary(reg_m_bi)
reg_f_bi<-lm(female$PV1MATH ~ female$BODYIMA + female$ESCS)
summary(reg_f_bi)

msummary(list(reg_m_bi,reg_f_bi), stars=T)
