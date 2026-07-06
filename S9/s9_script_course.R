# Session 9  : Bivariate statistics : two quantitative variables

# Working Directory ----

#Download all files from Google Drive and place them in a specific folder
#how to find the path ? 
# session > Set Working Directory > Choose Directory
# Create manually a folder for this course
# and Use the folder as the Working Directory

#set up working directory : use the folder as working directory
# load the data ----

#Clean everything
rm(list=ls())

pisa <-read.csv("PISA_2018_FR_extract.csv")
#the data contains : 6308 FR students who took part in PISA in 2018
colnames(pisa)

## IMMIG:
  ## 1	Native
  ## 2	Second-Generation
  ## 3	First-Generation

# CNT                            Country code 3-character
# CNTSTUID                               Intl. Student ID
# ST003D02T          Student (Standardized) Birth - Month
# ST004D01T                 Student (Standardized) Gender
# IMMIG                          Index Immigration status
# ESCS      Index of economic, social and cultural status
# PV1MATH                Plausible Value 1 in Mathematics
# PV1READ                    Plausible Value 1 in Reading
# PV1SCIE                    Plausible Value 1 in Science

# Q1. Open the codebook "PISA2018_CODEBOOK.xlsx" and go to the sheet "Student questionnaire data files" ----
# Find the variable "IMMIG" and explain how it is coded.

str(pisa)
table(pisa$IMMIG)
## IMMIG = Index immigration status, coded as numeric and categorical with min-max --> 1-3
## 1	Native
## 2	Second-Generation
## 3	First-Generation



# Q2. Find how this variable "IMMIG" was created (what do  they mean by "Native" ? ) ----
# This detailed information is not given within the codebook ; you have to find online
  ## immigrant background only has to do with country of birth, and not nationality


## Q3. calculate the average Math score by immigration background  ----
aggregate(pisa$PV1MATH ~ pisa$IMMIG, FUN = mean)


# Graphical representation----
#boxplot by group
#boxplot(QUANTITATIVE ~ CATEGORICAL)
boxplot(pisa$PV1MATH ~ pisa$IMMIG)

# Q4 ----
# Run a t.test to check if there is a significant gender gap in Maths in France
t.test(pisa$PV1MATH ~ pisa$ST004D01T) ##tilde means "by". So this one is asking for average math score by gender, and
                                    
t.test(pisa$ST004D01T, pisa$PV1MATH)  ## the other one is asking for t test between average math score and average gender

## bivariate analysis : 2 quantitative variables----
#we would like to know more about PISA scores:
#function "summary()" can summarize a quantitative variable
summary(pisa$PV1MATH)

#check the distribution of a quantitative variable
#histogram : approximate representation of the distribution of numerical data
#hist()
hist(pisa$PV1MATH)

# Q5. Find what "ESCS" stands for and what it represents ----
  ## Combines parental education, occupation, and home possession
  ## A desk to study at? A room of your own? A computer you can use for school work?
  ## A quiet place to study? Educational software? TV? Cars? etc. etc.

summary(pisa$ESCS)

#visualize the relationship between 2 quantitative variables
#a type of graphical plot, called a scatterplot, that
#portrays bivariate relations between quantitative variables.
#plot(VAR1, VAR2)
plot(pisa$ESCS, pisa$PV1MATH)

#you can change the marker with the argument "pch"
plot(pisa$ESCS, pisa$PV1MATH,pch=20)

#you can change the marker size th the argument "cex"
plot(pisa$ESCS, pisa$PV1MATH,pch=20, cex=0.2)

#Description of the relation between quantitative variables
#correaltion can be measured with function "cor()"
#cor(VAR1 , VAR2)
cor(pisa$ESCS, pisa$PV1MATH)
table(is.na(pisa$ESCS))
#NA ? we need to give instructions to this function how it should treat the missing values
?cor
#cor(pisa$PV1MATH, pisa$ESCS, use="complete.obs")
cor(pisa$ESCS, pisa$PV1MATH, use="complete.obs") ## only complete observations are taken

#Statistical test : check if the correlation is statistically significant
cor.test(pisa$PV1MATH, pisa$ESCS, use="complete.obs")

#Q6 study the distribution of ESCS : summary& histogram ----
summary(pisa$ESCS)
hist(pisa$ESCS)

#Q7 plot the correlation between ESCS and the score on reading (PV1read) ----
plot(pisa$ESCS, pisa$PV1READ, pch=20, cex=0.2)

#Q8 calculate the correlation coefficient between ESCS and reading score ----
cor(pisa$PV1READ, pisa$ESCS, use="complete.obs")

#Q9 test if the correlation coefficient is significant ----
cor.test(pisa$PV1READ, pisa$ESCS, use="complete.obs")

#Q10 Study the correlation between birth-month(ST003D02T) and ESCS ----
cor(pisa$ST003D02T, pisa$ESCS, use="complete.obs")

#Q11 Study the correlation between birth-month(ST003D02T) and PV1MATH ----
cor(pisa$ST003D02T, pisa$PV1MATH, use="complete.obs")

#Q12 Check if the correlation of Q4.3 is statistically significant ----
cor.test(pisa$ST003D02T, pisa$PV1MATH, use="complete.obs")

#Q13 Study the correlation between scores on maths and reading ----
cor(pisa$PV1MATH, pisa$PV1READ)

#Q14 if the correlation was negative between PV1MATH and PV1READ, what would it mean ?  -----
#It means that when a student is good at Maths, s/he will be bad at reading or vice versa (and not both at the same time)


#Q15. the variable "IMMIG" indicates if the student has any immigration background ----
#1	Native
#2	Second-Generation
#3	First-Generation
# create 2 subsets of students that are
# native students and name the subset as an new object (data frame) "native"
# second or first generation and name the subset as an new object (data frame) "immig"

immig <- pisa[pisa$IMMIG == 2 | pisa$IMMIG == 3,]
native<-pisa[pisa$IMMIG ==1,]

#Q16 Check if the score in MATH is significantly different between native students and those with immigrant background ----
t.test(immig$PV1MATH, native$PV1MATH)

#Q17 Calculate the correlation between ECSC and PV1MATH among native students and first/second generation immigrants ----
cor(immig$ESCS, immig$PV1MATH, use="complete.obs")
cor(native$ESCS, native$PV1MATH, use="complete.obs")

#Q18 Study how native and first/second generation immigrants are different in terms of their socio-economic background(ESCS)----
summary(immig$ESCS)
summary(native$ESCS)

#Q19 Judging from Q16-18, what can you conclude on the relationship between the immigration status and MATH scores
 ## Given that the correlation between ESCS and math score is lower
 ## for immigrants than for natives, and that immigrants generally have lower
 ## ESCS than natives, we can say that immigrants underperform in math compared
 ## to natives.


