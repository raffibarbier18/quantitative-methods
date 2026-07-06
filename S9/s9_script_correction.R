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

# 1	Native
# 2	Second-Generation
# 3	First-Generation

# Q2. Find how this variable "IMMIG" was created (what do  they mean by "Native" ? ) ----
# This detailed information is not given within the codebook ; you have to find online

# Immigrant background
# Information on the country of birth of the students and their parents was collected from students (ST019). Three binary country-specific indices indicate whether the student (COBN_S), mother (COBN_M) and father (COBN_F) were born in the country of assessment or elsewhere. The index on immigrant background (IMMIG) is calculated from these indices, and has the following categories: (1) native students (those students who had at least one parent born in the country of assessment); (2) second-generation students (those born in the country of assessment but whose parent[s] were born in another country); and (3) first-generation students (those students born outside the country of assessment and whose parents were also born in another country). Students with missing responses for either the student or for both parents were given missing values for this variable.
# https://www.oecd.org/en/publications/pisa-2022-results-volume-ii_a97db61c-en/full-report/component-15.html
# PISA recently removed the online documentation for 2022

## Q3. calculate the average Math score by immigration background  ----
aggregate(pisa$PV1MATH ~ pisa$IMMIG,FUN=mean)


# Graphical representation----
#boxplot by group
#boxplot(QUANTITATIVE ~ CATEGORICAL)
boxplot(pisa$PV1MATH ~ pisa$IMMIG)

# Q4 ----
# Run a t.test to check if there is a significant gender gap in Maths in France
# a quick check of the difference : 1 = female, 2 = male
aggregate(pisa$PV1MATH ~ pisa$ST004D01T, FUN = mean)
#Is the difference 484.9217 - 489.4220 big enough to consider that there is a significant difference ?
# we use Student's t test :t.test()
boys_math <-pisa$PV1MATH[pisa$ST004D01T==2]
girls_math <-pisa$PV1MATH[pisa$ST004D01T==1]
t.test(boys_math, girls_math)
#or the script above can be done in a single line
t.test(pisa$PV1MATH[pisa$ST004D01T==2],pisa$PV1MATH[pisa$ST004D01T==1])
t.test(pisa$PV1MATH~pisa$ST004D01T)

#how to interpret the output ?
# The test is undertaken under H0 (Null hypothesis): there is no difference 
# data: men_netustm and women_netustm ==> the data used 
# t = -1.8465 ==> t-scores (not to be interpreted)
# df : degree of freedom (not to be interpreted)
# p-value : the probability of obtaining the result actually observed, under the assumption that the null hypothesis is correct.
# p-value should be smaller than the selected threshold (0.1,0.5,0.01) to reject H0 and therefore confirm a significant difference
# 95 percent confidence interval : the range in which we are 95% confident that the true difference is included
# ==> 95 percent confidence interval: -9.2780794 0.277546
# This means that the estimation of the difference in means (men - women) can vary from -9.3 to 0.3 (boys better or girls better at maths)
# Since the difference can be positive (men's average is higher) or negative(women's average is higher),
# we cannot conclude a statistically significant difference in their means
# The confidence interval is therefore closely related to the p-value and determined by the level of confidence (95% here)
# sample estimates : the actual observed means
# ==> according to the output, the difference is 484.9217 - 489.4220 = -4.5003
# this difference (-4.5003) can statistically be between -9.3 and 0.3 within the population (French students as a whole)

## bivariate analysis : 2 quantitative variables----
#we would like to know more about PISA scores:
#function "summary()" can summarize a quantitative variable
summary(pisa$PV1MATH)

#check the distribution of a quantitative variable
#histogram : approximate representation of the distribution of numerical data
#hist()
hist(pisa$PV1MATH)

# Q5. Find what "ESCS" stands for and what it represents ----
#THE PISA INDEX OF ECONOMIC, SOCIAL AND CULTURAL STATUS (ESCS)
# The ESCS is a composite score based on three indicators: highest parental occupation (HISEI), parental education (PAREDINT), and home possessions (HOMEPOS) including books in the home 
# The rationale for using these three components was that the socio-economic status has usually been seen as based on education, occupational status and income. As no direct income measure has been available from the PISA data, the existence of household items has been used as a proxy for family wealth. 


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

#NA ? we need to give instructions to this function how it should treat the missing values
?cor
#cor(pisa$PV1MATH, pisa$ESCS, use="complete.obs")
cor(pisa$ESCS, pisa$PV1MATH, use="complete.obs")

#Statistical test : check if the correlation is statistically significant
cor.test(pisa$PV1MATH, pisa$ESCS, use="complete.obs")

#Q6 study the distribution of ESCS : summary& histogram ----
summary(pisa$ESCS)
hist(pisa$ESCS)

#Q7 plot the correlation between ESCS and the score on reading (PV1read) ----
plot(pisa$ESCS, pisa$PV1READ, pch=20, cex=0.5)

#Q8 calculate the correlation coefficient between ESCS and reading score ----
cor(pisa$ESCS, pisa$PV1READ, use="complete.obs")

#Q9 test if the correlation coefficient is significant ----
cor.test(pisa$ESCS, pisa$PV1READ, use="complete.obs")

#Q10 Study the correlation between birth-month(ST003D02T) and ESCS ----
cor(pisa$ST003D02T,pisa$ESCS, use="complete.obs") 
cor.test(pisa$ST003D02T,pisa$ESCS, use="complete.obs") 

#Q11 Study the correlation between birth-month(ST003D02T) and PV1MATH ----
cor(pisa$ST003D02T,pisa$PV1MATH, use="complete.obs") 

#Q12 Check if the correlation of Q4.3 is statistically significant ----
cor.test(pisa$ST003D02T,pisa$PV1MATH, use="complete.obs") 

#Q13 Study the correlation between scores on maths and reading ----
cor(pisa$PV1MATH, pisa$PV1READ, use="complete.obs")

#Q14 if the correlation was negative between PV1MATH and PV1READ, what would it mean ?  -----
#It means that when a student is good at Maths, s/he will be bad at reading or vice versa (and not both at the same time)

#Q15. the variable "IMMIG" indicates if the student has any immigration background ----
#1	Native
#2	Second-Generation
#3	First-Generation
# create 2 subsets of students that are
# native students and name the subset as an new object (data frame) "native"
# second or first generation and name the subset as an new object (data frame) "immig"

immig<-pisa[pisa$IMMIG==2 | pisa$IMMIG ==3,]
native<-pisa[pisa$IMMIG ==1,]


#Q16 Check if the score in MATH is significantly different between native students and those with immigrant background ----
summary(native$PV1MATH)
summary(immig$PV1MATH)
t.test(immig$PV1MATH, native$PV1MATH)

#Q17 Calculate the correlation between ECSC and PV1MATH among native students and first/second generation immigrants ----
cor(native$ESCS, native$PV1MATH, use="complete.obs")
cor(immig$ESCS, immig$PV1MATH, use="complete.obs")

#Q18 Study how native and first/second generation immigrants are different in terms of their socio-economic background(ESCS)----
summary(native$ESCS)
summary(immig$ESCS)
t.test(immig$ESCS, native$ESCS)

#Q19 Judging from Q16-18, what can you conclude on the relationship between the immigration status and MATH scores ----

#While students with immigration background tend to have lower schools, we also observe that they come from a lower social background.
# Since the social background is correlated to the school performance, one of the reasons why students with immigration background
# have lower scores in Math is their lower social background.

