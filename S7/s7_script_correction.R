# Session 7 : Biviariate Statistics with 2 categorical variables


#set up working directory : use the folder as working directory
#how to find the path ? 
# session > Set Working Directory > Choose Directory

ess<-read.csv("ESS10.csv")

# Recode : transform an existing variable into a new categorical variable ----
# (from S5) we can add a new variable to a data.frame
# we create a new variable within ess, in which we put a vector by "<-"
# Ex: create a new variable "newvar" within ess, and put a fixed value "1".
# ess$newvar <- 1
# sometimes, we need to "recode" the original variables
# 1) Too detailed
# 2) Insufficient observations
# 3) convert numerical into categorical variables

#Example with "age"
head(ess$agea)

# we create a new variable "agegr" (grouped age) with 2 categories from agea (age in numeric values)
# Note :  agea = 999 if Not available*
# 2 categories to be created are : 1) 15-45 / 2) 46-99
# we can create a new variable "agegr" while applying a filter
# ess$agegr[condition]<-"Category_name"
ess$agegr[ess$agea<46]<-"15-45"

#check how it is recoded
table(ess$agegr)

#redo the same operation above 45
ess$agegr[ess$agea>45]<-"46-99"
#add a new line to correct the invalid anwser
ess$agegr[ess$agea>900]<-"Not available"

table(ess$agegr)

#check the relationship between agegr and attitude towards immigrants 
prop.table(table(ess$agegr, ess$imdfetn),margin=1)*100

# Q1 ----
# We would like to create 4 age groups with more or less same number of individuals
# Define the ranges for 4 categories
#we can check quartiles (0-25,25-50,50-75,75-100%)
summary(ess$agea[ess$agea<999])

# Q2 ----
# create a new variable "agegr2" which has 4 categories : 
#"1. less than 36","2. 36-51","3. 52-65","4. more than 66",


ess$agegr2[ess$agea<36]<-"1. less than 36"
ess$agegr2[ess$agea>35 & ess$agea<52]<-"2. 36-51"
ess$agegr2[ess$agea>51 & ess$agea<66]<-"3. 52-65"
ess$agegr2[ess$agea>65 & ess$agea<999]<-"4. more than 65"
#by taking the quartiles, we have more or less 25% of the sample in each category
table(ess$agegr2)

# Q3 ----
# Study the attitudes towards immigrants (imdfetn) by age groups (4 categories)
prop.table(table(ess$agegr2, ess$imdfetn),margin=1)*100


# Working with a categorical variable in R ----
# Remember : a categorical variable can be "numerically coded" : 
# Example : freehms - Gays and lesbians free to live life as they wish
class(ess$freehms)
ess$freehms

# Make frequency table : 
table(ess$freehms)

#the above variable has following categories : 
#Value	Category
#1	Agree strongly
#2	Agree
#3	Neither agree nor disagree
#4	Disagree
#5	Disagree strongly
#7	Refusal*
#8	Don't know*
#9	No answer*

## Named variables ----
## we can create a named categorical variable with character strings
# This is the same operation as "recoding", studied in S6
# we create "freehms_n" (named) while applying conditions
# When the value is equal to 1, we give "Agree strongly"
ess$freehms_n[ess$freehms==1]<- "Agree strongly"
#check table
table(ess$freehms_n)

#repeat the same operation
ess$freehms_n[ess$freehms==2]<-"Agree"
ess$freehms_n[ess$freehms==3]<-"Neither agree nor disagree"
ess$freehms_n[ess$freehms==4]<-"Disagree"
ess$freehms_n[ess$freehms==5]<-"Disagree strongly"
ess$freehms_n[ess$freehms==7]<-"Refusal"
ess$freehms_n[ess$freehms==8]<-"Don't know"
ess$freehms_n[ess$freehms==9]<-"No answer"

#check the variable type
class(ess$freehms_n)

#check the result
table(ess$freehms_n)
round(prop.table(table(ess$freehms_n))*100,1)

# the order of categories is determined by alphabetical order

## factor variable ---- 
# in R, we have "factor" as a variable type (vector type)
# "Factor" can be considered as a named categorical variable

#there are 3 elements to create a factor variable : 
# 1) vector : vector of numerical values = data
# 2) levels : accepted values which can be labelled
# 3) labels : labels used for the levels

### 2 ways of creating a new factor variable from an existing variable: ----
#### a) convert the original variable as factor and change the levels ----
#as.factor : to convert a variable into factor
#check "as.factor" with help
ess$freehms_f<-as.factor(ess$freehms)
levels(ess$freehms_f)<-c("Agree strongly","Agree","Neither agree nor disagree","Disagree","Disagree strongly"
                         ,"Refusal","Don't know","No answer")

#when checking the vector, you have now "Levels" displayed at the end
ess$freehms_f
#check the distribution : the order of categories is now respected
table(ess$freehms_f)

#### b) create a factor variable while pre-labelling the levels ----
ess$freehms_f<-factor(ess$freehms,
                      labels = c("Agree strongly",
                                 "Agree",
                                 "Neither agree nor disagree",
                                 "Disagree",
                                 "Disagree strongly",
                                 "Refusal",
                                 "Don't know",
                                 "No answer"))

levels(ess$freehms_f)
#frequency table
table(ess$freehms_f)

#Cumulative frequency ----
#cumulative frequency is sometimes used to identify the proportion of 
# answers which are "at least" equal to ....

#each relative frequency
prop.table(table(ess$freehms_f))

#with cumsum() cumulative relative frequency
cumsum(prop.table(table(ess$freehms_f)))
# At least 64% of respondents "agree strongly" or "agree" to the statement

#compare the attitudes by countries
round(prop.table(table(ess$cntry,ess$freehms_f),margin=1)*100,1)



# Make a graphical representation ----
# 1. Basic plot function from R
#store the crosstab as a new object : cntry_freehms
cntry_freehms<-round(prop.table(table(ess$cntry,ess$freehms_f),margin=1)*100,2)
cntry_freehms
barplot(t(cntry_freehms))

# 2. Use "ggplot2" package 
# this package is very famous but complex (another philosophy of writing a script)
library(ggplot2)
ggplot(as.data.frame(cntry_freehms), aes(x=Var1, y = Freq, fill=Var2)) + 
  geom_bar(stat="identity")

#AI solution works well in general for figures

# 3. Use excel : you need to copy the result 
# Another possibility of making a graph is to edit within Excel using this table.
# package "clipr" for copying R object and paste it into Excel
#install "clipr" package
install.packages("clipr")
#load the package
library(clipr)

#then use function "write_clip()"to copy R object (this is equivalent to copying a text with ctrl+c)
write_clip(cntry_freehms)

#once copied, we can paste in Excel 
# we need to convert "." period into "," comma because Excel uses "," for decimal numbers

# Q4 -----
# In ESS, there is another variable about the right of gays and lesbians. ----
# hmsacld : Gay and lesbian couples right to adopt children
# This variable has exactly the same values/category as "freehms"
# create a factor variable "hmsacld_f" within ess.
ess$hmsacld_f<-as.factor(ess$hmsacld)
levels(ess$hmsacld_f)<-c("Agree strongly","Agree","Neither agree nor disagree","Disagree","Disagree strongly"
                         ,"Refusal","Don't know","No answer")

table(ess$hmsacld_f)

# Q5 : Find the proportion of respondents who "disagree strongly" among 33351 individuals who took part in the ESS ----
round(prop.table(table(ess$hmsacld_f))*100,1)

# Q6 : Compare the attitudes by country : ----
# Find the country with the highest % of strong agreement and the country with the highest % of strong disagreement ----
round(prop.table(table(ess$cntry, ess$hmsacld_f),1)*100,1)

# Q7 ----
# A factor variable is useful but it takes time to code it
# This is why some data providers give data already coded with labels.
# Those datasets are sometimes distributed in formats coming from others software (SPSS, SAS, STATA)
# Go to the ESS website and download the ESS Round 10 data in SPSS format.

# https://ess.sikt.no/en/
# Once downloaded, unzip the file and place the file in sav format in the working directory used

# Q8 ----
# Download and load a package called "foreign"
install.packages("foreign")
library(foreign)

# Q9 -----
# Read the data in sav format with the following function : 
# ess <- read.spss("ESS10.sav", to.data.frame = T)
# you might have warnings but please go to the next section
ess <- read.spss("ESS10.sav", to.data.frame = T)

#Q 10 ----
# there is another variable : hmsfmlsh - Ashamed if close family member gay or lesbian
# check the distribution (and make sure the variable is already "labelled" : a factor)
prop.table(table(ess$hmsfmlsh))*100

# Q 11 ----
# In France, do we observe any gender difference in terms of agreement/disagreement to child adoption (hmsacld) ? ----
# gender = variable 'gndr' : 1 = male, 2 = female
# now cntry is a factor variable using labels such as "France" instead of "FR"
fr<-ess[ess$cntry=="France",]
round(prop.table(table(fr$gndr,fr$hmsacld),1)*100,1)

# Q12 ----
# Create a two way table using "freehms" and "hmsacld"----
# Make a short comment on the relationship between the opinions on those two variables
# hint : is there any clear pattern in the distribution ?
table(ess$freehms, ess$hmsacld)

#by row
round(prop.table(table(ess$freehms, ess$hmsacld),1)*100,1)

#by column
round(prop.table(table(ess$freehms, ess$hmsacld),2)*100,1)


# Analyse association between categorical variables ----
# Attitude towards immigrants by gender
prop.table(table(ess$gndr,ess$imdfetn),1)*100

#we see a slight difference...but is the gender relevant ?
# ESS is a survey study based on a sample.... the result cannot be generalized 
# ==> a statistical test : a significant effect or not
# This is called inferential statistics which give the estimation on the population from a sample.
# This statistical test is only to check if there is "any difference" without no comment on the size of the difference
# This means that the difference can be significant but very small (no minor difference but there is one)
# or inversely, the difference can be big but not significant (a big difference but cannot be generalized beyond the study)
#chi squared test : attitudes by gender
#chisq.test() function tests if the two variables are independent
chisq.test(ess$gndr,ess$imdfetn)


#only with French respondents
fr <-ess[ess$cntry=="France",]
prop.table(table(fr$gndr,fr$imdfetn),1)
chisq.test(fr$gndr, fr$imdfetn)

# X-squared : value of Chi-squared, used to do the statistical test
# df : degrees of freedom, a parameter used in the test
# p-value : the probability that there is no association
# ==> if p-value >0.05, no statistically significant effect
# ==> if p-value <0.05, statistically significant effect (less 5% of making a wrong statement)


#conclusion ? 
#we conclude that there is a statistical dependence between country and the attitudes towards immigrants
#==> the attitudes significantly differs among countries, not only in our sample, but also in general


# Q13 ----
# Check the association between gndr and imdfetn
# check if the relationship is statistically significant
fi <-ess[ess$cntry=="Finland",]
prop.table(table(fi$gndr,fi$imdfetn),1)
chisq.test(fi$gndr, fi$imdfetn)


# Details of a chi-squared test ? ----
# Check a relationship between country and attitudes towards immigrants
# prop.table or use of "rprop" from questionr package
library(questionr)
rprop(table(ess$cntry,ess$imdfetn))

#save chisq.test(ess$cntry,ess$imdfetn) as an object "c1"
c1<-chisq.test(ess$cntry,ess$imdfetn)

#c1 is a list of objects : a list is a type of object that can contain different objects 
#check contents with str(c1)
str(c1)
#degree of freedom
c1$parameter

#observed frequency table
c1$observed

#expected frequency table
c1$expected

#the difference is between observed and expected table is an indicator of relationship
c1$observed-c1$expected

#For mathematical reasons, we divide by the square root of the expected frequency
(c1$observed-c1$expected)/sqrt(c1$expected)
# This difference is called residual, and used to calculate if the residuals can be understood as "random error (no relationship)" or "significantly big (relationship)"
# ==> p-value = the probability that the residuals are simply a "random error"
# If p-value is big, it means that there is a chance that the difference is not observed if we take another sample.

## detecting patterns : residual & standardized residuals ----
# A Chi-squared test is a test checking the "statistical dependence" = global variation by groups
# the relationship between "variables"
# if we are interested in more specific relations between categories, we need to take a look at what is inside the table
#residuals is the difference between observed and expected frequencies/sqrt(expected), just explained above
c1$residuals

#standardized residuals : differences are standardized by specific formula to allow comparison
c1$stdres

#when the value is positive, we have a positive association ; negative value ==> negative association
#the value indicates the intensity of association

#graphical representation ----
# if installation of the package possible
## sometimes, Rtools package is required : 
install.packages("Rtools")
##install corrplot package
install.packages("corrplot")

library(corrplot)
#plot
corrplot(c1$stdres, is.cor = FALSE)

#The plot can be understood as the deviation from the "overall tendency" observed in the sample

# Q14 ----
#marital status and attitude towards immigrants in France
# In ESS, "maritalb" indicates the marital status 
# Describe the distribution of this variable
prop.table(table(fr$maritalb))*100

# Q15 ----
# Describe the relationship between the marital status and the attitudes towards immigrants (imdfetn)
prop.table(table(fr$maritalb, fr$imdfetn),margin=1)*100

# Q16 ----
# check if the relation between them is statistically significant 
chisq.test(fr$maritalb,fr$imdfetn)

# Q17 ----
# check the expected frequency table from the chi squared test ----
ct<-chisq.test(fr$maritalb,fr$imdfetn)

ct$expected

## Q18 ----
# check the residuals and find where you find positive and negative associations 
ct$residuals

# Q19 ----
# if you have successfully installed the package "corrplot", make a graphical representation 
# if error, add ", tl.cex = 0.5" in corrplot function
corrplot(ct$stdres, is.cor = FALSE, tl.cex=0.5)

# Q20 ----
# The script below create a variable "agegr2" within data.frame "fr"
fr$agea<-as.numeric(fr$agea)
fr$agegr2[fr$agea<36]<-"1. less than 36"
fr$agegr2[fr$agea>35 & fr$agea<52]<-"2. 36-51"
fr$agegr2[fr$agea>51 & fr$agea<66]<-"3. 52-65"
fr$agegr2[fr$agea>65 & fr$agea<999]<-"4. more than 65"
table(fr$agegr2)
# Study the relationship between agegr2 and marital status 

round(prop.table(table(fr$agegr2, fr$maritalb),margin=1)*100)

#Q21 ----
# Make a short comment on the association between the marital status and attitudes towards immigrants  ----
# is the marital status really the variable "explaining" the difference ?
# Even though we do find a relationship between martial status and attitudes towards immigrants : 
# married respondents to be less tolerant and never married more tolerant -
# the relationship is an association but not necessarily a causality.
# The marital status does not necessarily determines the attitudes but the differece in attitudes appears due to the 
# relationship between marital status and another variable which can influence the attitudes (e.g. age)
# We observe for instance that people who never got married tend to be younger, and this young age can then contribute to the tolerant attitudes.
# We can also imagine that it is not necessarily the age but rather the generation.


# Question : Use of a social survey to characterize the immigration background  ----
# In ESS, we have 3 variables which respectively describe if the respondent/mother/father were born in the country:
# brncntr : Born in country
# mocntr : Mother born in country
# facntr : Father born in country
# for each variable, 1 = Yes, 2 = No, 7 = Refusal, 8 = Don't know, 9 = No answer
# By a combination of those variables, create a new variable "immig_background"
# which is equal to "Yes" if the respondent or at least one of parents were born abroad (c.f. 1st or 2nd generation)
# and equal to "No" if the respondent was born in country, and that the respondent's parents are both born in country
# By using this new variable, we would like to test different things : 
# - calculate the proportion of people with immigration background (Q22)
# - check if the immigration background has any association with the attitude towards immigrants = imdfetn (Q23)
# - check if the relationship is statistically significant (Q24)

## Q22 Create the variable and calculate the % of people with immigrant background in ESS10 ----
# the correction below is based on the data frame object "ess" which comes from Q9
ess$immig_background[ess$brncntr =="No" |ess$mocntr == "No" | ess$facntr == "No"] <-"Yes"
ess$immig_background[ess$brncntr =="Yes" & ess$mocntr == "Yes" & ess$facntr =="Yes"] <-"No"
round(prop.table(table(ess$immig_background))*100,1)

##Q23 Compare the % of people with immigrant background in different countries ----
# make a short comment on France compared to other countries
round(prop.table(table(ess$cntry,ess$immig_background), margin =1)*100,1)

# In France, according to the denitiion used above, 24% of respondents (who gave information on his/her/parents' birth country),
# were considered as someone with immigration background.
# This proportion is comparable to other countries like the UK (22%), Belgium (25.8%), 
# but much higher than Easter European countries (Bulgaria 2.7%, Hungary 4.0%),
# and lower than Switzerland (44.2%)
# For some countries, the question about the birth country was not asked and this variable could not be created.
# It is to note that this "immigration background" should not be understood as "ethnic/racial statistics":
# - people from a mixted couple are included ; 
# - A French (from French parents) born in the US is counted ; 
# - A French who is born in France but whose French parents were born abroad (ex : former Frehch colonies) is also counted ; 
# - An individual of more than 3rd generation immigrants is not counted 



## Q24 Compare and make a comment on the attitudes towards immigrants by the presence/absence of immigrant background in ESS10 ----
round(prop.table(table(ess$immig_background,ess$imdfetn),margin=1)*100,1)

##Q25 check if the relationship is statistically significant 
chisq.test(table(ess$immig_background,ess$imdfetn))
