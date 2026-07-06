# Session 6 : Categorical Variables

# Working Directory ----
#Download all files from Google Drive and place them in a specific folder
#set up working directory : use the folder as working directory
# session > Set Working Directory > Choose Directory
# Create manually a folder for this course
# and Use the folder as the Working Directory

#Load the data in R ----
# We use "ESS10" for this session
#we use read.csv() to read a csv format data : you've already downloaded the data for Session 4
#store the loaded data into an R object named "ess"
ess<-read.csv("ESS10.csv")

## check the variables ----
#variable names : 
colnames(ess)
View(ess)
mean(ess$gndr[ess$gndr<3])

#check type of a specific variable : class(ess$VARIABLE_NAME)
# type of "internet use in minute"= netustm : class(ess$netustm)
class(ess$netustm)

#

#type of "internet use how often" = netusoft : class(ess$netusoft)
#Value	Category
#1	Never
#2	Only occasionally
#3	A few times a week
#4	Most days
#5	Every day
#7	Refusal*
#8	Don't know*
#9	No answer*

#the variable is categorical, but still coded with integer (whole number)
class(ess$netusoft)
# frequency of categorical variables ----
# "cntry" : country
#check class(ess$cntry)
class(ess$cntry)

# why character ? ==> no need to code, only 2 letters + international standard for country name called ISO

# In order to check the distribution of a categorical variable, we make a frequency table : 
# In R, use "table()" function to make a frequency table
# we use table(ess$VAR_NAME) to check the frequency distribution
table(ess$cntry)

#We have 1977 French individuals in ESS10
#Reminder : this is exactly the same as the selection when applying the condition ess$cntry =="FR"
#Example
length(ess$cntry[ess$cntry =="FR"])


#we can store the table as a new object : "tab_cntry"
tab_cntry<-table(ess$cntry)
tab_cntry

#check class of tab_cntry : class(tab_cntry)
class(tab_cntry)

#table is a object in a "table" class;

#table object can be graphically represented with "plot(tab_cntry)"
barplot(tab_cntry, names.arg = names(tab_cntry), las = 2, ylab = "Number of Respondents")

#another graphical representation with "barplot(tab_cntry)"
barplot(tab_cntry)

#(from S5) For a quantitative variable, we used a function 'hist()' to make a histogram.
#the difference is that a histogram requires to create different "ranges" to count the number of values within each range
#(c.f. argument "breaks" to decide the ranges to be used)
# For a categorical variable, we do not need ranges, as the values are already arranged in different categories.


# relative frequency ----
#function "prop.table()" can be applied to a table object
# to get the proportion / relative frequency

########
# Note #
########
#this function is applied to a TABLE object, not a vector.
#you need to use "table()" function before prop.table()

prop.table(table(ess$netusoft))

# how to get the proportion in % ? Multiply by 100
prop.table(table(ess$netusoft))*100

#we would like to "round" numbers to reduce the number of decimal numbers
#round() function 
#check the function with ?round
?round


# round the proportion of relative frequencies
# expressed in %, with 1 digit.

round(prop.table(table(ess$netusoft))*100,digits=1)

# Question 1 ----
# In ESS10, there are several variables measuring attitudes towards immigrants.
# Check the distribution of 3 following variables, and check if the attitudes are different according to the type of immigrants
# imsmetn : Allow many/few immigrants of same race/ethnic group as majority
# imdfetn : Allow many/few immigrants of different race/ethnic group from majority
# impcntr : Allow many/few immigrants from poorer countries outside Europe

# Value	Category
# 1	Allow many to come and live here
# 2	Allow some
# 3	Allow a few
# 4	Allow none
# 7	Refusal*
# 8	Don't know*
# 9	No answer*

## Q1 create a frequency table for each variable ----
tab_imsmetn <- table(ess$imsmetn)
tab_imdfetn <- table(ess$imdfetn)
tab_impcntr <- table(ess$impcntr)
tab_imsmetn
tab_imdfetn
tab_impcntr

## Q2 create barplot to describe the distribution of each variable ----
barplot(tab_imsmetn)
barplot(tab_imdfetn)
barplot(tab_impcntr)

## Q3 Calculate the relative frequency of each variable ----
#display the relative frequency in % with 1 digit
round(prop.table(tab_imsmetn)*100, digits = 1)
round(prop.table(tab_imdfetn)*100, digits = 1)
round(prop.table(tab_impcntr)*100, digits = 1)

## Q4 Make a short comment on the difference of attitudes towards immigrants according to their origin
    ## European citizens are most likely to admit more immigrants from countries with similar
    ## ethnic groups, then immigrants from countries with different ethnic groups, then 
    ## immigrants from poor countries.

# two-way frequency table ----
# In many studies, describing distribution of a variable is not often good enough
# we would like to compare the distribution : opinion by gender, opinion by country, Internet Use by age group, etc....
# when you compare the distribution of a categorical variable by groups,
# it is called "bivariate statistics with 2 categorical variables"
# table() function actually can make a bivariate frequency table
# table(A, B) ==> table(ess$cntry,ess$netusoft) creates a two way table/crosstab.
table(ess$cntry,ess$netusoft)

#we would like to make a relative frequency table
# prop.table(table(ess$cntry,ess$netusoft)) like a univariate frequency table
prop.table(table(ess$cntry,ess$netusoft))
# x100 and round with 1 digit to check the %
round(prop.table(table(ess$cntry,ess$netusoft))*100,1)

#any remark about this table ?--> Hard to tell the significance of the numbers, because it is
  # in proportion to all European countries. We want to compare proportions within European
    # countries.

## row and column percentage ----
#we are rather interested in knowing the relative frequency within each country
#we should therefore calculate proportion within each row = % of row (or column in other cases)
#check the documentation of prop.table and find the argument to calculate the row proportion : ?prop.table
?prop.table


## margin = 1  ==> by row, margin = 2 ==> by columns
# % row
prop.table(table(ess$cntry,ess$netusoft),margin = 1)

# x100 and round by row
round(prop.table(table(ess$cntry,ess$netusoft),1)*100,1)

#It's a long script, but if you get the logic, you can simply replace the variable
# internet use by gender (gender : 1 male, 2: female)
round(prop.table(table(ess$gndr,ess$netusoft),1)*100,1)
#No big difference

#Q5. Look for a dataset----
# Now you would like to check if there is a relationship between : 
# contacts with immigrants & attitudes towards immigrants

# Visit this page of European Social Survey :
# https://ess.sikt.no/en/
# and find a variable indicating if a respondent has : 
# Different race or ethnic group: have any close friends

# What is the name of the variable ? In Which round of ESS (ESS number) is the variable used ?
  # dfegcf, in round 7 of the ESS.

#Q6. Download the data in csv format from Q5 (You need to get registered) ----
# and load in R Studio : name the object as "ess7"
ess7 <- read.csv("ESS7e02_3.csv")
View(ess7)
ess7$dfegcf

#Q7. Check the distribution (in relative frequency) of the variable found in Q5 ----
# Explain what each value represents
tab_dfegcf <- table(ess7$dfegcf)
prop.table(tab_dfegcf)
round(prop.table(tab_dfegcf)*100,2)
## Each value represents the proportion of total respondents that answers that value
## (1, 2, 3, 7, 8, 9)


#Q8. Study if the presence of close friends is related to the attitude towards ----
# immigrants from other racial/ethnic groups (ess7$imdfetn)
# make some comments on the relationship between them
round(prop.table(table(ess7$dfegcf, ess7$imdfetn), margin = 1) * 100, 2)

## Generally, people with more ethnic group friends (rows) are more likely to welcome
  ## more immigrants.




# Q9. Redo Q8, but only selection French respondents ----
round(prop.table(table(ess7$dfegcf[ess7$cntry == "FR"], ess7$imdfetn[ess7$cntry == "FR"]), margin = 1) * 100, 2)


#Q10. We would like to study the relation between the educational level ----
# and the presence of close friends from other racial/ethnic groups.
# Before studying, we need to identify the variable to study the educational level.
# There is a variable called "eisced"
# Explain what this variable is and how it is coded
ess7$eisced
class(ess7$eisced)
table(ess7$eisced)

## Value	Category
## 0	Not possible to harmonise into ES-ISCED
## 1	ES-ISCED I , less than lower secondary
## 2	ES-ISCED II, lower secondary
## 3	ES-ISCED IIIb, lower tier upper secondary
## 4	ES-ISCED IIIa, upper tier upper secondary
## 5	ES-ISCED IV, advanced vocational, sub-degree
## 6	ES-ISCED V1, lower tertiary education, BA level
## 7	ES-ISCED V2, higher tertiary education, >= MA level
## 55	Other
## 77	Refusal*
## 88	Don't know*
## 99	No answer*

# Q11. Using only French respondents, ----
# study the relationship between educational level and presence of close friend 
# make short comments on the result
round(prop.table(table(ess7$dfegcf[ess7$cntry == "FR"], ess7$eisced[ess7$cntry == "FR"]), margin = 1) * 100, 2)

#Q12. Read the codebook and find a variable that you think is relevant to  ----
# the attitudes towards immigrants "imdfetn".
# Then check with a two-way table if the attitudes differ according to the variable you found

## trstep: Trust in the European Parliament (scale 0-10)

round(prop.table(table(ess7$imdfetn, ess7$trstep), margin = 2) * 100, 2)

# Useful package ----
# As you can see, calculating a relative frequency is a lengthy command in R
# there are a great number of packages with user-friendly functions for this
# one of them is "sjmisc": Data and Variable Transformation Functions
# This package includes a function "frq()"

#install.packages
install.packages("sjmisc")
# load the downloaded package
library(sjmisc)

#function "frq()"
frq(ess$cntry)
frq(ess$imsmetn)

#questionr
library(questionr)
cprop(wtd.table(ess$cntry,ess$imsmetn))
