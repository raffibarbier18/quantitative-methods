# S3
# Summary of S2 ----
# Values : numerical values
25
3.5

# vector : a set of values
# A vector is created by combining values :
# Function "c()" is used to combine values
c(1,2,3,4,5)

# A vector can also be saved by creating a named object
v <- c(1,2,3,4,5)

# Operations with vector : an operation can be applied to a vector
# a vector of (1,2,3,4,5) multiplied by 3
c(1,2,3,4,5)*3
v*3

# A function can be used to summarize a vector 
mean(v)
max(v)


## Type of object ----
# class() is a function that tells you what the type of object is 
### single value  ----
usd <-0.9
class(usd) #numeric
# single value : character 
name <- "Emmanuel Macron"
class(name)
# The distinction between numeric and character is fundamental in R
#A character cannot be used in mathematical operation
name*10
# "" is used to create an object as "character" 
euro<-"1.2"
euro*10
class(euro)

### vector ----
# A vector can contain multiple elements 
v<-c(1,2,3,4,5)
class(v)
# NUM : NUM is an operation to create a logical sequence with whole numbers = integer
1:5
v<- 1:5
class(v)
# You can also create a vector of "characters"
cnt <-c("France","Italy","Spain")
class(cnt)


# data.frame ----
# A vector is a set of values, which can be considered as data.
# However, a vector contains only 1 variable : 
# "paris" can contain the number of registered voters for 18 constituencies in Paris
# while "parisa" can contain the number of abstainers for 18 constituencies in Paris
# In practice, we would rather like to see a "dataset" which contains multiple variables.
# For instance, you can imagine a dataset with contains different information for each constituency including : 
# name, registered, abstained, voted, blank, null, expressed, Macron, LePen
# For this example, the result of the 2022 French presidential elections was donwloaded : 
# https://www.data.gouv.fr/fr/datasets/election-presidentielle-des-10-et-24-avril-2022-resultats-definitifs-du-2nd-tour/

## Load the data  ----
# Download "result_constituency_French_Presidential_T2.rds" from the Google Drive
# Go to : File > Open File >  choose the above file 
# !! Load the data into a R object named "dt" 

#View() is a function to visualize the data 
View(dt)
#this is exactly the same as the "table icon" in "Environment" tab

# what is the type of dt (containing the electoral results)?
class(dt)
# In R, a dataset is often stored as a specific object called "data.frame".
# There is no longer "character" or "numeric" because some columns can be numeric, other can be character
# str() funtion shows the nature of each variable within a data.frame
str(dt)


# From vector to data.frame ----
# str() above shows that each variable can be "numeric" or "character".
# You can actually consider that a variable (a column) is a vector, and that 
# a data.frame is made of multiple vectors
# If a set of values creates a vector, a set of vectors creates a data.frame !

#in a data.frame, we access each variable by "data.frame_NAME" + "$" + "VARIABLE_NAME" (no space)
# the variable "Name" of the data.frame "dt"
dt$name

# you can check the number of constituencies by taking look at the length of this vector 
length(dt$name)

#you also have specific functions to check the number of rows/columns/both of a data.frame
#nrow(), ncol(), dim()
nrow(dt) # 577 rows = constituencies
ncol(dt) # 11 columns = variables
dim(dt) # both rows and columns

# the list of column names : colnames()
colnames(dt)

#each of column names will therefore for a vector within dt
dt$registered
dt$abstained
dt$macron
sum(dt$macron)-sum(dt$lepen)

#if each column is a vector, you can extract elements with []
# the constituency name in the 100th position 
dt$name[100]
#all the values of "registered" greater than 100000
dt$registered[dt$registered>100000]

# Q1. Extract the name of constituencies where the number of registered voters ----
# is greater than 120000
dt$name[dt$registered>120000]

# Q2. Find the total number of registered voter ----
sum(dt$registered)

# Q3. Calculate the abstention rate of all French voters ----
sum(dt$abstained)/sum(dt$registered)


# multiple conditions ----
# [] can contain a condition
# it can also contain multiple conditions : [COND1 & COND2]

# ex1) the names of constituency where the number of registered voters is greater than 100000
# and where E. Macron obtained less votes than M. Le Pen

# COND 1 : the number of registered voters > 1000000
dt$registered > 100000
# Remember : the relational operation gives the answer in "boolean (TRUE / FALSE)
# the result of this operation is also an vector (577 boolean values)

# COND 2 : the vote share of E. Macron smaller than M. Le Pen
dt$macron < dt$lepen

# those two conditions above should be used as the selection condition for 
# the constituency name = dt$name
dt$name[dt$registered > 100000 & dt$macron < dt$lepen]

# ex2) the number of departments where the abstention rate was smaller than 20
# or the abstention rate was greater than 40
# COND1 : abstention rate is smaller than 20
dt$abstained/dt$registered*100 < 20
# COND2 : abstention rate is greater than 40
dt$abstained/dt$registered*100 > 40

# OR is expressed by "|" vertical bar
length(dt$name[dt$abstained/dt$registered*100<20 | dt$abstained/dt$registered*100>40 ])
# note : even if the condition uses the same information (df$abstrained/dt$registered), 
# it should be repeated for each condition

# Creation of a new variable ----
# the calculation below will show the abstention rate in each constituency
dt$abstained/dt$registered*100
#however, those values are not stored (R studio just calculated the values)
#You can store those values as a vector 
absrate <- dt$abstained/dt$registered*100
#display this newly created object 
absrate 
# however, "absrate" exists as an independent object and is disconnected from dt
# we would rather ideally store this abstention rate within "dt", as a new column.
# we would simply follow the same logic but using "$" to indicate that absrate will be created as a column but not an indepdent object
dt$absrate <-dt$abstained/dt$registered*100
#check the columns of dt
colnames(dt)
# we find "absrate" created

# Q4 Calculate the vote share of E. Macron within each constituency ----
# store the share as a new column named "macron_share" 
dt$macron_share <- dt$macron/dt$expressed
colnames(dt)

# Q5 Calculate the vote shared of M. Le Pen : "lepen_share" ----
dt$lepen_share <- dt$lepen/dt$expressed
colnames(dt)

# Q6 Find the highest abstention rate and the name of the constituency----
max(dt$absrate)
dt$name[dt$absrate == max(dt$absrate)]


# Q7 Redo the previsou question excluding ----
# "Français établis hors de France" 
# Hint : the condition "not equal" is expressed by "!="

dt$name[dt$departmentname != "Français établis hors de France" & dt$absrate == max(dt$absrate[dt$departmentname!="Français établis hors de France"])]


# Q8 Find the vote shared of E. Macron in Paris (all constituencies treated as one) ----
# hint : the constituencies in Paris are all located in the department "Paris"
sum(dt$macron[dt$departmentname == "Paris"]) / sum(dt$expressed[dt$departmentname == "Paris"])

# Q9 Compare the average vote shares of E. Macron in constituencies located in "Bas-Rhin" department (unit of analyse = constituencies) ----
# and the vote shared of E. Macron among "Bas-Rhin" voters (Unit : voters)
# average score of Bas-Rhin constituencies : 
mean(dt$macron_share[dt$departmentname == "Bas-Rhin"])

# global vote share in the department : 
sum(dt$macron[dt$departmentname == "Bas-Rhin"]) / sum(dt$expressed[dt$departmentname == "Bas-Rhin"])

# Q10. Visualize "dt" with "View()" function, and look for "Bas-Rhin" rows ----
# Explain why the global vote share was lower in the previous question
View(dt)

# Q11 Calculate the vote share of E. Macron at the national level with following alternative methods : ----
# Result can be compared with this article : https://www.lemonde.fr/politique/article/2022/04/25/les-resultats-du-second-tour-de-la-presidentielle-si-abstention-et-votes-blancs-et-nuls-etaient-pris-en-compte_6123552_823448.html
# 1) Standard method : vote share / expressed
sum(dt$macron) / sum(dt$expressed) ## The official outcome

# 2)we also take into account blank votes 
sum(dt$macron) / (sum(dt$expressed) + sum(dt$blank))

# 3) we also consider blank + null votes
sum(dt$macron) / (sum(dt$expressed) + sum(dt$blank) + sum(dt$null))

# 4) we also include abstainers in the calculation 
sum(dt$macron) / (sum(dt$expressed) + sum(dt$blank) + sum(dt$null) + sum(dt$abstained))


# Exercise : IVAL data ----

# IVAL :  indicateurs de valeur ajoutée des lycées / Indicators of highschool's added value
# IVAL is a dataset published by the Ministère de l'Education Naitonale
# with some indicators assessing different high schools in France.
# General description : https://www.education.gouv.fr/les-indicateurs-de-resultats-des-colleges-et-des-lycees-377729
# Detailed description on different indicators : https://www.education.gouv.fr/methodologie-des-indicateurs-de-resultats-des-lycees-11948
# Online search system : https://www.education.gouv.fr/recherche-ival

# the latest data was downloaded and transformed into R data format (.rds)
# "rds" extension is a specific R format for R objects
# !!! Download "ival.rds" from the google drive !!!! #
# In order to load the rds data, go with the menu/tool bar: 
# File > Open File... > "Choose ival.rds" > Load the object as an object named "ival"
# you'll see a new object named "ival" in your Environment

# quick description of the data : 
# N.B. : for this exercise, only the "lycée GT" general and technology high schools are included.
# N.B. : the data was also modified for this course, by attributing the expected rates = observed rates in case expected values were missing.
# academy : French "educational division" of schools
# dep : French administrative department
# name : name of the school
# city : city
# code : school's ID
# PU_PR : Public (PU) v.s. Private (PR)
# num_stu : number of students 
# obs_success : observed success rate (%) at the Bac
# exp_success : expected success rate (%) at the Bac
# obs_mention : observed mention rate (%) at the Bac
# exp_mention : expected mention rate (%) at the Bac
# The expected success/mention rates are determined by taking into account different factors that can be related to : 
# individual characteristics : age, gender, educational performance before entering the high school, social background ; 
# school environment/structure : gender ratio, share of different social backgrounds, share of students having repeated, or had lower scores before high school.
# The idea is to take them into account to "neutralize" the "external effects" which each high school cannot necessarily control.

View(ival)

## Q12 ----
# display the 1st value of the school names 
ival$name[1]

## Q13 ----
# display the first 300 values of the school type (PU_PR)
# hint : we would like  to display from 1st to 300th values
# within [], we would like to put a vector starting from 1 to 300
# hint : Num : Num will create a sequence of integer values
#example : 1:10 creates a sequence of integer from 1 to 10 (test below!)
ival$PU_PR[1:300]

## Q14 ----
# display a vector of student numbers only in schools where the number of students is smaller than 100
ival$num_stu[ival$num_stu<100]

## Q15 ----
# Count the number of schools where the the number of students is smaller than 100
# (hint : count the number of values in a vector = number of elements)
sum(ival$num_stu<100)

## Q16 ----
# calculate the average number of students/school 
mean(ival$num_stu)

## Q17 ----
# calculate the average number of students/school only for schools with less than 100 students
mean(ival$num_stu[ival$num_stu<100])

## Q18 ----
# Calculate the average observed success rates at the BAC in "NORMANDIE" academy
mean(ival$obs_success[ival$academy == "NORMANDIE"])

## Q19 ----
# Find the lowest observed success rate at the BAC in "Ile-de-France" region (Paris and its surrounding departments)
# In "Ile-de-France", there are 3 academies : PARIS, VERSAILLES and CRETEIL
# (hint : 3 conditions to be combined with "|")
min(ival$obs_success[ival$academy == "PARIS" | ival$academy == "VERSAILLES" | ival$academy == "CRETEIL"])


## Q20 ----
## select the name of school corresponding to the one described in Q8
## (hint : you can put different conditions in () to order the priority of some conditions )
ival$name[(ival$academy == "PARIS" | ival$academy == "VERSAILLES" | ival$academy == "CRETEIL")
  & ival$obs_success == min(ival$obs_success[ival$academy == "PARIS" | ival$academy == "VERSAILLES" | ival$academy == "CRETEIL"])]

ival$obs_success[ival$name == "LYCEE FERNAND ET NADIA LEGER (GENERAL ET TECHNO.)"]

## Q21 ----
# Compare private and public schools in terms of average observed mention rates
# (calculate the average separately for privates and public schools and compare)
#public
mean(ival$obs_mention[ival$PU_PR == "PU"])

#private
mean(ival$obs_mention[ival$PU_PR == "PR"])

## Q22 ----
# Find the % of schools where all the students obtained the Bac
sum(ival$obs_success == 100) / length(ival$name) * 100

## Q23 ----
# The dataset "IVAL" also includes an indicator of "added values", 
# which tries to describe the contribution of each school to the students' achievement
# this "added values" can be calculated by taking the difference between observed and expected success rates at the BAC
# Create a new variable "added_values" which would take positive values if the students had a higher success rate than the one expected
# and negative values if the observed result was lower than the expected one.
ival$added_values <- ival$obs_success - ival$exp_success

## Q24 ----
# Calculate the average "added_values", that would indicates if in average, there was a positive or negative effect of schools
mean(ival$added_values)

## Q25 ----
# Compare the average "added_values" between public and private schools.
# Do public and private schools differ in average in terms of their capacity to pull their students upwards/downwards in comparison with the "expected model".
mean(ival$added_values[ival$PU_PR == "PU"])
mean(ival$added_values[ival$PU_PR == "PR"])

## Q26 ----
# Like Q14, compare the average added values in terms of "mention rates" between public and private schools.
mean(ival$obs_mention[ival$PU_PR == "PU"] - ival$exp_mention[ival$PU_PR == "PU"])
mean(ival$obs_mention[ival$PU_PR == "PR"] - ival$exp_mention[ival$PU_PR == "PR"])

## Q27 ----
# Compare the average of the observed success rates among high schools in France
# and the overall success rate at the BAC in France as a whole
#(hint : remember the example of "abstention rate")
#average of "abstention rates" in 2 electoral constituencies not equal to the overall abstention rate of the two constituencies

#average of observed success rates
mean(ival$obs_success)

#overall success rate : number of successful students/total number
sum(ival$obs_success * ival$num_stu) / sum(ival$num_stu)

## Q28 ----
# Explain how and why there is a difference between the two values found in Q27

# we actually observe that the successful students are concentrated in schools with small student sizes 
# while in schools with a lower success rate, the number of students is greater
# this disparity artificially increases the average of the observed success rates,
# when the overall success rate remains stable.

# extra ----
# If you've finished all of the questions above, play with the data ! 
# calculate the average, minimum, maximum in different academies...
# find the high school with the highest added value, etc...
# Enjoy "exploring" the data !
