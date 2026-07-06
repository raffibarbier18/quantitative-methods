# Session 4 : R data.frame : 

#if you have some objects storeed from the previous sessions, you can erase them with : 
rm(list=ls())

# Working Directory ----
#working directory : a folder that is used by R/ R Studio.
#If we ask R to find a dataset "us.rds", R will check if it finds "us.rds" in this folder (and not in any other folder)
#If we ask R to create a new file, R will create it in this working directory.

## set working directory ----
# Create manually a folder for this course (if not created yet)
# and Use the folder as the Working Directory

# In order to set/change working directory, there are 2 methods
# 1) From the tool bar, session > Set Working Directory > Choose Directory
# 2) Use "setwd()" function and indicate the path (the place of the folder to be used)

# To do this with Method 1,
# session > Set Working Directory > Choose Directory
# and choose the folder created above

# or, use "setwd()" Method 2 
# you can simply copy a line created by Method 1


## Method 1 is actually a part of user-friendly functions of R Studio 
# Remember : R itself is a programming language, R Studio is an interface to make the use of R easier.


# US Election 2024 ----
# There are different websites that provide electoral results of the elction
# From BBC : https://www.bbc.co.uk/news/articles/cvglg3klrpzo
# "us_election_results.xlsx" is a copy of the table

# We would like to analyse the dataset in R : how to import ? 

# Install a package "readxl" which is a package to read an excel file
install.packages("readxl")
#library to load 
library(readxl)

# If the datafile is correctly placed within the working directory, the line below will read the excel file
us<-read_excel("us_election_results.xlsx - Feuil1.csv")

#str() to check the variables
str(us)

#head() displays first 6 rows of the data
head(us)

#tail() displays first 6 rows of the data
tail(us)

#Any comment on "Votes" variable ?
us$Votes
# Take a look at the original file : "comma" is not correctly read
# Sometimes, it's easier to correct directly in the excel file 
# WINDOWS : Ctrl+F  / MAC : (Command)+F to replace "," by "" in the "Votes" column
# save it as "us_election_results_clean.xlsx" and read the data with the script below
us<-read_excel("us_election_results_clean.xlsx")

#If you have any trouble reading the data, or if you are lost, 
# please download a csv file "us_election_results.csv"
# and copy and run the following script : us<-read.csv("us_election_results.csv")

#check the type of variable : Votes
class(us$Votes)

#sometimes, the data is not correctly read. A quick visual check shows that the data is correctly read
# but the variable type is not correct.
# as character, you cannot do any mathematical operation
sum(us$Votes)

#convert "character" to "numeric" 
as.numeric(us$Votes)
# overwrite the original variable by the converted variable 
us$Votes <- as.numeric(us$Votes)
#now mathematical operations are possible
sum(us$Votes)



#Q1. Check the variable type of "Electoral Votes" and convert it into numeric if necessary ----
class(us$`Electoral votes`)
us$`Electoral votes` <- as.numeric(us$`Electoral votes`)


# a new function "table()" is a function to count the values 
table(us$Candidate)

# For Donald Trump and Kamala Harris, we sometimes see "wins".
# we would like to remove this qualification to have the same "value"
# in order to modify directly text data in R, a package "stringr" is commonly used
# Load stringr : this package was installed in the 1st session
library(stringr)
# If error, install the package : install.packages("stringr")

#str_replace_all() is a function to replace "string" texts 
# str_replace_all(VECTOR, pattern= "Original text", replacement= "New text")
# ex : In "I am French", "French is replaced by "American"
str_replace_all("I am French",pattern = "French", replacement = "American")
# From "us$Candidate", "Donald Trump wins" is replaced by "Donald Trump"
str_replace_all(us$Candidate, pattern= "Donald Trump wins", replacement = "Donald Trump" )

#the script above create a new vector with the replaced texts, but it is not reflected in the data
# we should therefore overwrite the original variable by this new vector 
us$Candidate <- str_replace_all(us$Candidate, pattern= "Donald Trump wins", replacement = "Donald Trump" )

# Q2. Replace the "Kamala Harris wins" by "Kamala Harris"  ----
# make sure the change is reflected in the dataset
us$Candidate <- str_replace_all(us$Candidate, pattern= "Kamala Harris wins", replacement = "Kamala Harris" )

# Q3. with "table()" function, make sure that "wins" qualification does not appear ----
table(us$Candidate)

# There was actually a single line of command that could have done the job.
# In order to do "Donald Trump wins" ==> "Donald Trump" and "Kamala Harris wins" ==> "Kamala Harris" at the same time, 
# we could also say that we remove " wins". 

#Q4. calculate the total votes obtained by D. Trump ----
sum(us$Votes[us$Candidate == "Donald Trump"])

#Q5. calculate the ratio (total votes Trump)/(total votes Harris) ----
# and ratio (Total electoral votes Trump)/(total electoral votes Harris)
sum(us$Votes[us$Candidate == "Donald Trump"])/sum(us$Votes[us$Candidate == "Kamala Harris"])
sum(us$`Electoral votes`[us$Candidate == "Donald Trump"])/sum(us$`Electoral votes`[us$Candidate == "Kamala Harris"])

# manually calculate the vote shared ----
# we create a new variable "vs" which has 0 as its initial value
us$vs <-0

# how to calculate the vote share of Trump in Alaska ? 


#Find the total number of votes in Alaska
total<-sum(us$Votes[us$State=="Alaska"])
# vote obtained by each candidate in Alaska
us$Votes[us$State=="Alaska"]
# Vote share = vote obtained / total
us$Votes[us$State=="Alaska"]/total*100

#the values above should be inserted into the "vs" variable priviously created
# those values should be used to overwrite only for Alaska
us$vs[us$State=="Alaska"]
#replace
us$vs[us$State=="Alaska"]<-us$Votes[us$State=="Alaska"]/total*100

#Q6. Calculate the vote share in Alabama ----
total<-sum(us$Votes[us$State=="Alabama"])
us$vs[us$State=="Alabama"] <- us$Votes[us$State=="Alabama"]/total*100
us$vs[us$State=="Alabama"]


# In the end, if you would like to calculate for all states, you need to do ...
# step1 : find the total number of votes
total<-sum(us$Votes[us$State=="STATE"])
# step2 : calculate the vote share 
us$Votes[us$State=="STATE"]/total*100
# Step3 : put the values in "vs" column
us$vs[us$State=="STATE"]<-us$Votes[us$State=="STATE"]/total*100

#and change the state name one by one....
# this type of repeated operations can be automated
# loop : repetition of a specific set of instruction

# make a vector "states" containing the names of states 
# "names()" function retrieves the names of table
states<-names(table(us$State))
#check this vector 
states

#the idea is the 3 steps above is repeated by using each element of "states" vector 
# print() function displays the name 
# I create a new object "st" which takes each element of the vector "states"
for (st in states){
  #then print(st) for each iteration
  print(st)
}

#To make the operation clear, display a message at the end of each loop after 0.1 second 
for (st in states){
  #then print(st) for each iteration
  print(st)
  #display message 
  print("Waiting for the next iteration")
  #wait 0.1 second
  Sys.sleep(0.1)
}

# Then I do the 3 steps using the same logic 
for (st in states){
  #then print(st) for each repetition
  print(st)
  # step1 : find the total number of votes
  total<-sum(us$Votes[us$State==st])
  # step2 : calculate the vote share 
  us$Votes[us$State==st]/total*100
  # Step3 : put the values in "vs" column
  us$vs[us$State==st]<-us$Votes[us$State==st]/total*100
}

#check the variable "vs" in "us" data.frame
us$vs

#Round the value with 1 decimal number 
round(us$vs, digits = 1)
us$vs<-round(us$vs, digits = 1)

#I check if the BBC database is correct 
#check BBC's "Vote share" variable
us$`Vote share`
class(us$`Vote share`)

#because of "%", the varialbe is not understood as numerical
#I remove "%" by replacing it by nothing
us$`Vote share`<-str_replace_all(us$`Vote share`,pattern="%", replacement = "")

# then convert into a numerical variable 
us$`Vote share`<-as.numeric(us$`Vote share`)

#compare two variables "Vote share" and "vs"
us$`Vote share`==us$vs
#are they any "FALSE" ? 
# we can use "table()" 
table(us$`Vote share`==us$vs)

#BBC's calculation is correct!!

# change variable's name ----
#check the column names of us
colnames(us)
#the last variable is "vs" we created


# we can change the column name
# change "vs" into "vote_share_calculated"
# we at first identify the value to be changed
# ==> the 8th element of colnames(us) is "vs"
colnames(us)[8]
# we overwrite this value with "vote_share_calculated" (the same idea as overwriting an object)
colnames(us)[8]<- "vote_share_calculated"

#recheck the colnames
colnames(us)

#4. selection from a data.frame ----
# an additional line to convert "us" into a classic "data.frame"
# a dataset read by read_xlsx() has a specific format called tibble, which is an enhanced data.frame
us<-as.data.frame(us)

# Remember : square brackets[] are used to select a element/elements from a vector
# For a data.frame, we use the same idea, but with two dimensions (row and column)
# DF[ 2 , 3] where DF = data.frame, 2 = selected rows, 3 = selected columns
# find the value of the 2nd row, 3th column in us data 
us[2,3]

##Selection of all rows/ all columns 
# DF[R , C] is the universal command where the comma "," separates the rows and columns
# DF[  , C ] : when we have no restriction on rows (=select all individuals), we leave the first part empty
# DF[R  ,  ] : when we have no restriction on columns (=select all variables), we leave the second part empty

#select the 2nd variable with all rows(with no restriction on rows)
us[ ,2]
#This is exactly the same as us$Candidate
us$Candidate

# we can select columns either by :
# - its order : 2nd column, 5th column etc.
# - column name : "Candidate", "Votes", etc.
# - "$" : df name + $ + variable name

#us[ ,3] is the same as us$Party, which is the same as : 
us[, "Party"]

# the selection with [] is more flexible because...
# select 2nd and 4th variable from us
us[, c(2,4)]
#which is the same as : 
us[,c("Candidate","Votes")]

# this selection of 2 variables is not possible with "$" (which is used to select only 1 variable)

# selection of rows 
#select the 1st row with all variables
us[1, ]

#select first 5 rows with all variables
us[1:5, ]

## reorder the rows  ----
# we use the "order()" function as the indicator of order
# order() function will give a vector to reorganize based on the argument
# ==> we would like to order the data so that the electoral results are ordered based on electoral votes
# ex ) order(us$Votes) gives us the order so that the results are ordered from the smaller to the largest
# this "order(us$Votes) should be used as a "selection" for the rows
us[order(us$Votes) , ]
# the command above simply orders the data frame
# we can store the ordered data frame as a new object "us2"
us2 <- us[order(us$Votes) , ]
#View(us2) to check the stored data
View(us2)

#decreasing order can be specified within "order()" function 
# we can store the ordered data frame as a new object "us2"
us3 <- us[order(us$Votes, decreasing =TRUE) , ]
View(us3)

#different selections can be combined 
# we would like to have the top 100 largest votes obtained by a candidate
#us3 is already ordered : select from 1 to 100, and only two variables
us3[1:100,c("Candidate","Votes")]
# we store this selection as us3
us4 <-us3[1:100,c("Candidate","Votes")]

# creation of a subset ----
# A common use of this selection with [] is to create a subset based on a condition
# Ex) we are interested in checking only D. Trump and K. Harris

# the condition is : 
us$Candidate =="Donald Trump" | us$Candidate=="Kamala Harris"
# this condition is used as a selection of rows
# note that there is no selection for columns
us[us$Candidate =="Donald Trump" | us$Candidate=="Kamala Harris", ]

# this selected subset is stored as "DT_KH"
DT_KH <- us[us$Candidate =="Donald Trump" | us$Candidate=="Kamala Harris", ]

# Or sometimes, creation of a subset can make calculations easier
# Results for Trump
tr<-us[us$Candidate=="Donald Trump",]
# Total Votes
sum(tr$Votes)
# Total elecotral votes
sum(tr$`Electoral votes`)



#  Load the data from the European Social Survey Round 10 ----
# We can use "File > import dataset > from text(base) 
## the file name is "ESS10.csv", and store the loaded data into an object named "ess"
ess <-read.csv("ESS10.csv")
View(ess)

# Q7 find the number of observations, variables ----
dim(ess)

#Q8 display the variable names ----
colnames(ess)

#Q9 display the first 6 rows of the variable "yrbrn" (birth year) ----
ess$yrbrn[1:6]



#Q10 the dataset ESS has a column named "yrbrn" ----
# we would like to create a new variable "age_c" within ess (data.frame object)
# which indicates the age of the respondent in 2020.
ess$age_c <- 2020 - ess$yrbrn

#Q11 Rename the variable "Age" created above as "age_calculated" ----
# hint : a newly created variable is always located at the end
colnames(ess)[ncol(ess)] <- "age_calculated"


#Q12 From "ess", create a new object "ess2" containing ----
# only the following variables 
# - "cntry"(country)
# - "netustm"(Internet use time in minutes)
# - "nwspol" (Time spent reading/watching/listening to news)
# - "agea" (Age)
ess2 <- ess[, c("cntry", "netustm", "nwspol", "agea")]

head(ess2)
View(ess2)

#Q13 Using "ess2" created above, create "essfr" which contains only French respondents ----
essfr <- ess2[ess2$cntry == "FR",]
head(essfr)

#Q14 Reorder "essfr" so that the respondents are ordered from the youngest to the oldest ----
# overwrite "essfr" so that the ordered data frame is conserved
essfr <- essfr[order(essfr$agea),]
head(essfr)

#Q15 In the ess data, "netustm" indicates the time spent on the internet on  typical day ----
# the time is indicated in minutes
# create a new variable "netustm_hour" within "essfr" data frame, 
# which indicates the time spent on the internet in hours rather than minutes.
essfr$netustm_hour <- essfr$netustm / 60
head(essfr)


#Q16 Calculate the average hours French respondents spend on the internet ----
# hint : the variable has some specific values :
# netustm
# Internet use, how much time on typical day, in minutes
# Value	Category
# 6666	Not applicable*
# 7777	Refusal*
# 8888	Don't know*
# 9999	No answer*
mean(essfr$netustm_hour[essfr$netustm!=6666 & essfr$netustm!=7777 & essfr$netustm!=8888 &essfr$netustm!=9999])
View(essfr)

#Q17 calculate the average hours spent on the internet by young French respondents (30 years old or less) ----
mean(essfr$netustm_hour[essfr$netustm!=6666 &
                          essfr$netustm!=7777 &
                          essfr$netustm!=8888 &
                          essfr$netustm!=9999 &
                          essfr$agea <= 30])

#Q18 Open the file "s4_collective_exercise.xlsx" on the google drive in the folder S4 ----
# Each student is given a specific country.
# For the assigned country, calculate and report : 
# 1) average time spent on the internet
ess3 <- ess[, c("cntry", "netustm", "nwspol", "agea")]
esspt <- ess3[ess2$cntry == "PT",]
View(esspt)
esspt$netustm_hour <- esspt$netustm / 60
mean(esspt$netustm_hour)
# 2) average time spent on the internet among the young respondents (30 or less)
mean(esspt$netustm_hour[esspt$netustm!=6666 &
                          esspt$netustm!=7777 &
                          esspt$netustm!=8888 &
                          esspt$netustm!=9999])

mean(esspt$netustm_hour[esspt$netustm!=6666 &
                          esspt$netustm!=7777 &
                          esspt$netustm!=8888 &
                          esspt$netustm!=9999 &
                          esspt$agea <= 30])

# 3) average time spent reading/watching/listening to news
esspt$nwspol_hour <- esspt$nwspol / 60
View(esspt)
mean(esspt$nwspol_hour[esspt$nwspol!=6666 &
                          esspt$nwspol!=7777 &
                          esspt$nwspol!=8888 &
                          esspt$nwspol!=9999 &
                          esspt$agea <= 30])

# 4) average time spent reading/watching/listening to news among the young respondents (30 or less)

# please do not download the file, but report the values directly in the shared google sheet online
