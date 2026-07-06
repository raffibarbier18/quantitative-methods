# S2 

# If you have stored objects from the last session, you can remove them with the following script 
rm(list=ls())

# when a line starts with "#", it is a comment (not executed by "Run")
# when a line starts with "#" and ends with "----", it is a chapter
# when a line starts with "##" (2 #s) and ends with "----", it is a section inside the chapter

# Example : chapter  ----
## example : section within the chapter ----

# R packages ----
#install.packages("PACKAGE_NAME") to download a package
#library("PACKAGE_NAME) to use the downloaded package
# "stringr" : a package for text data
install.packages("stringr")
library(stringr)
# jsonlite : a package to read "json" file : 
# json is a common format used by API to share data
# a file has an extension ".json"
install.packages("jsonlite")
library(jsonlite)

## Q1. install a package named "wordcloud2" ----
install.packages("wordcloud2")

## Q2. load the package downloaded above with "library" to use in R Studio ----
library(wordcloud2)

# Wordcloud ----
# The last demonstration of R is a wordcloud representation.
# A wordcloud is used to empirically identify key words or key concepts from the text data.
# A demonstration with HAL : https://en.wikipedia.org/wiki/HAL_(open_archive)
# HAL has an API accesspoint, which is basically a webpage where we only get the content(data) rather than formatted webpages.
# Ex) We check publications using the term "Election".
#https://api.archives-ouvertes.fr/search/?q=Election&rows=5000&sort=producedDateY_i%20desc&fl=halId_s,title_s,authFullName_s,authLastName_s,authFirstName_s,producedDate_s,producedDateY_i,language_s,label_s,description_s,keyword_s
# we can be interested in knowing keywords that are frequently used by recent publications.

#below is a predefined command for generating a wordcloud
#simply run the command

wordcloud_hal<-function(search="test", min.freq=5){
  search0 <- str_replace_all(search," ","%20")
  url<-paste0("https://api.archives-ouvertes.fr/search/?q=%22",search0,"%22&rows=5000&sort=producedDateY_i%20desc&fl=halId_s,title_s,authFullName_s,authLastName_s,authFirstName_s,producedDate_s,producedDateY_i,language_s,label_s,description_s,keyword_s")
  d<-fromJSON(url)$response$docs
  text<-unlist(d$keyword_s)
  df <- as.data.frame(table(tolower(text)))
  df<-df[order(df$Freq, decreasing = T),]
  df<-df[df$Var1 !=search,]
  wordcloud2(data=df[df$Freq>min.freq,])
}

#then we generate a wordcloud from publications using a term "election"
wordcloud_hal("election")

##Q3 : try any keywords you like----
# and for the online document, copy the script
wordcloud_hal("usa")


# R objects ---- 
## assignment of a single value into a new object
# creation of "m1" containing the number of registered voters in the 1st constituency of Marne : 73920
m1 <- 73920

# creation of "m1a" containing the number of voters who abstained in the same constituency : 20903
m1a <- 20903

#abstention rate
m1a / m1


#Relational Operators ----
#greater/smaller than : ">" & "<"
#the output is Boolean (logical): TRUE or FALSE
30 > 20
10 > 20
# ** = squaring 5**2 = 5^2 = 5*5
5**2 >25


#greater/smaller than or equal to : ">=", "<="
5**2 >=25


# Exactly equal to : "=="
25.1 ==25
5**2 ==25

# Not equal to : "!="
25.1 !=25
5**2 !=25

# In the 2nd constituency of Marne,
# the number of registered voters and that of abstainers are respectively : 
# 74347	and 20162


# Q4. Create new two objects named "m2" and "m2a"  ---- 
# m2 should represent the number of registered voters
# m2a should represent the number of abstainers
m2 <- 74347
m2a <- 20162

# Q5. Compare and find if the abstention rate in the 2nd constituency of Marne is higher than the rate in the 1st constituency ----
# write a script which gives you the answer to the question above with TRUE or FALSE
m2a/m2 > m1a/m1


## Elementary commands in R : expressions or assignments ----
# In R, there are 2 basic types of command : display the result or store a new object
# Expression : the command executed, and the value is lost
50+600*0.6

# Assignment : the command executed, the expression evaluated and the value stored in the object (but not printed)
test<-50+600*0.6

# you can partially run a command by selecting only a part + run
# select only "600*0.6" to see the partial output
50+600*0.6

# R language is "case sensitive"
usd <-0.96
USD <-0.98
#those are two distinct objects
usd
USD


# assignment is possible with "=" but not recommended
# because it can be confusing 
usd = 1.25

# a decimal number is expressed with a period (.) rather than a comma (,)
# this might depend on the language setting
#25.1
25.1
#25,1 is not understood
# "," is used to separate elements
25,1

# From value to vector ----
# There are different types of R objects : it can be a single value or even a set of values
# A vector is a single entity consisting of an collection of elements.
# A vector can contain numbers  but also texts (such as country names)
# A numeric vector = a collection of numbers.
# use "c()" to combine Values into a Vector
# "," to separate elements
# create a vector of 73920,74347 & 79952 (number of registered voters in Marnes)
c(73920,74347, 79952)

#try () without "c".
# error because not understood by R
(73920,74347, 79952)

#c() is a function to combine elements, but does not store the output
# the output can be stored as a new object with an assignment " <- " 

## create a vector containing 73920,74347, 79952 and store it as a new object named "m" 
m<-c(73920,74347, 79952)


# Q6. Create a vector "ma" which contains the number of abstainers from the same constituencies in Marne ----
# 20903,20162, 21754
ma <- c(20903,20162, 21754)

# Operations with vector ----
# Mathematical operations can be directed applied to a vector
# a vector of (1,2,3,4,5) multiplied by 3
c(1,2,3,4,5)*3

# a vector of (1,2,3,4,5) multiplied by itself
c(1,2,3,4,5)*c(1,2,3,4,5)

# a relational operation
# check if each element is greater than 3
# !! the output is also a vector !!
c(1,2,3,4,5)>3

# Q7. Calculate the abstention rates in 3 constituencies of Marne using two vectors "m" and "ma" (Q6 should be completed before) ----
ma / m

## add elements to a vector : c() ----
# we use "c()" the function to add elements
# c(old_vector, new_value) : this will create a new vector
# creation of "v" containing 19.9 and 20
v<- c(19.9,20)
#display the created object
v
# add 20.25 to this object
c(v,20.25)
#however, the function above adds 20.25 but does not store
# "v" is still with only 2 values
v
# we update the object by over-writing the same object
v <- c(v, 20.25)
# now "v" contains 3 values
v


#combine two vectors : m & v
#decimal numbers are added to "m", in order to have the same display format
c(m,v)

## Q8 add elements----
# In the 4th and 5th constituencies of Marne, the number of registered voters were respectively : 76591 , 75834
# and the number of abstainers : 20267, 17924
# add those elements to vectors "m" and "ma"(containing currently voters / abstainers for 3 constituencies)
m <- c(m, 76591 , 75834)
ma <- c(ma, 20267, 17924)

## Q9 Using the two vectors above, calculate the abstention rate in 5 constituencies (express the rate in %) ----
paste(round((ma / m)*100, digits = 2), "%", sep = "")

# Function in R ----
#  Function : a specific code which is predefined and used to be applied on some R objects.
# a Function in R is composed of "function_name" + "()" where "()" can contain R objects.
# function(object) : we apply the function to the object. 
# The object in the parenthesis is called "argument".
# c() is a function which combines arguments(=objects) in the parenthesis.

# A function can take different types of arguments : a value, a vector, multiple objects

## A simple function with one argument ----
# A simple function can work on an object : FUNCTION(OBJECT)
# A function "length()" counts the number of elements in the vector : length() 
length(ma)

##  Compare the length of ma and m
# use a relational operator ">".
length(ma) > length(m)

####  Compare the length of ma and a new vector combining m and a new value (25000)
# use a relational operator ">".
length(ma) > length(c(m,25000))

# Another useful function is "round()"
# This function will round values 
round(3.14)
# abstention rate expressed in %, rounded
ma/m*100
round(ma/m*100)

# Find the average number of registered voters in Marne
mean(m)

# Find the total number of registered voters in Marne
sum(m)

# minimum and maximum values
# minimum : min()
min(m)
# maximum : max()
max(m)


# Q10 Find the average value of the vector "m" without "mean()" ----
# Avoid any manual input of numerical values 
sum(m)/length(m)


# Q11. Find the overall abstention rate in Marne (5 constituencies) ----
sum(ma)/sum(m)

# Q12.Write an instruction to check if the abstention rate in each constituency ----
# is greater than the overall abstention rate of the same department 
ma/m > sum(ma)/sum(m)


# Q13. Calculate the proportion of registered voters in each constituency in Marne----
# in order to see how voters are distributed in 5 constituencies
# expressed as % of the total number of registered voters within the department
# round the number
round(m/sum(m), 2)



# selection / extraction of elements from a vector ----
#get a specific element of a vector : [n]
#vector[1] : the 1st element of "vector"

#the second element of m is
m[2]


#get several elements of a vector
#get 1st and 3rd elements
# for this, we needs a set of values (1st & 3rd) to indicate the positions
# ==> the indication of the positions itself will be a vector : c(1,3)
# this vector c(1,3) will be used within the square bracket []
m[c(1,3)]

# get elements based on a condition
# within the square brackets [], we can put a condition to extract only elements that satisfy the condition
# we would like to get only elements greater than 76000 from "m"
# the condition is m>76000
# this condition will be used within []
m[m>76000]

#we can store the extracted values as a new object 
# newm will be a value only greater than 76000
newm <-m[m>76000]
newm


# From Google Drive, download "session2_data.RData" ----
# Go to "File" > "Open File" and open "session2_data.RData"
# this will import 4 vectors : 
# paris : number of registered voters in Paris
# parisa : number of abstainers in paris
# all : number of registered voters in all constituencies
# alla : number of abstainers in all constituencies
# Make sure you see those 4 elements in "Environment" tab (top right window of R Studio)

# Q14. Find the number of constituencies in Paris ----
length(paris)

# Q15. calculate the abstention rate in each constituency in Paris ----
parisa/paris

# Q16. Find the highest abstention rate among constituencies in Paris ----
parisar <- parisa/paris
max(parisar)

# Q17. Calculate the abstention rate in Paris as a whole ----
sum(parisa)/sum(paris)


# Q18. calculate the number of constituencies in France using the vector named "all" ----
length(all)

# Q19. using "all", create a new vector "all_new" which contains only values greater than 100000 ----
all_new <- all[all>100000]

# Q20. Create "alla_new" which contains the number of abstainers in constituencies ----
# where the number of registered voters is greater than 100000
alla_new <- alla[all>100000]
alla_new

# Q21. find the minimum abstention rate among constituencies with more than 100000 registered voters ----
min(alla_new/all_new)

# Q22. Find the highest abstention rate among constituencies whose number of registered voters is smaller than ----
# the average number of registered voters of all constituencies 
max(alla[all< mean(all)]/all[all< mean(all)])


