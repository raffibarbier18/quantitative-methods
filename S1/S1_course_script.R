# Session 1 : R script
# R script : a comment starts with a "#"
# ==> A comment is a line that cannot be executed (ignored when executed)
# when a line starts with "#", it is a comment (not executed by "Run")

# execute a first command
# go to the line below and click on "Run" (or Ctrl+Enter)
# the answer is displayed below
1 + 2 

# Common operations are accepted in R
# try operations below and run the commands
# addition: 10 + 60
10+60 

# subtraction : 60-50
60-50

# multiplication : 60 * 2
60 * 2

# division : 90/6 
90 /6

# Abstention rate example ----
# when you have four "-"s (----) at the end of a comment, it is considered as a "chapter" and is referenced in the table of contents.


# 2 constituencies in a French "département" : 
# Constituency A : abstention rate  =  20%
# Constituency B : abstention rate  =  30%
# Abstention rate in this département = ??

# Def : Abstention rate = N. of Abstention / N. of registered voters

# Constituency A : Abstention = 20 000 / Registered = 100 000
# Constituency B : Abstention = 60 000 / Registered = 200 000

#Q1 : calculate the abstention rate in each constituency in decimal numbers----
#Constituency A
20000/100000

#Constituency B
60000/200000

#Q2 : Express the abstention rate calculated in Q1 in % ----
#Constituency A
paste0((20000/100000)*100, "%")

#Constituency B
paste0((60000/200000)*100, "%")


#Q3 : calculate the abstention rate in this département ----
(20000+60000)/(100000+200000)

#Q4 : Imagine there is also another constituency with N registered = 300 000 ----
# and the abstention rate = 40%. Calculate the abstention rate in this département
# (with 3 constituencies)
(20000 + 60000 + (300000*0.4)) / (100000 + 200000 + 300000)


# French Legislative Elections : 2024 1st round ----
# Results at constituency level
# find and download the data 
# https://explore.data.gouv.fr/fr/datasets/6682d0c255dcda5df20b1d90/#/resources/27345cbc-7e49-4050-8cfc-be3ad1865890


#Q5 : Find (manually) the number of constituencies in "Marne" (Department where Reims is located) ----
5

#Q6 : Calculate using R the abstention rate in the 1st constituency of Marne ----
26815/75390

#Q7 : Calculate the abstention rate in Marne (all constituencies combined)----
sum(26815,25184,26708,27404,23631)/sum(75390, 74627, 78476, 77894, 75602)

# R objects ---- 
# Notion of objects in R : R is an object-oriented programming language
# We create/define "objects" which can be stored and re-used.
# Everything can be an object : it can be...
# a value (1 or 5)
# a text("University")
# a set of values(1,2 and 3)
# a dataset (responses from 100 individuals to a questionnaire)

# each object has a unique name, and associated to the content we "assign"

# Object assignment ----
# ex) exchange rate Euro/Dollar : 0.86 Euro = 1 US dollar
# we create an object named "usd". We assign 0.86 to this object.
# An R object can be created by assigning its content.
# The command to create an object is : 
# OBJECT <- CONTENT
# We put "CONTENT" inside "OBJECT" with the arrow "<-"
# creation of "usd" containing 0.86
usd <- 0.95

# once run (and if no error), R does not display any output,
# but "usd" appears in the environment
# if we run "usd" as a new command, its content is displayed.
usd

# The utility of R objects is that we can directly use the object in commands
# ex) 10 dollars in euros
10*usd

# Q8. calculate the price in euros for 9 products whose unit price = 5 dollars using the object "usd" ----
# ==> 9 products (5 dollars / product)
9*5*usd


# Q9. Calculate the price in euros if you buy a list of following products ---- 
# 1) 5 PCs : 500 dollars / PC
5*500*usd
# 2) 10 desks : 200 dollars / desk
10*200*usd
# 3) 5 chairs : 100 dollars / chair
5*100*usd


# Q10. The exchange rate evolved: 0.95 Euro = 1 US dollar ----
# assign this new value to the object "usd" to update the exchange rate
# and recalculate the prince for the previous question

# 1) 5 PCs : 500 dollars / PC
5*500*usd
# 2) 10 desks : 200 dollars / desk
10*200*usd
# 3) 5 chairs : 100 dollars / chair
5*100*usd

# R packages ----
# Download a package : install.packages("PACKAGE_NAME_HERE")
# the package is installed on your computer (to be downloaded only once)
# then Load the package into the R session when using it : library(PACKAGE_NAME_HERE)
# the package should be loaded every time you launch R Studio.
# !! The package should be put within the quotation marks for "install.packages"
# the difference between "install.packages" and "load" can be understood as follows : 
# "install.packages" : download the package as if you installed a new application from Google Play Store/Apple Store
# "library" : open the package to use as if you tapped on the downloaded application's icon

# package called "httr" : R pachage to work with Urls and Https
# download
install.packages("httr")
# open
library(httr)

# A simplified logic of R ----
# A typical use of R in Social Sciences: 
# we create a new object which contains a data set
# we decide the type of calculation (summary of data)
# we compare the summary by group : impact of group on the studied subject

# demonstration : scripts below are not asked for the midterm

# Step 1 : get a dataset 
# For this example, please run the following line 
#download a dataset from "data.gouv.fr"
GET("https://www.data.gouv.fr/api/1/datasets/r/5163f2e3-1362-4c35-89a0-1934bb74f2d9", write_disk(tf <- tempfile(fileext = ".txt")))

#create an new object "data" which contains the dataset
data <- read.csv(tf,sep=";", quote="",dec = ",")

#check the dataset
View(data)

#Step 2 : calculate the abstention rate in Marne
# No need to understand the script for now, you have the whole semester to do this !
sum(data$Abstentions[data$Libellé.département=="Marne"])/sum(data$Inscrits[data$Libellé.département=="Marne"])*100

#Step 3 : compare with another department
# Example : Paris
sum(data$Abstentions[data$Libellé.département=="Paris"])/sum(data$Inscrits[data$Libellé.département=="Paris"])*100

# Practical use of R ----
# So why R ? In the Social Sciences, the comparison is fundamental
# You often need to compare to better understand the numbers
# Comparison = repetition of the same procedure
# In Excel, you need to repeat the same operation = it takes a long time !
# In R, you can copy and paste the same calculation and simply change the "group".
# Furthermore, you can even "save" the calculation ! 

# Calculation of Departmental Abstention : created by the instructor
# Run the following line
find_abs_rate<-function(dep=NA) cat("The abstention rate in ",dep, " is ", sum(data$Abstentions[data$Libellé.département==dep])/sum(data$Inscrits[data$Libellé.département==dep])*100, " %")

#Do you find "find_abs_rate" in the top-right environment area under "functions" ? 
# You can now use this "find_abs_rate" to calculate the abstention rate by giving the department name!

#Marne
find_abs_rate("Marne")
#Paris
find_abs_rate("Paris")

# Q11. find the abstention rate in "Manche" using "find_abs_rate" ----
find_abs_rate("Manche")

# To study the COVID19's effect, you're interested in comparing the evolution of COVID in different countries.
# you need to get data from different countries.
# There are some projects that compile and distribute the data.
# "covid19datahub" is one of them : https://github.com/covid19datahub/COVID19
# They created a R package "COVID19" containing the data.

# install the package "COVID19"
install.packages("COVID19")

#load the package
library(COVID19)

# Q12: install and load the package "ggplot2" (widely used R package for figures) ----
install.packages("ggplot2")
library(ggplot2)

# Demonstration : below is a pre-defined code to produce weekly evolution of COVID.
# Run the command below : the following 8 lines will be executed as a single command
weekly_evo_covid<-function(cnt1 = "US",cnt2 = NULL){
  x <- covid19(country = c(cnt1,cnt2), level = 1)
  x$new_confirmed<-c(NA,diff(x$confirmed))
  x$weekStart <- x$date - as.POSIXlt(x$date)$wday
  x$new_confirmed[x$new_confirmed<0]<-0
  x <- aggregate(list("new_confirmed"=x$new_confirmed),by=list("weekStart"=x$weekStart,"country"=x$administrative_area_level_1), FUN=sum)
  ggplot(data=x, aes(x=weekStart, y = new_confirmed,color=country))+geom_line()
}

# and then run the command "weekly_evo_covid("France")" to make a figure
# the function works by putting a quoted country name within the parenthesis 
weekly_evo_covid("France")

# Q13. try different countries to see the evolution ----
# the country name should always be placed within "".
# available countries : "Afghanistan,Argentina,Australia,Austria,Belgium,Brazil,Canada,Chile,Colombia,Croatia,Czech Republic,Denmark,France,Germany,Haiti,India,Ireland,Italy,Japan,Lithuania,Mexico,Netherlands,Pakistan,Peru,Portugal,Russia,South Africa,Spain,Sweden,Switzerland,Taiwan,Thailand,Ukraine,United Kingdom,United States"
weekly_evo_covid("Italy")
weekly_evo_covid("United States")

weekly_evo_covid("Italy", "United States")

# you can also put up to 2 country names to make a figure
weekly_evo_covid("Australia","Argentina")
