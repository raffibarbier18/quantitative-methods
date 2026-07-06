# Session 5 : Univariate statistics 

# Working Directory ----

# Create manually a folder for this course
# and Use the folder as the Working Directory

#Download all files from Google Drive and place them in a specific folder

#set up working directory : use the folder as working directory
# session > Set Working Directory > Choose Directory

# Univariate statistics ----
## Load the data in R ----
#we use read.csv() to read a csv format data
#store the loaded data into an R object named "fr"
#Load data
fr<-read.csv("ISSP_2019_FR_selected_variables.csv")
View(fr)

#the data : ISSP 2019 French respondents : 1598 individuals
# extracted variables :AGE +  estimated and ideal salary of different jobs
#FR: Monthly income in EUR after deduction of social security contributions, but before deduction of taxes.

#v11 : About how much do you think a doctor in general practice earns ?
#v14 : How much do you think an unskilled worker in a factory earns ? 
#v15 : How much do you think a cabinet minister in the [national] government earns ?
#v16 : About how much do you think a doctor in general practice should earn ?
#v19 : How much do you think an unskilled worker in a factory should earn ? 
#v20 : How much do you think a cabinet minister in the [national] government should earn ?

#check the variables : colnames(fr)
colnames(fr)

#check the number of observations and variables : dim(fr)
dim(fr)

#check the type of object : class(fr)
class(fr)

#check the type of each variable : str(fr)
str(fr)

# We are interested in knowing how people estimate the salary of different jobs

#display the data
#doctor : v11
fr$v11

#calculation of mean for a doctor
mean(fr$v11)

# ! before any calculation, check if there are any invalid values ! 
#the invalid values are -8 and -9
#-9 No answer
#-8 Don't know

#check
min(fr$v11)
fr$v11[fr$v11<0]

#number of missing values
length(fr$v11[fr$v11 <0])

#those individuals will be "excluded" for this study
#we overwrite "fr" with a condition for rows : fr$v11 !>0 
fr<- fr[fr$v11 >0, ]

#number of respondents : 1549 instead of 1598
nrow(fr)

# We repeat the operation for 6 variables we use
fr<- fr[fr$v14 > 0, ]
fr<- fr[fr$v15 > 0, ]
fr<- fr[fr$v16 > 0, ]
fr<- fr[fr$v19 > 0, ]
fr<- fr[fr$v20 > 0, ]


# in the end, the number of respondents = 1498
nrow(fr)

# the exclusion of those individuals is problematic with regards to the randomness
# however, for operational reasons, this is often necessary
# we can independently check "who" are those non-respondents (age, educational level, etc)

## histogram ----
#we can check the global distribution with "hist()"
# histogram will create different ranges of value and count the frequency 
hist(fr$v11)

#with hist(), the argument "breaks" is used to modify the ranges
# create 100 ranges(classes)
hist(fr$v11, breaks=100)

#we can set up a limit for x using "xlim" argument
# this can be used to make a zoom on the figure
hist(fr$v11,breaks=100, xlim = c(0,30000))
#zoom more
hist(fr$v11,breaks=100, xlim = c(0,20000))

#we put a greater number of breaks to see the details
hist(fr$v11,breaks=200, xlim = c(0,20000))

#breaks argument can also take a vector that will be used as distinct ranges
#breaks at : c(0,100,500,1000,2000,5000,10000,80000)
hist(fr$v11,breaks=c(0,100,500,1000,2000,5000,10000,80000), xlim = c(0,20000))

#creation of sequences with function seq()
#seq() creates a sequence with "from" = start, "to"= end, "by" = step/increment
#seq(from = 0, to =100, by =10) : from 0 to 100 by incrementation of 10
seq(from = 0, to =100, by =10)

#from 0 to 80000 by 500
seq(from=0,to=80000,by=500)

#we use this in the histogram
#we make a great number of ranges by increment of 500
hist(fr$v11,breaks=seq(from=0,to=80000,by=500), xlim = c(0,20000))

#we make a great number of ranges by increment of 100
hist(fr$v11,breaks=seq(from=0,to=80000,by=100), xlim = c(0,20000))

## Measures of position ----
#the average of doctor's salary
mean(fr$v11)

#we can check the max and min 
max(fr$v11)
min(fr$v11)

#we can also check the highest values by ordering the data set
fr_ordered<-fr[order(fr$v11),]
View(fr_ordered)
#we check the last 6 values of v11 with tail() function 
tail(fr_ordered$v11)

#there are some "unreasonably high" values ?
#Those "outliers" can influence the average value

#Median : 50% ==> median(fr$v11)
median(fr$v11)


#quantile(fr$v11, probs = P) where P is the vector of percentiles

#quartiles : 25%, 50%, 75% ==> 0.25, 0.5 , 0.75
#quantile(fr$v11, probs = c(0.25,0.5,0.75))
quantile(fr$v11,probs = c(0.25,0.5,0.75))

#deciles: 10%, 20%,..., 90%
# P = seq(0.1,0.9, by =0.1)
#quantile(fr$v11,probs = seq(from =0.1,to=0.9, by = 0.1))
quantile(fr$v11,probs = seq(0.1,0.9, by = 0.1))

#Measures of dispersion ----
#range : max - mean
#max
max(fr$v11)
#min
min(fr$v11)
#range = max - min
max(fr$v11)-min(fr$v11)

#we also have range() function
range(fr$v11)

#the range is influenced by "outliers"
#interquartile range : Q3 - Q1
quantile(fr$v11, probs = 0.75)
quantile(fr$v11, probs = 0.25)
#manual calculation of IQR
quantile(fr$v11, probs = 0.75)-quantile(fr$v11, probs = 0.25)

#we also have a specific function : IQR()
IQR(fr$v11)

#variance
var(fr$v11)

#standard deviation
sd(fr$v11)

#coefficient of variation
# sd/mean
sd(fr$v11)/mean(fr$v11)
# average = 5971.415
# sd =  4500.254
# coef. variation = 07536327
# ==> the standard deviation (dispersion) represents 75% of the actual mean value

#boxplot:
boxplot(fr$v11)

#high outliers make the graph difficult to see
# we can set a specific limit to the graph
# we add an argument "ylim= c(min, max)"
# boxplot(fr$v11,ylim=c(0,15000)) = we display only values between 0 and 15000
boxplot(fr$v11, ylim=c(0,15000))

#summary() : a useful function to summarize a quantitative variable 
summary(fr$v11)

# Q1 ----
# Calculate the following measures for the estimated salary of unskilled worker (v14) : 
# mean, median, min, D1 (10%), Q1, Q3, D9 (90%), max
# IQR, SD and coef. of variation
mean(fr$v14)
median(fr$v14)
min(fr$v14)
quantile(fr$v14, probs = 0.10)
quantile(fr$v14, probs = 0.25)
quantile(fr$v14, probs = 0.75)
quantile(fr$v14, probs = 0.90)
max(fr$v14)
IQR(fr$v14)
sd(fr$v14)
sd(fr$v14)/mean(fr$v14)

# Q2. ----
# Compare the standard deviation of estimated salaries for doctor (v11),
# unskilled worker (v14), and minister (v15), and make a short comment
sd(fr$v11)
sd(fr$v14)
sd(fr$v15) 
## Standard deviation for higher-income professions is much greater than standard deviation
           ## for unskilled worker, ESPECIALLY as you get into really high income brackets. basically,
           ## estimated salary seems to get exponentially bigger as job prestige increases.

# Q3 ----
# calculate the coefficient of variation instead of S.D. for Q2, and make a short comment
sd(fr$v11) / mean(fr$v11)
sd(fr$v14) / mean(fr$v14)
sd(fr$v15) / mean(fr$v15)

#Q4 ----
# Calculate the following measures for the salary that a doctor should earn (v16) : 
# mean, median, min, D1, Q1, Q3, D9, max
# IQR, SD and coefficient of variation
mean(fr$v16)
median(fr$v16)
min(fr$v16)
quantile(fr$v16, probs = 0.10)
quantile(fr$v16, probs = 0.25)
quantile(fr$v16, probs = 0.75)
quantile(fr$v16, probs = 0.90)
max(fr$v16)
IQR(fr$v16)
sd(fr$v16)
sd(fr$v16)/mean(fr$v16)


# Q5 ----
# summary() function can be applied to a data.frame as a whole 
# it will summarize all variables at once 
# apply summary() function directly to "fr" data.frame
summary(fr)

# Q6 ----
# we can be interested in comparing the estimated salary and the salary that each occupation should earn
# Compare the mean salary for a doctor (v11 vs v16) and a minister (v15 vs v20)
# and make a short comment
mean(fr$v11)
mean(fr$v16)
##
mean(fr$v15)
mean(fr$v20)


# Q7 ----
# Calculate and compare the standard deviations and coefficients of variation for : 
# Estimated salary of a doctor (v11) and the salary a doctor should earn (v16)
# Estimated salary of a minister (v15) and the salary a minister should earn (v20)
# Make a comment of the way how the standard deviation changed between the estimated salary
# and the salary they should earn
# Comment how this change in SD and coef. of variation differ for a doctor and for a minister

## Estimated Doctor SD
sd(fr$v11)
## Estimated Doctor CV
sd(fr$v11) / mean(fr$v11)
## Doctor Should Earn SD
sd(fr$v16)
## Doctor Should Earn CV
sd(fr$v16) / mean(fr$v16)

## Estimated Minister SD
sd(fr$v15)
## Estimated Minister CV
sd(fr$v15) / mean(fr$v15)
## Minister Should Earn SD
sd(fr$v20)
## Minister Should Earn CV
sd(fr$v20) / mean(fr$v20)

# Q8 ----
# We can also measure more directly, within each individual, the change in 
# the estimated salary and the ideal salary of an occupation
# create 3 following variables within the data frame: 
# dif_doctor : ideal - estimated salary 
# dif_worker
# dif_minister 

fr$dif_doctor <- fr$v16 - fr$v11
fr$dif_worker <- fr$v19 - fr$v14
fr$dif_minister <- fr$v20 - fr$v15
View(fr)
head(fr[, c("dif_doctor","dif_worker", "dif_minister")])


# Q9 ----
# Analyse the three variables created above and make a short comment
summary(fr)


