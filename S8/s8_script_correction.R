# Session 8  : Bivariate statistics : qualitative and quantitative variables

# Working Directory ----
#set up working directory : use the folder as working directory
#how to find the path ? 
# session > Set Working Directory > Choose Directory
# Use of RDS file ----
# The datafile can be distributed in different formats : csv, sav (SPSS), dta (Stata), etc.
# The last  two formats are specific to other statistical software.
# R also has its own data storage format, called RDS.
# if you find a datafile in RDS, the data can be loaded with "readRDS()" function

# Download " ESS10_fr_extract.rds" from the google drive
# and load the dataset as "fr" 
fr <- readRDS("ESS10_fr_extract.rds")


# the use of RDS is more "stable" than "sav" in order to transfer data between two R environments

# Bivariate analysis : 1 categorical and 1 quantitative variable ----
# When you have one categorical variable and one quantitative variable, 
# you can check if the distribution of the quantitative variable is different by different groups
# defined by the categorical variable
# example : salary (quantitative) and gender (categorical)
# Is there any difference of salary distribution by gender ? 
# ==> the distribution can be summarized by mean, median, quartiles, etc...

## netustm : Internet use, how much time on typical day, in minutes

#netustm by gender (gndr) : 
# for male 'gndr ==1'
mean(fr$netustm[fr$gndr=='1'])
# for female 'gndr ==2'
mean(fr$netustm[fr$gndr=='2'])

#any comment on the result?

#Value	Category
#6666	Not applicable*
#7777	Refusal*
#8888	Don't know*
#9999	No answer*

#filter invalid answers ----
# When you have those invalid answers you would like to exclude, 
# there are 3 major approaches 

# 1) When you calculate, you explicitly filter the value
# when you canculate the average, you add an extra condition that
# the value of netustm should be smaller than 6666
# for male 'gndr ==1'
mean(fr$netustm[fr$gndr=='1' & fr$netustm<6666 ])
# for female 'gndr ==2'
mean(fr$netustm[fr$gndr=='2'& fr$netustm<6666])

# 2) you create a new variable by replacing those invalid answers by "missing value" = NA
# NA is a special object in R ; this will be explained more in details in S9
# we create a new variable "netustm_clean" 
# copy the original variable and create a new "netustm_clean"
fr$netustm_clean <- fr$netustm
# for those who has a value greater than 6665, the value will be replaced by NA
fr$netustm_clean[fr$netustm>6665] <- NA

# calculate the average : a special argument "na.rm=T" (remove NA) should be used
# without the argument, mean() function doesn't want to calculate the average (it doesn't know how to deal with the missing values)
mean(fr$netustm_clean[fr$gndr=='1'])
# "na.rm = T" 
mean(fr$netustm_clean[fr$gndr=='1'], na.rm=T)
mean(fr$netustm_clean[fr$gndr=='2'], na.rm=T)


# 3) You actually remove individuals with invalid answers from the dataset 
# ==> you decide to work on a subset of individuals
# you create a new data.frame object "fr_clean" by only keeping individuals (rows)
# with valid answers
fr_clean <- fr[fr$netustm < 6666,]

#the number of individuals in the data.frame ? 
nrow(fr)
nrow(fr_clean)

#then calculate the mean
mean(fr_clean$netustm[fr_clean$gndr=='1'])
mean(fr_clean$netustm[fr_clean$gndr=='2'])


# The difference : 
# Methods 1 and 2 :  the original data is not lost, (but the NAs should be handled with care)
# Method 3 :  mathematical operations can be directly applied, but some individuals are excluded (even if they have other valid responses on other questions)

# aggregate function ----
#aggregate function : 
# aggregate function is a "generalization" of what we did above : calculate the average by group
# in stead of having 2 independnet commands, we can ask R to calculate the average by group
#aggregate(QUANTITATIVE ~ CATEGORICAL, FUN = "FUNCTION_NAME")
# "FUNCTION_NAME" indicates the function to be used : "mean", "max","median","sd", ...
aggregate(fr$netustm_clean ~ fr$gndr, FUN = mean)


# Exercises ----
#the code below creates a categorical variable for ages
# please run all the codes below and follow the logic
summary(fr$agea)
fr$agegr[fr$agea<35]<-1
fr$agegr[fr$agea>34 & fr$agea<50]<-2
fr$agegr[fr$agea>49 & fr$agea<64]<-3
fr$agegr[fr$agea>63 & fr$agea<999]<-4

#check the frequency
table(fr$agegr)
#new function : add.margins()
#addmargins() calculates the "margin" = total for a table
addmargins(table(fr$agegr))
#1974 v.s 1977 ?
# there may be some missing values 
# N.B. "NA" missing values are not displayed by default in "table()" function.
# we need to add "useNA = "ifany" to display NA "ifany"
table(fr$agegr,useNA="ifany")
# where do those NAs come from ?
# check the original variable "agea" value when "agegr" is missing
# In order to check if a value is NA or not, we cannot use "XX == NA" 
# we should rather use a function "is.na(XXX)"
# example : check "agegr" is NA
is.na(fr$agegr)
table(is.na(fr$agegr))
# and use this as a condition to find the original agea
fr$agea[is.na(fr$agegr)]
# ==> NA of agegr comes from 999
#then I create a factor to show the labels
fr$agegr_f<-factor(fr$agegr,labels=c("<35","35-49", "50-63",">64"))
table(fr$agegr_f)

## Q1. calculate the average netustm by age group ----
# you can use "netustm_clean" that we created above
aggregate(fr$netustm_clean ~ fr$agegr_f,FUN=mean)

## Q2. calculate the median netustm by age group ----
aggregate(fr$netustm_clean ~ fr$agegr_f,FUN=median)

## Q3. calculate the standard deviation of netustm by age group ----
aggregate(fr$netustm_clean ~ fr$agegr_f,FUN=sd)

## Q4. store the output of Q3 as a new object named "mean_netustm_age" ----
mean_netustm_age<-aggregate(fr$netustm_clean ~ fr$agegr_f,FUN=mean)

## Q5. check the type of object of "mean_netustm_age" with using "class" function ----
class(mean_netustm_age)

## Q6. calculate using the object created Q4, calculate the average netustm in hour by age group ----
mean_netustm_age$netustm_hour<-mean_netustm_age$`fr$netustm_clean`/60
mean_netustm_age

## Q7. Make a short comment on the result of Q6 ----

# Question with nwspol ----
# in the data, we also have the variable "nwspol" :
#News about politics and current affairs, watching, reading or listening, in minutes
#Value	Category
#7777	Refusal*
#8888	Don't know*
#9999	No answer*

## Q8. Compare the variation of nwspol by gender ----
#create a clean variable "nwspol_clean"
fr$nwspol_clean<-fr$nwspol
fr$nwspol_clean[fr$nwspol>7776]<-NA

aggregate(fr$nwspol_clean ~ fr$gndr, FUN =mean)
aggregate(fr$nwspol_clean ~ fr$gndr, FUN =median)
aggregate(fr$nwspol_clean ~ fr$gndr, FUN =sd)

## Q9. Compare the variation of nwspol by age group ----
aggregate(fr$nwspol_clean ~ fr$agegr_f, FUN =mean)
aggregate(fr$nwspol_clean ~ fr$agegr_f, FUN =median)
aggregate(fr$nwspol_clean ~ fr$agegr_f, FUN =sd)


## Q10. after the tilde "~", two variables can be added : ----
#test the following code, and interpret the result : aggregate(fr$nwspol_clean ~  fr$gndr + fr$agegr_f, FUN =mean)
aggregate(fr$nwspol_clean ~  fr$gndr + fr$agegr_f, FUN =mean)

#

# Graphical representation----
#boxplot by group
#boxplot(QUANTITATIVE ~ CATEGORICAL)
boxplot(fr$netustm_clean ~ fr$agegr_f)

# Question plot ----
## Q11. make a boxplot showing the variation of netustm by gender ----
boxplot(fr$netustm_clean ~ fr$gndr)

## Q12.make a boxplot showing the variable of nwspol by age group ----
## code below for "nwspol_clean" if not created before
fr$nwspol_clean<-fr$nwspol
fr$nwspol_clean[fr$nwspol>7776]<-NA

boxplot(fr$nwspol_clean ~ fr$agegr_f)
boxplot(fr$nwspol_clean ~ fr$agegr_f, ylim=c(0,400))


# Statistical test ----
#comparing the group means
#Reminder : the difference in netustm by gender
aggregate(fr$netustm_clean ~ fr$gndr, FUN = mean)
#Is the difference 213.3774-205.7831 big enough to consider that there is a significant difference ?
# we use Student's t test :t.test()
?t.test
# ==> we compare two vectors by t.test(x, y)
# the first vector is the netustm_clean for men 
# the second vector is the netustm_clean for women
# we use a student's t test, there are some options for the variance of the two groups.
# The most common case is that we have no information on the variance of the two groups 
# we consider that the two groups are independents, and they have different variances.
# In this case, the test is specifically called welch two sample t-test.
men_netustm <-fr$netustm_clean[fr$gndr=="1"]
women_netustm <-fr$netustm_clean[fr$gndr=="2"]
t.test(men_netustm, women_netustm)
#or the script above can be done in a single line
t.test(fr$netustm_clean[fr$gndr =="1"],fr$netustm_clean[fr$gndr =="2"])

#how to interpret the output ?
# The test is undertaken under H0 (Null hypothesis): there is no difference 
# data: men_netustm and women_netustm ==> the data used 
# t = -0.8311 ==> t-scores (not to be interpreted)
# df : degree of freedom (not to be interpreted)
# p-value : the probability of obtaining the result actually observed, under the assumption that the null hypothesis is correct.
# p-value should be smaller than the selected threshold (0.1,0.5,0.01) to reject H0 and therefore confirm a significant difference
# 95 percent confidence interval : the range in which we are 95% confident that the true difference is included
# ==> 95 percent confidence interval: -25.51716  10.32873
# This means that the estimation of the difference in means (men - women) can vary from -25 to 10
# Since the difference can be positive (men's average is higher) or negative(women's average is higher),
# we cannot conclude a statistically significant difference in their means
# The confidence interval is therefore closely related to the p-value and determined by the level of confidence (95% here)
# sample estimates : the actual observed means
# ==> according to the output, the difference is 213.3774 - 205.7831 = 7.5943
# this difference (7.5943) can actually be -25 or 10.



# Question t-test ----

## Q13. compare the means of nwspol by gndr and interpret the result ----
t.test(fr$nwspol_clean[fr$gndr=="1"],fr$nwspol_clean[fr$gndr=="2"])

## Q14. Compare the means of netustm between the lowest  (age_group_f=="<35") and the highest categories of age groups  (age_group_f==">64") ----
t.test(fr$netustm_clean[fr$agegr_f=="<35"],fr$netustm_clean[fr$agegr_f==">64"])

## Q15. Compare the means of netustm between the lowest  (age_group_f=="35-49") and the highest categories of age groups  (age_group_f=="50-63") ----
t.test(fr$netustm_clean[fr$agegr_f=="35-49"],fr$netustm_clean[fr$agegr_f=="50-63"])

# Question  (extra : not included as homework) ----
# in the data, we have "polintr" =How interested in politics
#Value	Category
#1	Very interested
#2	Quite interested
#3	Hardly interested
#4	Not at all interested
#7	Refusal*
#8	Don't know*
#9	No answer*

## Q16 Analyse the variation of "nwspol" according to the level of interest in politics ----
# and check the variation is statistically significant
#use data "fr"
# aggregate to see the variation
#the code below craete a cleaned variable of "nwspol" 
fr$nwspol_clean<-fr$nwspol
fr$nwspol_clean[fr$nwspol>7776]<-NA

aggregate(fr$nwspol_clean ~ fr$polintr, FUN =mean)

## Q17. we find a very specific value for "polintr =7" : check the frequency of this category ----
table(fr$polintr)
#we see that there are only 2 individuals with polintr ==7 ; we can ignore/do not interpret further

## Q18 Test if the different between "Very interested" and "Quite interested" in terms of nwspol is statistically significant ----
t.test(fr$nwspol_clean[fr$polintr==1], fr$nwspol_clean[fr$polintr==2])
# no difference between "Very interested" and "Quite interested" in terms of nwspol

## Q19 Test if the different between "Very interested" and "Hardly interested" in terms of nwspol is statistically significant ----
t.test(fr$nwspol_clean[fr$polintr==1], fr$nwspol_clean[fr$polintr==3])

# ==> This is an example where  "Likert Scale" (scale of opinions, here noting the interest on a scale of 1-4) is not really a continuous variable
# we see that the difference between "very interested" and "quite interested", and the difference between "quite interested" and "Hardly interested" are not equivalent.


