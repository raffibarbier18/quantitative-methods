#  R script to read and export a selection of countries from PISA 2022 (SAV file) ----
# Created by Yuma ANDO, last update 08/11/2025

# Before running this file, make sure that : 
# 1) You have downloaded PISA 2022 Student Questionnaire Data File in SAV format
# 2) You have decompressed/unzipped the downloaded file
# 3) You have set up as the working directly the unzipped folder where you find the following datafile.
# "CY08MSP_STU_QQQ.SAV"
#(In most cases, you will have the first folder "STU_QQQ_SPSS", and you will find this "CY08MSP_STU_QQQ.SAV" file)


# If you have checked all the points mentioned above, 

# Step 1 : read the library call "haven"
# A library used to read the SPSS's SAV file
install.packages("haven")
library(haven)
#In theory, you should have downloaded this package in class, but if not,
# you can run "install.packages("haven")" beforehand

# Step 2 : read the downloaded file as "pisa" data.frame in R studio
#read sav file: this can take a few minutes because the file is extremely large
pisa<-read_sav("CY08MSP_STU_QQQ.SAV")

# Step 3 : Find how the country/countries of your interest is/are called
#list of countries 
table(pisa$CNT)

# Step 4 : this step depends on the number of countries you would like to study (1 or more)
#extract 1 specific country
#Example: France
subset <- pisa[pisa$CNT =="FRA",]

#extract 2 or more countries (multiply the number of conditions as you wish)
# Example France and Spain
subset <- pisa[pisa$CNT=="FRA"|pisa$CNT =="ESP",]

#save the file as "extracted.rds" in RDS format (native format of R, which is much faster)
saveRDS(subset, "extracted_PISA_2022.rds")


# Step 5 : Reuse of the extracted dataset
#For your report, read only the extracted subset using the script below
#remove all objects ("pisa" object too heavy)
rm(list=ls())
#remove all temporary files of R
gc()
#read the extracted file
data<-readRDS("extracted_PISA_2022.rds")

