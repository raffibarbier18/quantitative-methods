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
fra <- pisa[pisa$CNT =="FRA",]

#extract 2 or more countries (multiply the number of conditions as you wish)
# Example France and Spain
subset <- pisa[pisa$CNT=="FRA"|pisa$CNT =="FIN",]

#save the file as "extracted.rds" in RDS format (native format of R, which is much faster)
saveRDS(subset, "extracted_PISA_2022.rds")

subset_fra <- subset[subset$CNT == "FRA",]
subset_fin <- subset[subset$CNT == "FIN",]

summary(subset_fra$CREATOOS)
summary(subset_fin$CREATOOS)
summary(subset_fra$CREATAS)
summary(subset_fin$CREATAS)

# 1. Quick descriptive table
summary(fra0$CREATAS)

# 2. Make bins for CREATAS (adjust breaks if you like)
creatas_bins <- cut(
  fra0$CREATAS,
  breaks = c(-Inf, -1.5, -1, -0.5, 0, 0.5, 1, 1.5, Inf),
  right  = TRUE
)

# 3. Frequency table
creatas_table <- table(creatas_bins)
barplot(creatas_table)

# 4. Relative frequencies (percentages)
round(prop.table(creatas_table) * 100, 1)



fra0 <- subset_fra[!is.na(subset_fra$ESCS) &
                    !is.na(subset_fra$PV1READ) &
                    !is.na(subset_fra$CREATOOS) &
                    !is.na(subset_fra$CREATAS), ]

fin0 <- subset_fin[!is.na(subset_fin$ESCS) &
              !is.na(subset_fin$PV1READ) &
              !is.na(subset_fin$CREATOOS) &
              !is.na(subset_fin$CREATAS), ]


reg_fra_oos <- lm(fra0$PV1READ ~ fra0$CREATOOS + fra0$ESCS)
reg_fra_as <- lm(fra0$PV1READ ~ fra0$CREATAS + fra0$ESCS)
reg_fra_both <- lm(fra0$PV1READ ~ fra0$CREATAS + fra0$CREATOOS + fra0$ESCS)
reg_fin_oos <- lm(fin0$PV1READ ~ fin0$CREATOOS + fin0$ESCS)
reg_fin_as <- lm(fin0$PV1READ ~ fin0$CREATAS + fin0$ESCS)
reg_fin_both <- lm(fin0$PV1READ ~ fin0$CREATAS + fin0$CREATOOS + fin0$ESCS)
reg_fra_interaction <- lm(PV1READ ~ CREATAS * ESCS + CREATOOS * ESCS, data = fra0)
msummary(reg_fra_interaction, stars=T)

table(fra0$ESCS <= -0.5, useNA = "ifany")
summary(fra0$ESCS)


msummary(lm(ESCS ~ CREATAS, data = fra_small_escs), stars = T)
plot(fra_subset_creatas$CREATAS,fra_subset_creatas$PV1READ,cex = 0.2)
summary(pisa$RESILIENCE)
abline(lm(fra_subset_creatas$PV1READ ~ fra_subset_creatas$CREATAS),col="red")

plot(fra0$ESCS, fra0$CREATAS)
abline(lm(fra0$ESCS ~ fra0$CREATAS), col = "red")

fra_subset_creatas <- fra0[fra0$CREATAS >=0 & fra0$CREATAS<2, ]
msummary(lm(fra_subset_creatas$PV1READ ~ fra_subset_creatas$CREATAS + fra_subset_creatas$ESCS), stars=T)

summary(fra0$ESCS)
rich_subset_fra <- fra0[fra0$ESCS > 1,]
reg_fra_rich <- lm(PV1READ ~ CREATAS * ESCS + CREATOOS * ESCS, data = rich_subset_fra)

install.packages("modelsummary")
library(modelsummary)
msummary(list(reg_fra_oos, reg_fra_as, reg_fra_both, reg_fin_oos, reg_fin_as, reg_fin_both), stars=T)

# Step 5 : Reuse of the extracted dataset
#For your report, read only the extracted subset using the script below
#remove all objects ("pisa" object too heavy)
rm(list=ls())
#remove all temporary files of R
gc()
#read the extracted file
data<-readRDS("extracted_PISA_2022.rds")

