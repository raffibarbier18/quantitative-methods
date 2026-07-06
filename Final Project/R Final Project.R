# Step 1: Read the library called "haven"
library(haven)

# Step 2: Read the file as "pisa" dataframe in R Studio
pisa<-read_sav("CY08MSP_STU_QQQ.SAV")

# Step 3: Create a subset called "subset" with France and Finland only
subset <- pisa[pisa$CNT=="FRA"|pisa$CNT =="FIN",]
subset_fra <- subset[subset$CNT == "FRA",]
subset_fin <- subset[subset$CNT == "FIN",]

# Step 4: Analyze the variables
# Check the variables CREATOOS and CREATAS
summary(subset_fra$CREATOOS)
summary(subset_fra$CREATAS)
summary(subset_fin$CREATOOS)
summary(subset_fin$CREATAS)

# Check the variable ESCS
summary(subset_fra$ESCS)
summary(subset_fin$ESCS) # Finland has a higher average ESCS score than France (+ ~0.25)

# Check the variable PV1READ
summary(subset_fra$PV1READ) 
summary(subset_fin$PV1READ) # Finland has higher average PV1READ scores than France (+10.2)

# Remove NA's
fra0 <- subset_fra[!is.na(subset_fra$ESCS) &
                     !is.na(subset_fra$PV1READ) &
                     !is.na(subset_fra$CREATOOS) &
                     !is.na(subset_fra$CREATAS), ] # 3966 obs. versus 6770 obs.

fin0 <- subset_fin[!is.na(subset_fin$ESCS) &
                     !is.na(subset_fin$PV1READ) &
                     !is.na(subset_fin$CREATOOS) &
                     !is.na(subset_fin$CREATAS), ] # 6667 obs. versus 10239 obs.

# histogram of reading scores for both countries
hist(fra0$PV1READ, main = "Distribution of Reading Scores in France")
hist(fin0$PV1READ, main = "Distribution of Reading Scores in Finland")

# histogram of ESCS for both countries
hist(fra0$ESCS, main = "Distribution of ESCS in France")
hist(fin0$ESCS, , main = "Distribution of ESCS in Finland")

# analyze the main independent variables
summary(fra0$CREATOOS)
summary(fra0$CREATAS) 
summary(fin0$CREATOOS)
summary(fin0$CREATAS) 
# overall, Finland has barely more (+ ~.05) creative activities  outside of school than France
# overall, Finland has more (+ ~.36) creative activities at school than France

# Step 5: Correlation between creative activities and reading scores

cor(fra0$PV1READ, fra0$CREATAS) # -0.238596; creative activities at
# school negatively related to reading scores in France (negative correlation)

cor(fra0$PV1READ, fra0$CREATOOS) # -0.2058506; creative activities outside of
# school negatively related to reading scores in France (negative correlation)

cor(fin0$PV1READ, fin0$CREATAS) # --0.2242878; creative activities at
# school negatively related to reading scores in France (negative correlation)

cor(fin0$PV1READ, fin0$CREATOOS) # -0.2966702; creative activities outside of
# school negatively related to reading scores in France (negative correlation)

# shocking result! We thought creative activities at/outside of school would help students!

# Scatterplots with lines of best fit:
plot(fra0$CREATAS,fra0$PV1READ,cex = 0.2, main = "Scatterplot: CREATAS and Reading Scores in France")
abline(lm(fra0$PV1READ ~ fra0$CREATAS),col="red") # Impact at school in France

plot(fra0$CREATOOS,fra0$PV1READ,cex = 0.2, main = "Scatterplot: CREATOOS and Reading Scores in France")
abline(lm(fra0$PV1READ ~ fra0$CREATOOS),col="red") # Impact outside of school in France

plot(fin0$CREATAS,fin0$PV1READ,cex = 0.2, main = "Scatterplot: CREATAS and Reading Scores in Finland")
abline(lm(fin0$PV1READ ~ fin0$CREATAS),col="red") # Impact at school in Finland

plot(fin0$CREATOOS,fin0$PV1READ,cex = 0.2, main = "Scatterplot: CREATOOS and Reading Scores in Finland")
abline(lm(fin0$PV1READ ~ fin0$CREATOOS),col="red") # Impact outside of school in Finland

# Step 6: Simple regression analyses of each variable in each country
reg_fra_as <- lm(fra0$PV1READ ~ fra0$CREATAS)
summary(reg_fra_as) # Increase by 1 in CREATAS scores in France significantly (p < 2.2e-16)
                    #  decreases reading scores (estimate = -26.899)

reg_fra_oos <- lm(fra0$PV1READ ~ fra0$CREATOOS)
summary(reg_fra_oos) # Increase by 1 in CREATOOS scores in France significantly (p < 2.2e-16)
                    #  decreases reading scores (estimate = -23.593)

reg_fin_as <- lm(fin0$PV1READ ~ fin0$CREATAS)
summary(reg_fin_as) # Increase by 1 in CREATAS scores in Finalnd significantly (p < 2.2e-16)
                    #  decreases reading scores (estimate =  -22.964)

reg_fin_oos <- lm(fin0$PV1READ ~ fin0$CREATOOS)
summary(reg_fin_oos) # Increase by 1 in CREATOOS scores in Finland significantly (p < 2.2e-16)
                     #  decreases reading scores (estimate = -30,179)

# Creative activities at and outside of school in France and Finland have significantly negative
# relationships with reading scores.

# Step 7: Relationship between Creative Activities and ESCS

# Our hypothesis was that creative activities would have a positive impact on reading scores in France
# and in Finland. In France, creative activities at school (CREATAS) would have a greater impact and in
# Finland, creative activities outside of school (CREATOOS) would have a greater impact. Instead, we found
# NEGATIVE relationships. We might have suspected given our hypothesis that ESCS would be positively correlated
# With creative activities in/out of school.

cor(fra0$CREATAS, fra0$ESCS) # -0.103
cor(fra0$CREATOOS, fra0$ESCS) # -0.0881
cor(fin0$CREATAS, fin0$ESCS) # -0.0251
cor(fin0$CREATOOS, fin0$ESCS) # -0.0312

# In reality, there is a small negative correlation between creative activities and ESCS score.

# Test the relationship between ESCS and Reading Scores
summary(lm(fra0$PV1READ ~ fra0$ESCS)) # Positive impact of 47.014 points for every ESCS score increase in France
                                      # with p-value < 2.2e-16 (R^2 = 0.1847)
summary(lm(fin0$PV1READ ~ fin0$ESCS)) # Positive impact of 41.859 points for every ESCS score increase in Finland
                                      # with p-value < 2.2e-16 (R^2 = 0.1134)


# Therefore, 
# (1) A student that participates in more creative activities at/outside of school in France and Finland
# tends to have lower reading scores
# (2) A student that participates in more creative activities at/outside of school in France and Finland
# tends to be of a slightly lower social background
# (3) A student of a higher social background tends to have better reading scores.

# Step 7: Controls

# First, we want to see the relationship between CREATAS and CREATOOS
cor(fra0$CREATAS, fra0$CREATOOS) # 0.70. In France, students that participate in creative activities at school
# tend to participate more in creative activities outside of school.

cor(fin0$CREATAS, fin0$CREATOOS) # 0.6962. In Finland, students that participate in creative activities at school
# tend to participate more in creative activities outside of school.

# Therefore, we need to control for CREATAS when doing CREATOOS tests, and vice versa.
# We also want to control for social background.

# First, we control for social background...

# In France
reg_fra_oos <- lm(fra0$PV1READ ~ fra0$CREATOOS)
reg_fra_oos_2 <- lm(fra0$PV1READ ~ fra0$CREATOOS + fra0$ESCS)
reg_fra_as <- lm(fra0$PV1READ ~ fra0$CREATAS)
reg_fra_as_2 <- lm(fra0$PV1READ ~ fra0$CREATAS + fra0$ESCS)
msummary(list(reg_fra_oos, reg_fra_oos_2, reg_fra_as, reg_fra_as_2), stars = T,
         title = "<center><b>Regression of CREATAS & CREATOOS on PV1READ with ESCS controls in France</b></center>")

# In Finland
reg_fin_oos <- lm(fin0$PV1READ ~ fin0$CREATOOS)
reg_fin_oos_2 <- lm(fin0$PV1READ ~ fin0$CREATOOS + fin0$ESCS)
reg_fin_as <- lm(fin0$PV1READ ~ fin0$CREATAS)
reg_fin_as_2 <- lm(fin0$PV1READ ~ fin0$CREATAS + fin0$ESCS)
msummary(list(reg_fin_oos, reg_fin_oos_2, reg_fin_as, reg_fin_as_2), stars = T,
         title = "<center><b>Regression of CREATAS & CREATOOS on PV1READ with ESCS controls in Finland</b></center>")

# Then, we control for interaction between CREATAS and CREATOOS
reg_fra_both <- lm(fra0$PV1READ ~ fra0$CREATAS + fra0$CREATOOS + fra0$ESCS)
reg_fin_both <- lm(fin0$PV1READ ~ fin0$CREATAS + fin0$CREATOOS + fin0$ESCS)
msummary(list(reg_fra_as_2, reg_fra_oos_2, reg_fin_as_2, reg_fin_oos_2, reg_fra_both, reg_fin_both), stars=T,
         title = "<center><b>Regression of Creative Activities on Reading Scores, France & Finland</b></center>")

table(is.na(subset_fra$CREATAS))
fra_na <- subset_fra[is.na(subset_fra$CREATAS) | is.na(subset_fra$CREATOOS),]
summary(fra_na$ESCS)
summary(fra0$ESCS) # Students with missing values on CREATAS and CREATOOS tend to come from lower social backgrounds than those
# who answered. This may bias the data: The negative relationship between creative activities and reading scores only hold for a
# NON-RANDOM sample of students with higher social background. Therefore our findings are conditional.

