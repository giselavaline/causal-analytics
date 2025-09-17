# load library
library(tidyverse)
library(lubridate)
library(effectsize)
library(dplyr)
library(ggplot2)
library(lmtest)
library(boot)
library(magrittr)
library(MASS)
library(PSweight)


# increase print out
options(max.print=1000000)
# avoid scientific notation
options(scipen=99)

#########################################################################################
###################################### README ###########################################
#########################################################################################
# There are 3 parts in this code:
# 1.Part 1: Data Exploration and Cleaning
# 2.Part 2: DAG Checking
# 3.Part 3: Analysis
# Part 1 (data cleaning) must be proceed before going to the other parts
#########################################################################################
#########################################################################################



#########################################################################################
######################### PART 1: DATA EXPLORATION AND CLEANING #########################
#########################################################################################

# Load Data
df <- read.csv("wms_class5.csv")

# Part A: Check NA
colSums(is.na(df)) # firmage (1390) and multinational (8)

# Sanity check regarding the missing values in firmage
df %>%
  filter(is.na(firmage)) %>%
  dplyr::select(age_old, age_young, age_unknown, age_mid) %>%
  colSums()

# Check firmage distribution by industry and country
boxplot(df$firmage ~ df$industry) # exist outliers
boxplot(df$firmage ~ df$country) # exist outliers
boxplot(df$firmage ~ df$industry + df$country) # exist outliers

# NA Imputation using median to cater outliers
df <- df %>%
  group_by(industry, country) %>%
  mutate(firmage = ifelse(is.na(firmage), median(firmage, na.rm = TRUE), firmage)) %>%
  ungroup()

# Second NA check after impitation
colSums(is.na(df)) # 14 NAs for firmage

# Check which combination has fully NA firmage
df[is.na(df$firmage),] %>% dplyr::select(industry, country, firmage)
## country ='China', industry in ("furniture", "petrol", "lumber") --> n = 10
## country = 'United States', industry in ("petrol")  --> n = 1
## country = 'Singapore', industry in c("textile", "apparel") --> n = 3

df %>% filter(country == 'China', industry %in% c("furniture", "petrol", "lumber"))
df %>% filter(country == 'United States', industry %in% c("petrol"))
df %>% filter(country == 'Singapore', industry %in% c("textile", "apparel"))

# Drop the remaining NAs due to small number of observations
df <- df[!is.na(df$firmage) & !is.na(df$multinational), ]
colSums(is.na(df))

# Part B: Check Data Anomaly

# Competition variables 
table(df$compet_weak) # only FALSE
table(df$compet_moder) # only FALSE
table(df$compet_strong) # contains FALSE and TRUE, will use this and drop the other 2 variables 

# Multinational variable
table(df$multinational) # exists 1 obeservation with -99 value
df$multinational[df$multinational == -99] <- 0 # change -99 to 0 (the majority class)

# Degree_nm variable
range(df$degree_nm) # range looks normal (0-1)

# Employees variable
range(df$employees) # range looks normal, no negative or zero value

# Foundfam_owned
prop.table(table(df$foundfam_owned)) # balance looks ok 55.6% vs 44.4%

# Management
range(df$management) # range looks normal, within scale 1 - 5


#########################################################################################
################################### PART 2: DAG CHECK ###################################
#########################################################################################



# check 1: does firmage affect employee?

hist(df$firmage)
hist(log(df$firmage+1))

check_1 <- lm(employees ~ log(df$firmage+1), data = df)
summary(check_1) # significant p value across countries and industries


# check 2: do industry and country affect foundfam?
## is there any direct path from country/industry to foundfam?
## Reference: tutorial week 3 Part D Question (a)
check_2a <- glm(foundfam_owned ~ log(firmage + 1) + country + industry, data = df, family = binomial)
summary(check_2a) # yes, significant p value across countries and industries


# check 3 : is firmage affecting foundfam_owned?
check_3a <- glm(foundfam_owned ~ log(firmage + 1) + country + industry, data = df, family = binomial)
summary(check_3a) ## conditioned on country and industry, firmage is significant to foundfam

# check 4 : Check if country and industry are confounder for firmage to employees
check_4a <- lm(employees ~ log(firmage + 1) + country + industry, data = df)
summary(check_4a) # country are significant, only 4 industries are significant, coef firmage = 78.197

check_4b <- lm(employees ~ log(firmage + 1) , data = df)
summary(check_4b) 
# coefficient of firmage change, indicating OVB from country and industry
# coef firmage = 51.67

check_4c <- lm(employees ~ log(firmage + 1) + country, data = df)
summary(check_4c) 
# coef firmage = 79.092, there's still a bit effect but most OVB from country

# check outcome variable dist
hist(df$management) # this is more normal than the log transformed
hist(log(df$management))


# check 5: test potential confounder to mgmt

lm1 <- lm(management ~ foundfam_owned, data = df)
summary(lm1) # foundfam significant, coef : -0.381092

lm2 <- lm(management ~ foundfam_owned + industry, data = df)
summary(lm2) # industry significant, foundfam significant, coef : -0.32992

lm3 <- lm(management ~ foundfam_owned + industry + country, data = df)
summary(lm3) # industry and country significant, foundfam significant, coef : -0.270353

lm4 <- lm(management ~ foundfam_owned + industry + country + log(firmage+1), data = df)
summary(lm4) # industry, country, significant, firmage not significant, foundfam significant, coef : -0.271281



# check 6: Test whether degree_nm mediator of foundfam_owned → management
## DEGREE NM
lm8 <- lm(degree_nm ~ foundfam_owned , data = df, family = binomial)
summary(lm8) # foundfam_owned significant, coef : -0.032679

lm9 <- lm(management ~ foundfam_owned + country + industry + log(firmage+1), data = df)
summary(lm9) # foundfam_owned coef : -0.271281

lm10 <- lm(management ~ foundfam_owned + log(firmage+1) + country + industry + degree_nm, data = df)
summary(lm10) # degree_nm significant, coef: 0.6122804
# foundfam_owned significant, coef: -0.2544672 --> slightly changed



#########################################################################################
################################### PART 3: ANALYSIS ####################################
#########################################################################################

# Part A: check balance of covariates

# transforming outcome variable?
hist(df$management,
     main = "Distribution of Management Score",
     xlab = "Management",
     ylab = "Frequency",
     col = "lightblue",         
     border = "white") # this looks more normal than the log transformed

hist(log(df$management),
     main = "Distribution of Log Management Score",
     xlab = "log(Management)",
     ylab = "Frequency",
     col = "lightblue",         
     border = "white")

# Balance check for our treatment variable 'foundfam_owned'
table(df$foundfam_owned)

df  %>% group_by(foundfam_owned) %>%
  summarise(cnt = n()) %>%
  mutate(prop = round(cnt / sum(cnt), 3))   # balanced enough - 55.6% vs 44.4%

# Let's check the confounders balance

# Balance by country
country_balance <- df  %>% group_by(foundfam_owned, country) %>%
  summarise(cnt = n()) %>%
  mutate(prop = round(cnt / sum(cnt), 3)) %>% 
  arrange(country, foundfam_owned)

print(country_balance, n = Inf) # strong differences


# Balance by industry
industry_balance <- df  %>% group_by(foundfam_owned, industry) %>%
  summarise(cnt = n()) %>%
  mutate(prop = round(cnt / sum(cnt), 3)) %>% 
  arrange(industry, foundfam_owned)

print(industry_balance, n = Inf) # strong differences

# Balance by firmage
# For continuous variables, we can compare the mean for each foundfam level
df %>% group_by(foundfam_owned) %>% summarize(firmage = mean(firmage)) # slight differences

# Check common support and balance (indirectly) for continuous variable - overlap of distributions
df %>%
  mutate(diff_group = ifelse(foundfam_owned == 1, "Foundfam", "Other")) %>%
  ggplot(aes(x = firmage,group = diff_group, colour = diff_group, fill = diff_group)) +
  geom_density(alpha = I(0.2)) +
  xlab("firm age") +
  scale_fill_viridis_d("Status:", end = 0.7) +
  scale_colour_viridis_d("Status:", end = 0.7) +
  theme(legend.position = "right") +
  ggtitle("Firmage Common Support/Overlap") # quite good overlap



# Formula with all covariates
# check firmage distribution before making logistic regression
hist(df$firmage,
     main = "Distribution of Firmage",
     xlab = "Firmage",
     ylab = "Frequency",
     col = "lightblue",         
     border = "white") # skewed

hist(log(df$firmage+1),
     main = "Distribution of Log Firmage",
     xlab = "log(Firmage+1)",
     ylab = "Frequency",
     col = "lightblue",        
     border = "white") #more normal

# Intial PS overlap check
# PS using logistic regression
base_model <- glm(foundfam_owned ~ factor(country) + factor(industry) + log(firmage+1), data = df, family = binomial(link = 'logit'))
summary(base_model) # All variables are significant


# Part 2 A: propensity score --  using logistic regression
## Due to the high dimensionality of industry and country, we are not doing stratification
## and directly using propensity score
set.seed(12345)

glm.ps <- glm(foundfam_owned ~ factor(country) + factor(industry) + log(firmage+1), data = df, family = binomial(link = 'logit'))

# Get predicted values
df %<>% mutate(ps = predict(glm.ps, type = 'response'))


# Intial checking of propensity score overlap and balance
ggplot(df, aes(x = ps, fill = factor(foundfam_owned))) +
  geom_density(alpha = 0.4) +
  labs(fill = "Treatment group",
       x = "Propensity Score",
       y = "Density") +
  ggtitle("Initial Inspection - Propensity Score Overlap") 
# the overlap looks ok (need a bit trim) for IPW method

# Let's trim the data by the most extreme 1%
df.trim <- df %>%
  filter(ps >= 0.01 & ps <= 0.99)

# Due to some technical issue, we need to transform to dataframe first for the next steps
df_sub <- as.data.frame(df)
df_sub_trim <- as.data.frame(df.trim)

# Define the basic PS equation
ps.formula_test <- foundfam_owned ~ factor(country) + factor(industry) + log(firmage+1)

########################################################
###### Check covariate's PS overlap for ATT IPWE #######
########################################################

## PS Histogram with untrimmed data and logistic regression - Treated
bal.att <- SumStat(ps.formula = ps.formula_test, data = df_sub, weight = c("treated"))
plot(bal.any, type = "hist")
title(main = paste("Propensity Score Histogram - Untrimmed Data"))

## Love plot with untrimmed data and logistic regression - Treated
# png("glm_untrimmed.png", width = 1600, height = 2600, res = 150)
plot(bal.att, type = "balance") # all good
title(main = "Love Plot - Untrimmed Data")
# dev.off()

## PS Histogram with trimmed data and logistic regression - Treated
bal.att <- SumStat(ps.formula =ps.formula_test, data = df_sub_trim, weight = c("treated"))
plot(bal.any, type = "hist")
title(main = paste("Propensity Score Histogram - Trimmed Data"))

## Love plot with trimmed data and logistic regression - Treated
# png("glm_trimmed.png", width = 1600, height = 2600, res = 150)
plot(bal.att, type = "balance", var.name.size = 0.5)
title(main = paste("Love Plot - Trimmed Data")
# dev.off()

########################################################
###### Check covariate's PS overlap for ATE IPWE #######
########################################################

# Our main analysis is ATT, but we check ATE also

## PS Histogram with untrimmed data and logistic regression - Treated
bal.att <- SumStat(ps.formula = ps.formula_test, data = df_sub, weight = c("IPW"))
plot(bal.any, type = "hist")
title(main = paste("Propensity Score Histogram - Untrimmed Data"))

## Love plot with untrimmed data and logistic regression - Treated
# png("glm_untrimmed.png", width = 1600, height = 2600, res = 150)
plot(bal.att, type = "balance") # all good
title(main = "Love Plot - Untrimmed Data")
# dev.off()

## PS Histogram with trimmed data and logistic regression - Treated
bal.att <- SumStat(ps.formula =ps.formula_test, data = df_sub_trim, weight = c("IPW"))
plot(bal.any, type = "hist")
title(main = paste("Propensity Score Histogram - Trimmed Data"))

## Love plot with trimmed data and logistic regression - Treated
# png("glm_trimmed.png", width = 1600, height = 2600, res = 150)
plot(bal.att, type = "balance", var.name.size = 0.5)
title(main = paste("Love Plot - Trimmed Data")
# dev.off()


########################################################
################### ATT Calculation ####################
########################################################

## ATT using Logistic Regression and untrimmed data
att.itpwe <-PSweight(ps.formula_test ,yname = 'management',data = df_sub, weight = 'treated')
summary(att.itpwe) # -0.29154, SE = 0.01354

## ATT using Logistic Regression and trimmed data
att.itpwe.trim  <-PSweight(ps.formula_test ,yname = 'management',data = df_sub_trim ,weight = 'treated')
summary(att.itpwe) # -0.29154, SE = 0.01354


########################################################
################### ATE Calculation ####################
########################################################

# Our main analysis is ATT, but we check ATE also

## ATE using Logistic Regression and untrimmed data
ate.itpwe <-PSweight(ps.formula_test ,yname = 'management',  data = df_sub,weight = 'IPW')
summary(ate.itpwe) # -0.268033, SE = 0.013908
# standardised metrics = -0.268033/0.013908 = -19.271858

## ATE using Logistic Regression and trimmed data
ate.itpwe.trim <-PSweight(ps.formula_test ,yname = 'management',  data = df_sub_trim ,weight = 'IPW')
summary(ate.itpwe) # -0.268033  # no difference

## ATE > ATT --> expected 
## Not much difference between using untrimmed vs trimmed data


##########################################
############ USING GBM METHOD ############
##########################################

# Part 3: generate propensity score --  using gbm

########################################################
###### Check covariate's PS overlap for ATT IPWE #######
########################################################

## PS Histogram with untrimmed data and GBM - Treated
bal.gbm.att <- SumStat(ps.formula =ps.formula_test, method ='gbm', data = df_sub, weight = c("treated"))
plot(bal.gbm.att, type = "hist") # all good
title(main = paste("Propensity Score Histogram - Untrimmed Data"))

## Love plot with untrimmed data and GBM - Treated
# png("gbm_untrimmed.png", width = 1600, height = 2600, res = 150)
plot(bal.gbm.att, type = "balance") # all good
# dev.off()

## PS Histogram with trimmed data and GBM - Treated
bal.gbm.att <- SumStat(ps.formula =ps.formula_test, method ='gbm', data = df_sub_trim, weight = c("treated"))
plot(bal.gbm.att, type = "hist") # all good
title(main = paste("Propensity Score Histogram - Trimmed Data"))

## Love plot with trimmed data and GBM - Treated
# png("gbm_trimmed.png", width = 1600, height = 2600, res = 150)
plot(bal.gbm.att, type = "balance")
# dev.off()


########################################################
################### ATT Calculation ####################
########################################################

## ATT using GBM and untrimmed data
att.itpwe.gbm <-PSweight(ps.formula_test ,yname = 'management', ps.method = "gbm", data = df_sub,weight = 'treated')
summary(att.itpwe.gbm) # -0.293683, SE = 0.013908 
# standardised metric: -0.293683/0.013908 = -21.1162

## ATT using GBM and trimmed data
att.itpwe.gbm <-PSweight(ps.formula_test ,yname = 'management', ps.method = "gbm", data = df_sub_trim,weight = 'treated')
summary(att.itpwe.gbm) # -0.293683, SE = 0.013908 
# standardised metric: -0.293683/0.013908 = -21.1162


##############################################################
############## Additional - ATT per Industry #################
##############################################################

# First we check PS overlap/balance for each industry

bal_by_industry <- list() # Store results

# Loop over each industry and plot balance checks
# Loop was run 3 times using 3 different methods = "glm", "gbm", "SuperLearner"
# Result was inspected manually

for (ind in unique(df$industry)) {
  df_sub_ind <- df[df$industry == ind, ]
  df_sub_ind <- as.data.frame(df_sub_ind)
  
  ps.formula <- foundfam_owned ~ factor(country) + log(firmage+1)
  bal_ind <- SumStat(ps.formula = ps.formula, method = 'SuperLearner',data = df_sub_ind, weight = c("treated"))
  
  # Skip if bal_ind is NULL
  if (is.null(bal_ind)) {
    cat("Skipping", ind, "— SumStat returned NULL\n")
    next
  }
  
  # Plot histogram
  plot(bal_ind, type = "hist")
  title(main = paste("Propensity Score Histogram -", ind))
  
  # Plot balance
  plot(bal_ind, type = "balance")
  title(main = paste("Covariate Balance -", ind))
}


## Some industries can't achieve good overlap despite trying different methods
## We will proceed our analysis by excluding these industries
# List of industries to exclude
excluded_industries <- c("tobacco", "petrol", "furniture", "leather",
                         "apparel", "misc_manuf", "transport", "lumber", "instrument")

# Filtered unique industries
included_industries <- setdiff(unique(df$industry), excluded_industries)

# Loop to calculate ATT per industry, exlcuding the identified unbalanced ones
# In this step the method used to generate the PS is logistic regression using untrimmed data
att_by_industry <- data.frame()
# Loop over each industry
for (ind in included_industries) {
  df_sub_ind <- df[df$industry == ind, ]
  df_sub_ind <- as.data.frame(df_sub_ind)
  
  # Run IPWE
  ps.formula <- foundfam_owned ~ factor(country) + log(firmage + 1)
  att_result <- PSweight(ps.formula, yname = 'management', data = df_sub_ind, weight = 'treated')
  att_summary <- summary(att_result)
  
  # Extract ATT and SE from estimates matrix
  est_matrix <- att_summary$estimates
  
  # Check if estimate exists and is valid
  if (!is.null(est_matrix) && nrow(est_matrix) > 0) {
    att_value <- est_matrix[1, "Estimate"]
    se_value <- est_matrix[1, "Std.Error"]
    
    att_by_industry <- rbind(att_by_industry,
                             data.frame(industry = ind,
                                        ATT = att_value,
                                        SE = se_value))
  }
}

# Result of ATT per industry
att_by_industry


# Loop to calculate ATT per industry, exlcuding the identified unbalanced ones
# In this step the method used to generate the PS is GBM using untrimmed data

att_by_industry <- data.frame()
# Loop over each industry
for (ind in included_industries) {
  df_sub_ind <- df[df$industry == ind, ]
  df_sub_ind <- as.data.frame(df_sub_ind)
  
  # Run IPWE
  ps.formula <- foundfam_owned ~ factor(country) + log(firmage + 1)
  att_result <- PSweight(ps.formula, yname = 'management', ps.method = "gbm",data = df_sub_ind, weight = 'treated')
  att_summary <- summary(att_result)
  
  # Extract ATT and SE from estimates matrix
  est_matrix <- att_summary$estimates
  
  # Check if estimate exists and is valid
  if (!is.null(est_matrix) && nrow(est_matrix) > 0) {
    att_value <- est_matrix[1, "Estimate"]
    se_value <- est_matrix[1, "Std.Error"]
    
    att_by_industry <- rbind(att_by_industry,
                             data.frame(industry = ind,
                                        ATT = att_value,
                                        SE = se_value))
  }
}

# Result of ATT per industry
att_by_industry



# Loop to calculate ATT per industry, exlcuding the identified unbalanced ones
# In this step the method used to generate the PS is logistic regression using trimmed data

att_by_industry <- data.frame()
# Loop over each industry
for (ind in included_industries) {
  df_sub_ind <- df.trim[df.trim$industry == ind, ]
  df_sub_ind <- as.data.frame(df_sub_ind)
  
  # Run IPWE
  ps.formula <- foundfam_owned ~ factor(country) + log(firmage + 1)
  att_result <- PSweight(ps.formula, yname = 'management', data = df_sub_ind, weight = 'treated')
  att_summary <- summary(att_result)
  
  # Extract ATT and SE from estimates matrix
  est_matrix <- att_summary$estimates
  
  # Check if estimate exists and is valid
  if (!is.null(est_matrix) && nrow(est_matrix) > 0) {
    att_value <- est_matrix[1, "Estimate"]
    se_value <- est_matrix[1, "Std.Error"]
    
    att_by_industry <- rbind(att_by_industry,
                             data.frame(industry = ind,
                                        ATT = att_value,
                                        SE = se_value))
  }
}

# Result of ATT per industry
att_by_industry



# Loop to calculate ATT per industry, exlcuding the identified unbalanced ones
# In this step the method used to generate the PS is GBM using trimmed data

att_by_industry <- data.frame()
# Loop over each industry
for (ind in included_industries) {
  df_sub_ind <- df.trim[df.trim$industry == ind, ]
  df_sub_ind <- as.data.frame(df_sub_ind)
  
  # Run IPWE
  ps.formula <- foundfam_owned ~ factor(country) + log(firmage + 1)
  att_result <- PSweight(ps.formula, yname = 'management', ps.method = "gbm",data = df_sub_ind, weight = 'treated')
  att_summary <- summary(att_result)
  
  # Extract ATT and SE from estimates matrix
  est_matrix <- att_summary$estimates
  
  # Check if estimate exists and is valid
  if (!is.null(est_matrix) && nrow(est_matrix) > 0) {
    att_value <- est_matrix[1, "Estimate"]
    se_value <- est_matrix[1, "Std.Error"]
    
    att_by_industry <- rbind(att_by_industry,
                             data.frame(industry = ind,
                                        ATT = att_value,
                                        SE = se_value))
  }
}

# Result of ATT per industry
att_by_industry