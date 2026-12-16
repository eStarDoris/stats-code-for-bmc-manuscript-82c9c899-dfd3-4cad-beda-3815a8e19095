# 0 Environment, working directory, and packages----
# Clean the environment
rm(list = ls())

# Set the working directory
mypath <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(mypath)

# Install the packages
if(!require(pacman))install.packages("pacman")
library(pacman)
p_load(rio,tidyverse,table1,skimr,dplyr,tidyr)

file.date <- format(Sys.Date(), "%Y%m%d")
file.time <- format(Sys.time(), "%H%M%S")
project <- 'Fs'
PI <- 'WKX'
file.suffix <- paste0(project, '_', PI, '_', file.date, '_', file.time)

# 1 Data exploration----
list.files()
data <- import("20251213_Stat_data.xlsx")
names(data)
factor.col.names <- c("Sex", "Location", "Pathology", "Manufacturer" ,
                      "ManufacturerModelName", "GroundTruth_Class",
                      "AI_Class")
data[,factor.col.names] <- lapply(data[,factor.col.names], as.factor)

numeric.col.names <- c("Age","MaxDiameter", "Volume" ,"SliceThickness","KVP", "FS_Class" ,                 
                       "XrayTubeCurrent" , "ExposureTime","Exposure" ,"SpiralPitchFactor", "AI_Prob" )
data[,numeric.col.names] <- lapply(data[,numeric.col.names], as.numeric)

# Fusion Method 1: Logical OR Rule (Conservative for IAC Detection)----
# Rule: Predict IAC if AI_Prob > threshold (e.g., 0.5) OR FS_Class >= 2.
# Rationale: Prioritizes sensitivity to avoid missing IAC (useful in surgical contexts where underdiagnosis risks recurrence).
data$Fusion_Method1 <- ifelse(data$AI_Prob > 0.5 | data$FS_Class >= 2, 1, 0)

# Fusion Method 2: Logical AND Rule (Specific for IAC Detection)----
# Rule: Predict IAC if AI_Prob > threshold AND FS_Class >= 2.
# Rationale: Improves specificity to reduce overdiagnosis, minimizing unnecessary lobectomies.
data$Fusion_Method2 <- ifelse(data$AI_Prob > 0.5 & data$FS_Class >= 2, 1, 0)

#Fusion Method 3: Weighted Average Probability, using linear regression coefficients----
# Fit logistic regression model to predict GroundTruth using AI_Prob and FS_Class
logistic_model <- glm(GroundTruth_Class ~ AI_Prob + FS_Class, data = data, family = binomial)
summary(logistic_model)
# Get predicted probabilities from the logistic regression model    
data$Fusion_Method3_Prob <- predict(logistic_model, type = "response")
summary(data$Fusion_Method3_Prob)
# Classify based on a threshold (e.g., 0.5) 
data$Fusion_Method3 <- ifelse(data$Fusion_Method3_Prob > 0.5, 1, 0)


# Fusion Method 4: Machine Learning-Based Ensemble (e.g., SVNaive Bayes（朴素贝叶斯）M)----
# Treat AI_Prob and FS_Class (or one-hot encoded FSClass) as input features.
library(e1071)
hist(data$AI_Prob)
summary(data$FS_Class)
data$FS_Class <- data$FS_Class/3
bayes <- naiveBayes(as.factor(GroundTruth_Class) ~ AI_Prob + FS_Class, data = data)
summary(bayes)
data$Fusion_Method4_Prob <-  predict(bayes, data, type = c("raw"))
data$Fusion_Method4 <- ifelse(data$Fusion_Method4_Prob[,'1']>0.5,1,0)
data$Fusion_Method4_Prob <- data$Fusion_Method4_Prob[,'1']
# Fusion Method 5: Machine Learning-Based Ensemble (e.g., Random Forest)----
# Treat AI_Prob and FS_Class (or one-hot encoded FSClass) as input features.
library(randomForest)
rf <- randomForest(as.factor(GroundTruth_Class) ~ AI_Prob + FS_Class, data = data)
summary(rf)
data$Fusion_Method5 <- predict(rf, data)
data$Fusion_Method5_Prob <- predict(rf, data, type = "prob")
data$Fusion_Method5_Prob <- data$Fusion_Method5_Prob[,'1']
# Fusion Method 7: Stacking Ensemble Method----
# Combilne predictions from multiple fusion methods as input features.

stacking_data <- data %>%
  select(GroundTruth_Class, AI_Prob, FS_Class, Fusion_Method1, Fusion_Method2,
         Fusion_Method3_Prob, Fusion_Method4_Prob, Fusion_Method5_Prob)

stacking_model <- glm(GroundTruth_Class ~ AI_Prob + FS_Class + Fusion_Method1 + 
                        Fusion_Method2 + Fusion_Method3_Prob + Fusion_Method4_Prob + Fusion_Method5_Prob,
                      data = stacking_data, family = binomial)
summary(stacking_model)
data$Fusion_Method7_Prob <- predict(stacking_model, type = "response")
data$Fusion_Method7 <- ifelse(data$Fusion_Method7_Prob > 0.5, 1, 0)


export(data,"20260101_Stat_data.xlsx")  
names(data)