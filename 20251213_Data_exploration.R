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
data <- import("20251212_Nodule_data.xlsx")
data <- subset(data, Include == "Include")
length(unique(data$PatientID))
names(data)
skim(data)
data <- data[,c("PatientID","NoduleID","Sex_x","Age_x","Location...35","Max Diameter(mm)","Volume(ml)",
                "label_pathology", "Manufacturer","ManufacturerModelName",
                "SliceThickness","KVP", "XrayTubeCurrent", "ExposureTime",
                "Exposure", "SpiralPitchFactor", "GroundTruth",
                "Predicted Class","IAC","FrozenSection","术中冰冻病理", "术后石蜡病理" )]
colnames(data) <- c("PatientID","NoduleID","Sex","Age","Location","MaxDiameter","Volume",
                    "Pathology", "Manufacturer","ManufacturerModelName",
                    "SliceThickness","KVP", "XrayTubeCurrent", "ExposureTime",
                    "Exposure", "SpiralPitchFactor", "GroundTruth_Class",
                    "AI_Class","AI_Prob","FS_Class","术中冰冻病理", "术后石蜡病理" )
export(data,"20251213_Stat_data.xlsx")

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
# Get predicted probabilities from the logistic regression model    
data$Fusion_Method3_Prob <- predict(logistic_model, type = "response")
# Classify based on a threshold (e.g., 0.5) 
data$Fusion_Method3 <- ifelse(data$Fusion_Method3_Prob > 0.5, 1, 0)
# Fusion Method 4: Machine Learning-Based Ensemble (e.g., Naive Bayes（朴素贝叶斯）M)----
# Treat AI_Prob and FS_Class (or one-hot encoded FSClass) as input features.
library(e1071)
bayes <- naiveBayes(as.factor(GroundTruth_Class) ~ AI_Prob + FS_Class, data = data)
data$Fusion_Method4_Prob <- predict(bayes, data)
data$Fusion_Method4 <- ifelse(data$Fusion_Method4_Prob > 0.5, 1, 0)
# Fusion Method 5: Machine Learning-Based Ensemble (e.g., Random Forest)----
# Treat AI_Prob and FS_Class (or one-hot encoded FSClass) as input features.
library(randomForest)
rf <- randomForest(as.factor(GroundTruth_Class) ~ AI_Prob + FS_Class, data = data)
data$Fusion_Method5_Prob <- predict(rf, data)
data$Fusion_Method5 <- ifelse(data$Fusion_Method5_Prob > 0.5, 1, 0)
# Fusion Method 6: Machine Learning-Based Ensemble (e.g., Gradient Boosting Machine)----
# Treat AI_Prob and FS_Class (or one-hot encoded FSClass) as input features
library(gbm)
gbm_model <- gbm(GroundTruth_Class ~ AI_Prob + FS_Class, data = data, distribution = "bernoulli", n.trees = 100)
data$Fusion_Method6_Prob <- predict(gbm_model, data, n.trees = 100, type = "response")
data$Fusion_Method6 <- ifelse(data$Fusion_Method6_Prob > 0.5, 1, 0)

# Fusion Method 7: Stacking Ensemble Method----
# Combine predictions from multiple fusion methods as input features.
stacking_data <- data %>%
  select(GroundTruth_Class, AI_Prob, FS_Class, Fusion_Method1, Fusion_Method2,
         Fusion_Method3, Fusion_Method4, Fusion_Method5, Fusion_Method6)
stacking_model <- glm(GroundTruth_Class ~ AI_Prob + FS_Class + Fusion_Method1 + 
                        Fusion_Method2 + Fusion_Method3 + Fusion_Method4 + Fusion_Method5 + Fusion_Method6,
                      data = stacking_data, family = binomial)
data$Fusion_Method7_Prob <- predict(stacking_model, type = "response")
data$Fusion_Method7 <- ifelse(data$Fusion_Method7_Prob > 0.5, 1, 0)


export(data,"20251213_Stat_data.xlsx")
names(data)