# 0 Environment, working directory, and packages----
# Clean the environment
rm(list = ls())

# Set the working directory
mypath <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(mypath)

# Install the packages
if(!require(pacman))install.packages("pacman")
library(pacman)
p_load(rio,tidyverse,skimr,dplyr,tidyr,nricens,survival,survIDINRI,PredictABEL)

file.date <- format(Sys.Date(), "%Y%m%d")
file.time <- format(Sys.time(), "%H%M%S")
project <- 'Fs'
PI <- 'WKX'
file.suffix <- paste0(project, '_', PI, '_', file.date, '_', file.time)

# 1 Data exploration----
list.files()
# data <- import("20251213_Stat_data.xlsx")
data <- import("20260101_Stat_data.xlsx")
names(data)
summary(data$GroundTruth_Class)
numeric.col.names <- c("AI_Prob","FS_Class", "Fusion_Method1",
                       "Fusion_Method2", "Fusion_Method3_Prob",
                       "Fusion_Method4_Prob", "Fusion_Method5_Prob",
                       "Fusion_Method7_Prob","FS_Prob","GroundTruth_Class")
data[,numeric.col.names] <- lapply(data[,numeric.col.names], as.numeric)

# 2 NRI----
# old method = Fs_Prob, new method = other methods
event <- data$GroundTruth_Class

z.fs <- as.matrix(data$FS_Prob)
z.ai <- as.matrix(data$AI_Prob)
z.fusion1 <- as.matrix(data$Fusion_Method1)
z.fusion2 <- as.matrix(data$Fusion_Method2)
z.fusion3 <- as.matrix(data$Fusion_Method3_Prob)
z.fusion4 <- as.matrix(data$Fusion_Method4_Prob)
z.fusion5 <- as.matrix(data$Fusion_Method5_Prob)
z.fusion7 <- as.matrix(data$Fusion_Method7_Prob)

# ai to fs
ai_fs <- nribin(event = event,
                z.std = z.fs,
                z.new = z.ai,
                cut = c(0.2,0.4,0.6), niter = 100,
                updown = 'category')

# 3 IDI,以FS为基准----
event <- data$GroundTruth_Class

z.fs <- as.matrix(data$FS_Prob)
z.ai <- as.matrix(data$AI_Prob)
z.fusion1 <- as.matrix(data$Fusion_Method1)
z.fusion2 <- as.matrix(data$Fusion_Method2)
z.fusion3 <- as.matrix(data$Fusion_Method3_Prob)
z.fusion4 <- as.matrix(data$Fusion_Method4_Prob)
z.fusion5 <- as.matrix(data$Fusion_Method5_Prob)
z.fusion7 <- as.matrix(data$Fusion_Method7_Prob)

# ai to fs
output.ai <- capture.output(
  reclass_result <- reclassification(
    data = data,
    cOutcome = 17,
    predrisk1 = z.ai,
    predrisk2 = z.fs,
    cutoff = c(0,0.2,0.4,0.6,0.8,1)
  )
)
nri_line.ai.category <- grep("NRI\\(Categorical\\)", output.ai, value = TRUE)
nri_line.ai.continuous <- grep("NRI\\(Continuous\\)", output.ai, value = TRUE)
idi_line.ai <- grep("IDI", output.ai, value = TRUE)

# 依次计算其他方法对FS的IDI和NRI，将得到的结果汇总保存到一个数据框中
results <- data.frame(
  Method = c("AI", "Fusion_Method1", "Fusion_Method2", "Fusion_Method3",
             "Fusion_Method4", "Fusion_Method5", "Fusion_Method7"),
  NRI_Categorical = NA,
  NRI_Continuous = NA,
  IDI = NA
)
methods_list <- list(
  z.ai, z.fusion1, z.fusion2, z.fusion3,
  z.fusion4, z.fusion5, z.fusion7
)
for (i in 1:length(methods_list)) {
  output <- capture.output(
    reclass_result <- reclassification(
      data = data,
      cOutcome = 17,
      predrisk1 = z.fs,
      predrisk2 = methods_list[[i]],
      cutoff = c(0,0.2,0.4,0.6,0.8,1)
    )
  )
  nri_line.category <- grep("NRI\\(Categorical\\)", output, value = TRUE)
  nri_line.continuous <- grep("NRI\\(Continuous\\)", output, value = TRUE)
  idi_line <- grep("IDI", output, value = TRUE)
  
  results$NRI_Categorical[i] <- nri_line.category
  results$NRI_Continuous[i] <- nri_line.continuous
  results$IDI[i] <- idi_line
}
# Export the results
results$NRI_Categorical <- gsub("NRI\\(Categorical\\) \\[95% CI\\]: ", "", results$NRI_Categorical)
results$NRI_Continuous <- gsub("NRI\\(Continuous\\) \\[95% CI\\]: ", "", results$NRI_Continuous)
results$IDI <- gsub("IDI \\[95% CI\\]: ", "", results$IDI)  

extract_values <- function(text) {
  value <- as.numeric(sub(" \\[.*", "", text)) #“[”前面的数值
  ci_lower <- sub(".*\\[ ", "", text) #删除"[ "之前的所有内容
  ci_lower <- as.numeric(sub(" -.*", "", ci_lower)) #删除" -"及之后的内容
  ci_upper <- sub(".*- ", "", text) #删除"- "之前的所有内容
  ci_upper <- as.numeric(sub(" \\].*", "", ci_upper)) #删除" ]"及之后的内容
  p_value <- as.numeric(sub(".*p-value: ", "", text)) # p-value后的数值
  return(c(value = round(value,3), ci_lower = round(ci_lower,3), ci_upper = round(ci_upper,3), p_value = round(p_value,3)))
}
# Apply the extraction function to each column
nri_cat_values <- t(sapply(results$NRI_Categorical, extract_values))
nri_cat_values <- as.data.frame(nri_cat_values)
nri_cont_values <- t(sapply(results$NRI_Continuous, extract_values))
nri_cont_values <- as.data.frame(nri_cont_values)
idi_values <- t(sapply(results$IDI, extract_values))
idi_values <- as.data.frame(idi_values)
# Combine extracted values into a final results data frame
results <- data.frame(
  Method = results$Method,
  NRI_Categorical_Value = nri_cat_values$value,
  NRI_Categorical_CI = paste0("(", nri_cat_values$ci_lower, ", ", nri_cat_values$ci_upper, ")"),
  NRI_Categorical_p_value = nri_cat_values$p_value,
  NRI_Continuous_Value = nri_cont_values$value,
  NRI_Continuous_CI = paste0("(", nri_cont_values$ci_lower, ", ", nri_cont_values$ci_upper, ")"),
  NRI_Continuous_p_value = nri_cont_values$p_value,
  IDI_Value = idi_values$value,
  IDI_CI = paste0("(", idi_values$ci_lower, ", ", idi_values$ci_upper, ")"),
  IDI_p_value = idi_values$p_value
)
print(results)
export(results, paste0("20260101_FS_IDI_Results_", file.suffix, ".xlsx"))

# 4 IDI,以AI为基准----
# 依次计算其他方法对FS的IDI和NRI，将得到的结果汇总保存到一个数据框中
results_ai <- data.frame(
  Method = c("FS", "Fusion_Method1", "Fusion_Method2", "Fusion_Method3",
             "Fusion_Method4", "Fusion_Method5", "Fusion_Method7"),
  NRI_Categorical = NA,
  NRI_Continuous = NA,
  IDI = NA
)
methods_list_ai <- list(
  z.fs, z.fusion1, z.fusion2, z.fusion3,
  z.fusion4, z.fusion5, z.fusion7
)
for (i in 1:length(methods_list_ai)) {
  output <- capture.output(
    reclass_result <- reclassification(
      data = data,
      cOutcome = 17,
      predrisk1 = z.ai,
      predrisk2 = methods_list_ai[[i]],
      cutoff = c(0,0.2,0.4,0.6,0.8,1)
    )
  )
  nri_line.category <- grep("NRI\\(Categorical\\)", output, value = TRUE)
  nri_line.continuous <- grep("NRI\\(Continuous\\)", output, value = TRUE)
  idi_line <- grep("IDI", output, value = TRUE)
  
  results_ai$NRI_Categorical[i] <- nri_line.category
  results_ai$NRI_Continuous[i] <- nri_line.continuous
  results_ai$IDI[i] <- idi_line
}
# Export the results
results_ai$NRI_Categorical <- gsub("NRI\\(Categorical\\) \\[95% CI\\]: ", "", results_ai$NRI_Categorical)
results_ai$NRI_Continuous <- gsub("NRI\\(Continuous\\) \\[95% CI\\]: ", "", results_ai$NRI_Continuous)
results_ai$IDI <- gsub("IDI \\[95% CI\\]: ", "", results_ai$IDI)  
# Apply the extraction function to each column
nri_cat_values_ai <- t(sapply(results_ai$NRI_Categorical, extract_values))
nri_cat_values_ai <- as.data.frame(nri_cat_values_ai)
nri_cont_values_ai <- t(sapply(results_ai$NRI_Continuous, extract_values))
nri_cont_values_ai <- as.data.frame(nri_cont_values_ai)
idi_values_ai <- t(sapply(results_ai$IDI, extract_values))
idi_values_ai <- as.data.frame(idi_values_ai)
# Combine extracted values into a final results data frame
results_ai <- data.frame(
  Method = results_ai$Method,
  NRI_Categorical_Value = nri_cat_values_ai$value,
  NRI_Categorical_CI = paste0("(", nri_cat_values_ai$ci_lower, ", ", nri_cat_values_ai$ci_upper, ")"),
  NRI_Categorical_p_value = nri_cat_values_ai$p_value,
  NRI_Continuous_Value = nri_cont_values_ai$value,
  NRI_Continuous_CI = paste0("(", nri_cont_values_ai$ci_lower, ", ", nri_cont_values_ai$ci_upper, ")"),
  NRI_Continuous_p_value = nri_cont_values_ai$p_value,
  IDI_Value = idi_values_ai$value,
  IDI_CI = paste0("(", idi_values_ai$ci_lower, ", ", idi_values_ai$ci_upper, ")"),
  IDI_p_value = idi_values_ai$p_value
)
print(results_ai)
export(results_ai, paste0("20251213_AI_IDI_Results_", file.suffix, ".xlsx"))
