# 0 Environment, working directory, and packages----
# Clean the environment
rm(list = ls())

# Set the working directory
mypath <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(mypath)

# Install the packages
if(!require(pacman))install.packages("pacman")
library(pacman)
p_load(rio,tidyverse,skimr,dplyr,tidyr,UpSetR,RColorBrewer,ggplot2)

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
data$FS_Binary <- ifelse(data$FS_Class <0.5,0,1)
numeric.col.names <- c("AI_Class","FS_Binary",  "Fusion_Method1", "Fusion_Method2",
                       "Fusion_Method3","Fusion_Method4", "Fusion_Method5",
                       "Fusion_Method7")
data[,numeric.col.names] <- lapply(data[,numeric.col.names], as.numeric)


skim(data)

# 将数据转换为适合 Upset 图的格式
# 只考虑预测为正的样本（值为1）
data_upset <-data[,c("FS_Binary","AI_Class", "Fusion_Method1",
                       "Fusion_Method2", "Fusion_Method3",
                       "Fusion_Method4", "Fusion_Method5",
                       "Fusion_Method7","GroundTruth_Class")]
names(data_upset) <- c("Frozen Section Pathology","AI Model", "Logic OR Rule",
                       "Logic AND Rule", "Logistic Regression",
                       "Naive Bayes", "Random Forest",
                       "Stacking Ensemble","GroundTruth_Class")
data_pos <- subset(data_upset, data_upset$GroundTruth_Class == 1)
data_neg <- subset(data_upset, data_upset$GroundTruth_Class == 0)
# 将data_neg中的0和1反转，以便在Upset图中表示预测为负的样本
data_neg[,1:8] <- 1 - data_neg[,1:8]
data_pos.1 <- data_pos[,-9]
# 设置不同模型的颜色
display.brewer.pal(12, "Set3")

mycolor <- brewer.pal(12, "Set3")[c(1,3,4,5,6,7,10,12)]

# 2 生成阳性组的Upset图----
upset(data_pos.1, 
      nsets = 8, 
      nintersects = NA,
      order.by = "freq",
      sets.bar.color = mycolor,
      main.bar.color = "#d62728",
      matrix.color = "grey40",
      text.scale = c(2, 2, 2, 1.5, 2, 2),
      mb.ratio = c(0.6, 0.4),
      # title = "Upset Plot of Positive Cases Prediction Overlap",
      sets = c("Frozen Section Pathology","AI Model", "Logic OR Rule",
               "Logic AND Rule", "Logistic Regression",
               "Naive Bayes", "Random Forest",
               "Stacking Ensemble"),
        keep.order = TRUE,  
        point.size = 3,
        line.size = 1
      )

# 保存图形
dev.copy(png, filename = paste0("Figure_4b_Upset_Positive_Cases_", file.suffix, ".png"), 
         width = 2400, height = 1600, res = 300)
dev.off()

# 3 生成阴性组的Upset图----
upset(data_neg[,-9], 
      nsets = 8, 
      nintersects = NA,
      order.by = "freq",
      sets.bar.color = mycolor,
      main.bar.color =  "#2ca02c",
      matrix.color =  "grey40",
      text.scale = c(2, 2, 2, 1.5, 2, 2),
      mb.ratio = c(0.6, 0.4),
      # main = "Upset Plot of Negative Cases Prediction Overlap",
      sets = c("Frozen Section Pathology","AI Model", "Logic OR Rule",
               "Logic AND Rule", "Logistic Regression",
               "Naive Bayes", "Random Forest",
               "Stacking Ensemble"),
        keep.order = TRUE,
        point.size = 3,
        line.size = 1
        )

# 保存图形
dev.copy(png, filename = paste0("Figure_4c_Upset_Negative_Cases_", file.suffix, ".png"), 
         width = 2400, height = 1600, res = 300)
dev.off()
