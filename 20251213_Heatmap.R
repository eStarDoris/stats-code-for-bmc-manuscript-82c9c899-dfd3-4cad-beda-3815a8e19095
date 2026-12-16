# 0 Environment, working directory, and packages----
# Clean the environment
rm(list = ls())

# Set the working directory
mypath <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(mypath)

# Install the packages
if(!require(pacman))install.packages("pacman")
library(pacman)
p_load(rio,tidyverse,skimr,dplyr,tidyr,UpSetR,RColorBrewer,ggplot2,pheatmap)

file.date <- format(Sys.Date(), "%Y%m%d")
file.time <- format(Sys.time(), "%H%M%S")
project <- 'Fs'
PI <- 'WKX'
file.suffix <- paste0(project, '_', PI, '_', file.date, '_', file.time)

# 1 Data exploration----
list.files()
# data <- import("20251213_Stat_data.xlsx")
data <- import("20260101_Stat_data.xlsx" )
names(data)
summary(data$GroundTruth_Class)
numeric.col.names <- c("FS_Class","AI_Prob","Fusion_Method1", "Fusion_Method2",
                       "Fusion_Method3_Prob","Fusion_Method4_Prob", "Fusion_Method5_Prob",
                       "Fusion_Method7_Prob")
data[,numeric.col.names] <- lapply(data[,numeric.col.names], as.numeric)
data$GroundTruth_Class <- factor(data$GroundTruth_Class)

# 绘制numeric.col.names变量的heatmap----
# 将sample按照Groundtruth_Class进行排序
data <- data %>% arrange(GroundTruth_Class)
# 创建heatmap矩阵
# 在heatmap中使用给Goundtruth_Class两个不同的颜色表示不同的类别
heatmap_data <- data %>%
  select(all_of(numeric.col.names)) %>%
  drop_na()
heatmap_matrix <- as.matrix(heatmap_data)
rownames(heatmap_matrix) <- paste("Sample", 1:nrow(heatmap_matrix))
colnames(heatmap_matrix) <-  c("Frozen Section Pathology","AI Model", "Logic OR Rule",
                               "Logic AND Rule", "Logistic Regression",
                               "Naive Bayes", "Random Forest",
                               "Stacking Ensemble")
pheatmap::pheatmap(heatmap_matrix, 
                   cluster_cols = TRUE, 
                   cluster_rows = F,
                   scale = "none", 
                   color = colorRampPalette(c("#2ca02c", "white", "#d62728"))(100),
                   annotation_row = data.frame(
                     GroundTruth = ifelse(data$GroundTruth_Class[1:nrow(heatmap_matrix)] == 0, "non-IAC", "IAC"),
                     row.names = paste("Sample", 1:nrow(heatmap_matrix))
                   ),
                   annotation_colors = list(GroundTruth = c(`non-IAC` = "#2ca02c", `IAC` = "#d62728")),
                   show_rownames = F,
                   legend = T,
                   angle_col = '315',
                   margins = c(5, 10), 
                   main = "Heatmap of Classification by Differet Method",
                   filename = paste0("Figure_4a_Heatmap_", file.suffix, ".png"),
                   width = 8, height = 6)
                   