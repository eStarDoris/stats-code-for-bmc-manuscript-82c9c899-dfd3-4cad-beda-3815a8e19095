rm(list = ls())
mypath <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(mypath)

if(!require(pacman))install.packages('pacman');library(pacman)
p_load(rio,skimr,cvms,tidyverse,ggplot2,
       cowplot,gg.gap,lemon,blandr,ggExtra)

file.date <- format(Sys.Date(), "%Y%m%d")
file.time <- format(Sys.time(), "%H%M%S")
project <- 'FS'
PI <- 'WKX'
file.suffix <- paste0(project, '_', PI, '_', file.date, '_', file.time)

# 1 Load the data----
list.files()
data <- import("20251213_Stat_data.xlsx")
names(data)
data$FS_Binary <- ifelse(data$FS_Class == '1',"non-IAC","IAC")
data$AI_Class <- ifelse(data$AI_Class == "0", "non-IAC","IAC")
data$GroundTruth_Class <- ifelse(data$GroundTruth_Class == "0", "non-IAC","IAC")
summary(data$GroundTruth_Class)
data$FS_Binary <- factor(data$FS_Binary,levels = c("non-IAC","IAC"),ordered = T)
data$GroundTruth_Class <- factor(data$GroundTruth_Class, levels = c("non-IAC","IAC"),ordered = T)
data$AI_Class <- factor(data$AI_Class, levels = c("non-IAC","IAC"),ordered = T)
# 2 FS的混淆矩阵----
d_pre.fs <- tibble('Reference'= data$GroundTruth_Class,
                   'Predicted'= data$FS_Binary)
d_pre.fs

conf_mat.fs <- confusion_matrix(targets = d_pre.fs$Reference,
                                predictions = d_pre.fs$Predicted,
                                positive = "IAC")
conf_mat.fs
# write.csv(conf_mat[[3]][[1]][,-3][,-3],'confusion_matrix_predicted.csv')
file.type <- 'ConfusionMatrix'
write.csv(conf_mat[[2]][[1]],paste0('table_x_',file.type, '_',file.suffix,'.csv'))

file.type <- 'ConfusionMatrix'
png(paste0('Figure_2a_FS_',file.type, '_',file.suffix,'.png'),
    width = 1600,
    height = 1600,
    units = 'px',
    res = 300)
plot_confusion_matrix(conf_mat.fs$'Confusion Matrix'[[1]],
                      add_normalized = FALSE,
                      rm_zero_percentages = F,
                      rm_zero_text = F,
                      add_sums = TRUE,
                      palette = "Greens",
                      place_x_axis_above = FALSE,
                      sums_settings = sum_tile_settings(
                        palette = 'Blacks',
                        tile_fill = NULL,
                        label = 'Total',
                        tc_tile_border_color = 'black'))+ 
  xlab(label = 'Ground Truth')+ylab(label = 'Frozen Section Pathology')

dev.off()

# 3 AI model的混淆矩阵----
d_pre.ai <- tibble('Reference'= data$GroundTruth_Class,
                'Predicted'= data$AI_Class)
d_pre.ai

conf_mat.ai <- confusion_matrix(targets = d_pre.ai$Reference,
                             predictions = d_pre.ai$Predicted,
                             positive = 'IAC')
conf_mat.ai
# write.csv(conf_mat[[3]][[1]][,-3][,-3],'confusion_matrix_predicted.csv')
file.type <- 'ConfusionMatrix'
write.csv(conf_mat[[2]][[1]],paste0('table_x_',file.type, '_',file.suffix,'.csv'))

file.type <- 'ConfusionMatrix'
png(paste0('Figure_2b_AI_',file.type, '_',file.suffix,'.png'),
    width = 1600,
    height = 1600,
    units = 'px',
    res = 300)
plot_confusion_matrix(conf_mat.ai$'Confusion Matrix'[[1]],
                                   add_normalized = FALSE,
                      rm_zero_percentages = F,
                      rm_zero_text = F,
                                   add_sums = TRUE,
                                   palette = 'Purples',
                                   place_x_axis_above = FALSE,
                                   sums_settings = sum_tile_settings(
                                     palette = 'Blacks',
                                     tile_fill = NULL,
                                     label = 'Total',
                                     tc_tile_border_color = 'black'))+ 
  xlab(label = 'Ground Truth')+ylab(label = 'AI Model')

dev.off()

