rm(list = ls())
mypath <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(mypath)

if(!require(pacman))install.packages('pacman');library(pacman)
p_load(rio,skimr,tidyverse,ggplot2,fmsb,RColorBrewer,gridExtra,png,grid,magick)


file.date <- format(Sys.Date(), "%Y%m%d")
file.time <- format(Sys.time(), "%H%M%S")
project <- 'FS'
PI <- 'WKX'
file.suffix <- paste0(project, '_', PI, '_', file.date, '_', file.time)

# 1 Load data----
list.files()
data <- import("20251213_Model_efficacy.xlsx" )
names(data)
# Method AUROC AUPRC Accuracy Sensitivity Specificity   PPV   NPV
# 1                 AI Model 0.922 0.501    0.763       0.333       1.000 1.000 0.731
# 2 Frozen Section Pathology 0.507 0.161    0.776       0.125       0.883 0.148 0.861
# 3            Logic OR Rule 0.821 0.273    0.684       0.273       1.000 1.000 0.642
# 4           Logic AND Rule 0.549 0.162    0.855       0.286       0.893 0.148 0.950
# 5      Logistic Regression 0.924 0.512    0.904       0.632       0.928 0.444 0.965
# 6              Naive Bayes 0.917 0.491    0.877       0.486       0.953 0.667 0.905
# 7            Random Forest 0.978 0.836    0.917       0.786       0.925 0.407 0.985
# 8        Stacking Ensemble 0.927 0.602    0.917       0.786       0.925 0.407 0.985

display.brewer.pal(12, "Set3")
mycolor <- brewer.pal(12, "Set3")[c(1,3,4,5,6,7,10,12)]

# 2 Radar chart ----
# Prepare data
data_radar <- data %>%
  column_to_rownames(var = "Method") %>%
  as.data.frame()
data_radar <- rbind(rep(1,7) , rep(0,7) , data_radar)
# Create radar chart
png(filename = paste0("Figure_3d_Radar_chart_", file.suffix, ".png"),
    width = 2600, height = 2000, res = 300)
radarchart(data_radar,
           pcol = mycolor,
           pfcol = scales::alpha(mycolor,0.3),
           plwd = 2,
           cglcol = "grey",
           cglty = 1,
           axislabcol = "grey",
           caxislabels = seq(0,1,0.2),
           cglwd = 0.8,
           vlcex = 0.8
)
legend(x = "bottomright", legend = rownames(data_radar[-c(1,2),]), bty = "n", pch=20 , col=mycolor , text.col = "black", cex=0.8, pt.cex=1.5)
title(main = "Classification Metrics of Different Method", cex.main = 1.5)
dev.off()
