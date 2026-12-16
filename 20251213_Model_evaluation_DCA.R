# 0 Environment, working directory, and packages----
# Clean the environment
rm(list = ls())

# Set the working directory
mypath <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(mypath)

# Install the packages
if(!require(pacman))install.packages("pacman")
library(pacman)
p_load(rio,tidyverse,skimr,dplyr,tidyr,pROC,RColorBrewer)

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
numeric.col.names <- c("AI_Prob","FS_Class", "Fusion_Method1",
                       "Fusion_Method2", "Fusion_Method3_Prob",
                       "Fusion_Method4_Prob", "Fusion_Method5_Prob",
                       "Fusion_Method7_Prob","FS_Prob","GroundTruth_Class")
data[,numeric.col.names] <- lapply(data[,numeric.col.names], as.numeric)

display.brewer.pal(12,"Set3")
mycolor <- brewer.pal(12, "Set3")[c(1,3,4,5,6,7,10,12)]
# 2 绘制DCA曲线----
library(rmda)
dca.fs <- decision_curve(GroundTruth_Class~FS_Prob,
                         data = data, 
                         thresholds = seq(0, 1, by = .01),
                         study.design = 'cohort',
                         bootstraps = 100)
dca.ai <- decision_curve(GroundTruth_Class~AI_Prob,
                                data = data, 
                                thresholds = seq(0, 1, by = .01),
                                study.design = 'cohort',
                                bootstraps = 100)
dca.fusion1 <- decision_curve(GroundTruth_Class~Fusion_Method1,
                         data = data, 
                         thresholds = seq(0, 1, by = .01),
                         study.design = 'cohort',
                         bootstraps = 100)
dca.fusion2 <- decision_curve(GroundTruth_Class~Fusion_Method2,
                              data = data, 
                              thresholds = seq(0, 1, by = .01),
                              study.design = 'cohort',
                              bootstraps = 100)
dca.fusion3 <- decision_curve(GroundTruth_Class~Fusion_Method3_Prob,
                              data = data, 
                              thresholds = seq(0, 1, by = .01),
                              study.design = 'cohort',
                              bootstraps = 100)
dca.fusion4 <- decision_curve(GroundTruth_Class~Fusion_Method4_Prob,
                              data = data, 
                              thresholds = seq(0, 1, by = .01),
                              study.design = 'cohort',
                              bootstraps = 100)
dca.fusion5 <- decision_curve(GroundTruth_Class~Fusion_Method5_Prob,
                              data = data, 
                              thresholds = seq(0, 1, by = .01),
                              study.design = 'cohort',
                              bootstraps = 100)
dca.fusion7 <- decision_curve(GroundTruth_Class~Fusion_Method7_Prob,
                              data = data, 
                              thresholds = seq(0, 1, by = .01),
                              study.design = 'cohort',
                              bootstraps = 100)

png(paste0("Figure_5_DCA_Comparison_", file.suffix, ".png"),
    width = 2000,
    height = 1600,
    res = 300)
plot_decision_curve(list(dca.fs,dca.ai, dca.fusion1, dca.fusion2,
                         dca.fusion3, dca.fusion4,
                         dca.fusion5, dca.fusion7),
                    curve.names = c("Frozen Section Pathology","AI Model",
                                    "Logic OR Rule","Logic AND Rule",
                                    "Logistic Regression","Naive Bayes",
                                    "Random Forest","Stacking Ensemble"), 
                    xlim = c(0, 0.8), # 可以设置x轴范围
                    legend.position = "none", # 图例位置,
                    col = mycolor[1:8],
                    #lty = c(1,2,3,4,5,6), # 线型，注意顺序
                    #lwd = c(3,2,2,1), # 注意顺序，先是自己的2个模型，然后是All,然后是None
                    #col = 'darkslategray3',
                    confidence.intervals=F,
                    cost.benefit.axis = F,
                    main = 'DCA curves')
legend('topright',
       legend=c("Frozen Section Pathology","AI Model",
                "Logic OR Rule","Logic AND Rule",
                "Logistic Regression","Naive Bayes",
                "Random Forest","Stacking Ensemble",'All','None'),
       col = c(mycolor[1:8],'gray','black'),
       bty = 'n',
       pt.lwd = 2,
       pt.cex = 2,
       pch = '-')
dev.off()

