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
data$GroundTruth_Class <- as.factor(data$GroundTruth_Class)
summary(data$GroundTruth_Class)
numeric.col.names <- c("AI_Prob","FS_Class", "Fusion_Method1",
                       "Fusion_Method2", "Fusion_Method3_Prob",
                       "Fusion_Method4_Prob", "Fusion_Method5_Prob",
                       "Fusion_Method7_Prob","FS_Prob")
data[,numeric.col.names] <- lapply(data[,numeric.col.names], as.numeric)

# 2 绘制ROC曲线----
display.brewer.pal(12, "Set3")
mycolor <- brewer.pal(12, "Set3")[c(1,3,4,5,6,7,10,12)]


roc.fs <-roc(data$GroundTruth_Class, data$FS_Prob,
              levels=c("0","1"), direction = "<",
              ci=TRUE, boot.n=1000, ci.alpha=0.95, stratified=FALSE,
              plot=TRUE, auc.polygon=TRUE, max.auc.polygon=TRUE,
              grid=TRUE, print.auc=TRUE, show.thres="best",
              main="ROC Curve - Frozen Section Pathology", col=mycolor[1], lwd=4)
roc.ai <-roc(data$GroundTruth_Class, data$AI_Prob,
             levels=c("0","1"), direction = "<",
             ci=TRUE, boot.n=1000, ci.alpha=0.95, stratified=FALSE,
             plot=TRUE, auc.polygon=TRUE, max.auc.polygon=TRUE,
             grid=TRUE, print.auc=TRUE, show.thres="best",
             main="ROC Curve - AI Model", col=mycolor[2], lwd=4)
roc.fusion1 <-roc(data$GroundTruth_Class, data$Fusion_Method1,
                levels=c("0","1"), direction = "<",
                ci=TRUE, boot.n=1000, ci.alpha=0.95, stratified=FALSE,
                plot=TRUE, auc.polygon=TRUE, max.auc.polygon=TRUE,
                grid=TRUE, print.auc=TRUE, show.thres="best",
                main="ROC Curve - Logic OR Rule", col=mycolor[3], lwd=4)
roc.fusion2 <-roc(data$GroundTruth_Class, data$Fusion_Method2,
                levels=c("0","1"), direction = "<",
                ci=TRUE, boot.n=1000, ci.alpha=0.95, stratified=FALSE,
                plot=TRUE, auc.polygon=TRUE, max.auc.polygon=TRUE,
                grid=TRUE, print.auc=TRUE, show.thres="best",
                main="ROC Curve - Logic AND Rule", col=mycolor[4], lwd=4)
roc.fusion3 <-roc(data$GroundTruth_Class, data$Fusion_Method3_Prob,
                levels=c("0","1"), direction = "<",
                ci=TRUE, boot.n=1000, ci.alpha=0.95, stratified=FALSE,
                plot=TRUE, auc.polygon=TRUE, max.auc.polygon=TRUE,
                grid=TRUE, print.auc=TRUE, show.thres="best",
                main="ROC Curve - Logistic Regression", col=mycolor[5], lwd=4)
roc.fusion4 <-roc(data$GroundTruth_Class, data$Fusion_Method4_Prob,
                levels=c("0","1"), direction = "<",
                ci=TRUE, boot.n=1000, ci.alpha=0.95, stratified=FALSE,
                plot=TRUE, auc.polygon=TRUE, max.auc.polygon=TRUE,
                grid=TRUE, print.auc=TRUE, show.thres="best",
                main="ROC Curve - Naive Bayes", col=mycolor[6], lwd=4)
roc.fusion5 <-roc(data$GroundTruth_Class, data$Fusion_Method5_Prob,
                levels=c("0","1"), direction = "<",
                ci=TRUE, boot.n=1000, ci.alpha=0.95, stratified=FALSE,
                plot=TRUE, auc.polygon=TRUE, max.auc.polygon=TRUE,
                grid=TRUE, print.auc=TRUE, show.thres="best",
                main="ROC Curve - Random Forest", col=mycolor[7], lwd=4)
roc.fusion7 <-roc(data$GroundTruth_Class, data$Fusion_Method7_Prob,
                levels=c("0","1"), direction = "<",
                ci=TRUE, boot.n=1000, ci.alpha=0.95, stratified=FALSE,
                plot=TRUE, auc.polygon=TRUE, max.auc.polygon=TRUE,
                grid=TRUE, print.auc=TRUE, show.thres="best",
                main="ROC Curve - Stacking Ensemble", col=mycolor[8], lwd=4)
# 将ROC曲线绘制在同一图中----
png(filename = paste0("Figure_3a_ROC_Comparison_", file.suffix, ".png"),
    width = 2000, height = 2000, res = 300)
plot(roc.fs, col=mycolor[1], lwd=4, main="ROC Curves")
plot(roc.ai, col=mycolor[2], lwd=4, add=TRUE)
plot(roc.fusion1, col=mycolor[3], lwd=4, add=TRUE)
plot(roc.fusion2, col=mycolor[4], lwd=4, add=TRUE)
plot(roc.fusion3, col=mycolor[5], lwd=4, add=TRUE)
plot(roc.fusion4, col=mycolor[6], lwd=4, add=TRUE)
plot(roc.fusion5, col=mycolor[7], lwd=4, add=TRUE)
plot(roc.fusion7, col=mycolor[8], lwd=4, add=TRUE)
legend("bottomright", legend=c( "Frozen Section Pathology","AI Model", "Logic OR Rule",
                               "Logic AND Rule", "Logistic Regression",
                               "Naive Bayes", "Random Forest", "Stacking Ensemble"),
       col=mycolor[1:8],
       lwd=2,
       bg="white",
       box.lty=0)
dev.off()                    

# 3 计算AUC和95%CI----
auc_table <- data.frame(
  Method = c("Frozen Section Pathology", "AI Model", "Logic OR Rule",
             "Logic AND Rule", "Logistic Regression",
             "Naive Bayes", "Random Forest", "Stacking Ensemble"),
  AUC = c(roc.fs$auc,
          roc.ai$auc,
          roc.fusion1$auc,
          roc.fusion2$auc,
          roc.fusion3$auc,
          roc.fusion4$auc,
          roc.fusion5$auc,
          roc.fusion7$auc),
  Lower_CI = c(roc.fs$ci[1],
               roc.ai$ci[1],
               roc.fusion1$ci[1],
               roc.fusion2$ci[1],
               roc.fusion3$ci[1],
               roc.fusion4$ci[1],
               roc.fusion5$ci[1],
               roc.fusion7$ci[1]),
  Upper_CI = c(roc.fs$ci[3],
               roc.ai$ci[3],
               roc.fusion1$ci[3],
               roc.fusion2$ci[3],
               roc.fusion3$ci[3],
               roc.fusion4$ci[3],
               roc.fusion5$ci[3],
               roc.fusion7$ci[3])
)
# 保留三位小数，输出csv: method, AUC (LOWER CI, UPPER CI)在一列中
auc_table <- auc_table %>%
  mutate(AUC = round(AUC, 3),
         Lower_CI = round(Lower_CI, 3),
         Upper_CI = round(Upper_CI, 3))
auc_table$AUC_CI <- paste0(auc_table$AUC, " (", auc_table$Lower_CI, ", ", auc_table$Upper_CI, ")")
auc_table <- auc_table %>%
  select(Method, AUC_CI)
write.csv(auc_table, file = paste0("20260101_AUC_Comparison_", file.suffix, ".csv"),
          row.names = FALSE)

# 4 DeLong test比较AUC----
delong_results <- data.frame(
  Method1 = character(),
  Method2 = character(),
  p_value = numeric()
)
methods <- list(
  "Frozen Section Pathology" = roc.fs,
  "AI Model" = roc.ai,
  "Logic OR Rule" = roc.fusion1,
  "Logic AND Rule" = roc.fusion2,
  "Logistic Regression" = roc.fusion3,
  "Naive Bayes" = roc.fusion4,
  "Random Forest" = roc.fusion5,
  "Stacking Ensemble" = roc.fusion7
)
method_names <- names(methods)
for(i in 1:(length(method_names)-1)){
  for(j in (i+1):length(method_names)){
    test_result <- roc.test(methods[[method_names[i]]], methods[[method_names[j]]], method="delong")
    delong_results <- rbind(delong_results, data.frame(
      Method1 = method_names[i],
      Method2 = method_names[j],
      p_value = test_result$p.value
    ))
  }
}
# 输出8行，8列的csv
delong_matrix <- matrix(NA, nrow=length(method_names), ncol=length(method_names))
rownames(delong_matrix) <- method_names
colnames(delong_matrix) <- method_names
for(i in 1:nrow(delong_results)){
  m1 <- delong_results$Method1[i]
  m2 <- delong_results$Method2[i]
  pval <- delong_results$p_value[i]
  delong_matrix[m1, m2] <- round(p.adjust(pval,method = "BY",8), 3)
  delong_matrix[m2, m1] <- round(p.adjust(pval,method = "BY",8), 3)
}
# 对角线赋值为NA,pval<0.001赋值为"<0.001",pval>=0.999赋值为">0.999"
for(i in 1:length(method_names)){
  delong_matrix[i, i] <- NA
  for(j in 1:length(method_names)){
    if(!is.na(delong_matrix[i, j])){
      if(delong_matrix[i, j] < 0.001){
        delong_matrix[i, j] <- "<0.001"
      } else if(delong_matrix[i, j] >= 0.999){
        delong_matrix[i, j] <- ">0.999"
      }
    }
  }
}
write.csv(delong_matrix, file = paste0("20260101_Delong_Test_Comparison_", file.suffix, ".csv"),
          row.names = TRUE)
