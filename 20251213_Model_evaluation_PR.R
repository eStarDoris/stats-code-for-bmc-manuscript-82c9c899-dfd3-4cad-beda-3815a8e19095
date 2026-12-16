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
data <- import("20260101_Stat_data.xlsx")
names(data)
data$GroundTruth_Class <- as.factor(data$GroundTruth_Class)
summary(data$GroundTruth_Class)
numeric.col.names <- c("AI_Prob","FS_Class", "Fusion_Method1",
                       "Fusion_Method2", "Fusion_Method3_Prob",
                       "Fusion_Method4_Prob", "Fusion_Method5_Prob",
                       "Fusion_Method7_Prob","FS_Prob")
data[,numeric.col.names] <- lapply(data[,numeric.col.names], as.numeric)

display.brewer.pal(12, "Set3")
mycolor <- brewer.pal(12, "Set3")[c(1,3,4,5,6,7,10,12)]
# 2 绘制PR曲线----
library(PRROC)
pr.fs <- pr.curve(scores.class0 = data$FS_Prob[data$GroundTruth_Class == 1],
                  scores.class1 = data$FS_Prob[data$GroundTruth_Class == 0],
                curve = TRUE)
plot(pr.fs)
pr.ai <- pr.curve(scores.class0 = data$AI_Prob[data$GroundTruth_Class == 1],
                  scores.class1 = data$AI_Prob[data$GroundTruth_Class == 0],
                  curve = TRUE)
plot(pr.ai)
pr.fusion1 <- pr.curve(scores.class0 = data$Fusion_Method1[data$GroundTruth_Class == 1],
                        scores.class1 = data$Fusion_Method1[data$GroundTruth_Class == 0],
                        curve = TRUE)
plot(pr.fusion1)
pr.fusion2 <- pr.curve(scores.class0 = data$Fusion_Method2[data$GroundTruth_Class == 1],
                        scores.class1 = data$Fusion_Method2[data$GroundTruth_Class == 0],
                        curve = TRUE)
plot(pr.fusion2)
pr.fusion3 <- pr.curve(scores.class0 = data$Fusion_Method3_Prob[data$GroundTruth_Class == 1],
                        scores.class1 = data$Fusion_Method3_Prob[data$GroundTruth_Class == 0],
                        curve = TRUE)
plot(pr.fusion3)
pr.fusion4 <- pr.curve(scores.class0 = data$Fusion_Method4_Prob[data$GroundTruth_Class == 1],
                        scores.class1 = data$Fusion_Method4_Prob[data$GroundTruth_Class == 0],
                        curve = TRUE)
plot(pr.fusion4)
pr.fusion5 <- pr.curve(scores.class0 = data$Fusion_Method5_Prob[data$GroundTruth_Class == 1],
                        scores.class1 = data$Fusion_Method5_Prob[data$GroundTruth_Class == 0],
                        curve = TRUE)
plot(pr.fusion5)
pr.fusion7 <- pr.curve(scores.class0 = data$Fusion_Method7_Prob[data$GroundTruth_Class == 1],
                        scores.class1 = data$Fusion_Method7_Prob[data$GroundTruth_Class == 0],
                        curve = TRUE)
plot(pr.fusion7)

# 将全部PR曲线绘制在同一图中----
png(filename = paste0("Figure_3b_PR_Comparison_", file.suffix, ".png"),
    width = 2100, height = 2100, res = 300)
plot(pr.fs, col = mycolor[1], lwd = 4, ann = FALSE)
plot(pr.ai, col = mycolor[2], lwd = 4, add = TRUE)
plot(pr.fusion1, col = mycolor[3], lwd = 4, add = TRUE)
plot(pr.fusion2, col = mycolor[4], lwd = 4, add = TRUE)
plot(pr.fusion3, col = mycolor[5], lwd = 4, add = TRUE)
plot(pr.fusion4, col = mycolor[6], lwd = 4, add = TRUE)
plot(pr.fusion5, col = mycolor[7], lwd = 4, add = TRUE)
plot(pr.fusion7, col = mycolor[8], lwd = 4, add = TRUE)
legend("bottomright", legend=c( "Frozen Section Pathology","AI Model", "Logic OR Rule",
                               "Logic AND Rule", "Logistic Regression",
                               "Naive Bayes", "Random Forest", "Stacking Ensemble"),
       col=mycolor[1:8],
       lwd=2,
       bg="white",
       box.lty=0)
title(main = "Precision-Recall Curves", xlab = "Recall", ylab = "Precision")
dev.off()


# 3 计算PR-AUC和95%CI----
pr_table <- data.frame(
  Method = c( "Frozen Section Pathology","AI Model", "Logic OR Rule",
             "Logic AND Rule", "Logistic Regression",
             "Naive Bayes", "Random Forest", "Stacking Ensemble"),
  PR_AUC = c(pr.fs$auc.integral,
             pr.ai$auc.integral,
             pr.fusion1$auc.integral,
             pr.fusion2$auc.integral,
             pr.fusion3$auc.integral,
             pr.fusion4$auc.integral,
             pr.fusion5$auc.integral,
             pr.fusion7$auc.integral),
  LowerCI = c(NA, NA, NA, NA, NA, NA, NA, NA),  # Placeholder for lower CI
  UpperCI = c(NA, NA, NA, NA, NA, NA, NA, NA)   # Placeholder for upper CI
)
print(pr_table)
# 计算95% CI
set.seed(123)  # For reproducibility
n_bootstrap <- 1000
for (i in 1:nrow(pr_table)) {
  method <- pr_table$Method[i]
  scores_pos <- NULL
  scores_neg <- NULL
  
  if (method == "Frozen Section Pathology") {
    scores_pos <- data$FS_Prob[data$GroundTruth_Class == 1]
    scores_neg <- data$FS_Prob[data$GroundTruth_Class == 0]
  } else if (method == "AI Model") {
    scores_pos <- data$AI_Prob[data$GroundTruth_Class == 1]
    scores_neg <- data$AI_Prob[data$GroundTruth_Class == 0]
  } else if (method == "Logic OR Rule") {
    scores_pos <- data$Fusion_Method1[data$GroundTruth_Class == 1]
    scores_neg <- data$Fusion_Method1[data$GroundTruth_Class == 0]
  } else if (method == "Logic AND Rule") {
    scores_pos <- data$Fusion_Method2[data$GroundTruth_Class == 1]
    scores_neg <- data$Fusion_Method2[data$GroundTruth_Class == 0]
  } else if (method == "Logistic Regression") {
    scores_pos <- data$Fusion_Method3_Prob[data$GroundTruth_Class == 1]
    scores_neg <- data$Fusion_Method3_Prob[data$GroundTruth_Class == 0]
  } else if (method == "Naive Bayes") {
    scores_pos <- data$Fusion_Method4_Prob[data$GroundTruth_Class == 1]
    scores_neg <- data$Fusion_Method4_Prob[data$GroundTruth_Class == 0]
  } else if (method == "Random Forest") {
    scores_pos <- data$Fusion_Method5_Prob[data$GroundTruth_Class == 1]
    scores_neg <- data$Fusion_Method5_Prob[data$GroundTruth_Class == 0]
  } else if (method == "Stacking Ensemble") {
    scores_pos <- data$Fusion_Method7_Prob[data$GroundTruth_Class == 1]
    scores_neg <- data$Fusion_Method7_Prob[data$GroundTruth_Class == 0]
  }
  
  pr_auc_bootstrap <- replicate(n_bootstrap, {
    sample_pos <- sample(scores_pos, replace = TRUE)
    sample_neg <- sample(scores_neg, replace = TRUE)
    PRROC::pr.curve(scores.class0 = sample_pos, scores.class1 = sample_neg)$auc.integral
  })
  pr_table$LowerCI[i] <- quantile(pr_auc_bootstrap, 0.025)
  pr_table$UpperCI[i] <- quantile(pr_auc_bootstrap, 0.975)
}

print(pr_table)

# 输出PR-AUC和95%CI表格
# 保留三位小数，输出csv: method, PR (LOWER CI, UPPER CI)在一列中
pr_output <- pr_table %>%
  mutate(PR_AUC = round(PR_AUC, 3),
         LowerCI = round(LowerCI, 3),
         UpperCI = round(UpperCI, 3),
         PR_with_CI = paste0(PR_AUC, " (", LowerCI, ", ", UpperCI, ")")) %>%
  select(Method, PR_with_CI)
pr_output
write.csv(pr_output, file = paste0("20260101_PR_AUC_CI_", file.suffix, ".csv"),
          row.names = FALSE)

# 4 Pairwise comparison of AUPRC----
# 使用bootstrap方法进行成对比较,修改下面的y, p1, p2变量
y <- as.numeric(data$GroundTruth_Class) - 1  # 0/1 
p1 <- data$FS_Prob  # 模型1的预测概率
p2 <- data$AI_Prob  # 模型2的预测概率
p3 <- data$Fusion_Method1  # 模型3的预测概率
p4 <- data$Fusion_Method2  # 模型4的预测概率
p5 <- data$Fusion_Method3_Prob  # 模型5的预测概率
p6 <- data$Fusion_Method4_Prob  # 模型6的预测概率
p7 <- data$Fusion_Method5_Prob  # 模型7的预测概率
p8 <- data$Fusion_Method7_Prob  # 模型8的预测概率

boot_diff <- function(y, p1, p2, B = 1000) {
  library(PRROC)
  boot_diff <- replicate(B, {
    idx <- sample(seq_along(y), replace = TRUE)
    
    pr1 <- pr.curve(scores.class0 = p1[idx][y[idx] == 1],
                    scores.class1 = p1[idx][y[idx] == 0],
                    curve = FALSE)$auc.integral
    
    pr2 <- pr.curve(scores.class0 = p2[idx][y[idx] == 1],
                    scores.class1 = p2[idx][y[idx] == 0],
                    curve = FALSE)$auc.integral
    
    pr1 - pr2
  })
  
  # 双侧 p 值
  p_value <- 2 * min(mean(boot_diff <= 0),
                     mean(boot_diff >= 0))
  return(p_value)
}

# 计算成对比较的 p 值
p_values <- matrix(NA, nrow = 8, ncol = 8)
model_names <- c("FS", "AI", "Fusion1", "Fusion2", "Fusion3", "Fusion4", "Fusion5", "Fusion7")
for (i in 1:8) {
  for (j in 1:8) {
    if (i != j) {
      p_values[i, j] <- 2*min(
        mean(boot_diff(y, get(paste0("p", i)), get(paste0("p", j))) <= 0),
        mean(boot_diff(y, get(paste0("p", i)), get(paste0("p", j))) >= 0)
      )

    }
  }
}
colnames(p_values) <- model_names
rownames(p_values) <- model_names
p_values_df <- as.data.frame(p_values)
print(p_values_df)
write.csv(p_values_df, file = paste0("20251213_PR_AUC_Pairwise_Comparison_Pvalues_", file.suffix, ".csv"),
          row.names = TRUE)
            