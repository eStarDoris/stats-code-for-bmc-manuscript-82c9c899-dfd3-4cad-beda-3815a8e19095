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
# data <- import("20251213_Stat_data.xlsx")
data <- import("20260101_Stat_data.xlsx")
names(data)
data$FS_Class <- ifelse(data$FS_Class < 0.5, "0","1")
factor.col.names <- c("GroundTruth_Class","AI_Class","FS_Class","Fusion_Method1",
                      "Fusion_Method2","Fusion_Method3","Fusion_Method4", "Fusion_Method5",
                      "Fusion_Method7")
data[,factor.col.names] <- lapply(data[,factor.col.names], as.factor)
names(data)[c(17,18,20,23,24,26,28,30,32)] <- c("Ground Truth", "AI Model", "Frozen Section Pathology",
                                      "Logic OR RULE","Logic AND RULE",
                                      "Logistic Regression","Naive Bayes","Random Forest",
                                      "Stacking Ensemble")
skim(data)
# 2 计算"AI_Class","FS_Class","Fusion_Method1"-"Fusion_Method7"的混淆矩阵，并比较----

library(caret)
evaluation_metrics <- function(true_labels, predicted_labels) {
  cm <- confusionMatrix(predicted_labels, true_labels, positive = "1")
  accuracy <- cm$overall['Accuracy']
  sensitivity <- cm$byClass['Sensitivity']
  specificity <- cm$byClass['Specificity']
  ppv <- cm$byClass['Pos Pred Value']
  npv <- cm$byClass['Neg Pred Value']
  f1 <- cm$byClass['F1']
  
  return(data.frame(Accuracy = accuracy,
                    Sensitivity = sensitivity,
                    Specificity = specificity,
                    PPV = ppv,
                    NPV = npv,
                    F1_Score = f1))
}
results <- data.frame(Method = character(),
                      Accuracy = numeric(),
                      Sensitivity = numeric(),
                      Specificity = numeric(),
                      PPV = numeric(),
                      NPV = numeric(),
                      F1_Score = numeric(),
                      stringsAsFactors = FALSE)
methods <- c("Frozen Section Pathology","AI Model", 
             "Logic OR RULE","Logic AND RULE",
             "Logistic Regression","Naive Bayes","Random Forest",
             "Stacking Ensemble")
for (method in methods) {
  metrics <- evaluation_metrics(data$`Ground Truth`, data[[method]])
  metrics$Method <- method
  results <- rbind(results, metrics)
}
print(results)
# export(results, paste0("20251213_Model_evaluation_", file.suffix, ".xlsx"))

# 3 计算每个指标的95% 置信区间----
library(binom)
ci_results <- data.frame(Method = character(),
                         Metric = character(),
                         Estimate = numeric(),
                         Lower_CI = numeric(),
                         Upper_CI = numeric(),
                         stringsAsFactors = FALSE)
for (method in methods) {
  cm <- confusionMatrix(data[[method]], data$`Ground Truth`, positive = "1")
    tp <- cm$table[2,2]
    tn <- cm$table[1,1]
    fp <- cm$table[2,1]
    fn <- cm$table[1,2] 
    total <- tp + tn + fp + fn
    # Accuracy CI
    acc_ci <- binom.confint(tp + tn, total, method = "wilson")
    ci_results <- rbind(ci_results, data.frame(Method = method,
                                                 Metric = "Accuracy",
                                                 Estimate = acc_ci$mean,
                                                 Lower_CI = acc_ci$lower,
                                                 Upper_CI = acc_ci$upper))
    # Sensitivity CI
    sens_ci <- binom.confint(tp, tp + fn, method = "wilson")
    ci_results <- rbind(ci_results, data.frame(Method = method,
                                                 Metric = "Sensitivity",
                                                 Estimate = sens_ci$mean,
                                                 Lower_CI = sens_ci$lower,
                                                 Upper_CI = sens_ci$upper))
    # Specificity CI
    spec_ci <- binom.confint(tn, tn + fp, method = "wilson")
    ci_results <- rbind(ci_results, data.frame(Method = method,
                                                 Metric = "Specificity",
                                                 Estimate = spec_ci$mean,
                                                 Lower_CI = spec_ci$lower,
                                                 Upper_CI = spec_ci$upper))
    # PPV CI
    ppv_ci <- binom.confint(tp, tp + fp, method = "wilson")
    ci_results <- rbind(ci_results, data.frame(Method = method,
                                                 Metric = "PPV",
                                                 Estimate = ppv_ci$mean,
                                                 Lower_CI = ppv_ci$lower,
                                                 Upper_CI = ppv_ci$upper))
    # NPV CI
    npv_ci <- binom.confint(tn, tn + fn, method = "wilson")
    ci_results <- rbind(ci_results, data.frame(Method = method,
                                                 Metric = "NPV",
                                                 Estimate = npv_ci$mean,
                                                 Lower_CI = npv_ci$lower,
                                                 Upper_CI = npv_ci$upper))
    }

print(ci_results)

# 4 Export 95% CI results----
# 每个Method输出一行，顺序：Acc,Sen,Spec,PPV,NPV,F1,及其对应的95% CI: metric (upper, lower),保留3位小数 
# 例如：AI_Class, Acc (upper, lower), Sen (upper, lower), Spe (upper, lower), PPV (upper, lower), NPV(Acc (upper, lower), F1 (upper, lower) 
library(boot)
ci_summary <- data.frame(Method = character(),
                         Accuracy = character(),
                         Sensitivity = character(),
                         Specificity = character(),
                         PPV = character(),
                         NPV = character(),
                         stringsAsFactors = FALSE)
for (method in methods) {
  acc_row <- ci_results %>% filter(Method == method & Metric == "Accuracy")
    sen_row <- ci_results %>% filter(Method == method & Metric == "Sensitivity")
    spec_row <- ci_results %>% filter(Method == method & Metric == "Specificity")
    ppv_row <- ci_results %>% filter(Method == method & Metric == "PPV")
    npv_row <- ci_results %>% filter(Method == method & Metric == "NPV")
    acc_ci <- sprintf("%.3f (%.3f, %.3f)", acc_row$Estimate, acc_row$Lower_CI, acc_row$Upper_CI)
    sen_ci <- sprintf("%.3f (%.3f, %.3f)", sen_row$Estimate, sen_row$Lower_CI, sen_row$Upper_CI)
    spec_ci <- sprintf("%.3f (%.3f, %.3f)", spec_row$Estimate, spec_row$Lower_CI, spec_row$Upper_CI)
    ppv_ci <- sprintf("%.3f (%.3f, %.3f)", ppv_row$Estimate, ppv_row$Lower_CI, ppv_row$Upper_CI)
    npv_ci <- sprintf("%.3f (%.3f, %.3f)", npv_row$Estimate, npv_row$Lower_CI, npv_row$Upper_CI)
    ci_summary <- rbind(ci_summary, data.frame(Method = method,
                                                  Accuracy = acc_ci,
                                                  Sensitivity = sen_ci,
                                                  Specificity = spec_ci,
                                                  PPV = ppv_ci,
                                                  NPV = npv_ci
                                                  ))
}
print(ci_summary)
export(ci_summary, paste0("20260101_Model_evaluation_CI_", file.suffix, ".xlsx"))

# 5 使用chisq.test比较各种指标差异----
## 5.1 比较所有方法ACC的差异，并进一步两两比较，使用Bonferroni校正----
acc_table <- matrix(nrow = length(methods), ncol = 2)
for (i in 1:length(methods)) {
  method <- methods[i]
  cm <- confusionMatrix(data[[method]], data$`Ground Truth`, positive = "1")
  tp <- cm$table[2,2]
  tn <- cm$table[1,1]
  fp <- cm$table[1,2]
  fn <- cm$table[2,1]
  acc_table[i, ] <- c(tp + tn, fp + fn)
}
rownames(acc_table) <- methods
colnames(acc_table) <- c("Correct", "Incorrect")
acc_chisq <- chisq.test(acc_table)
print(acc_chisq)
# 两两比较
pairwise_acc_pvalues <- matrix(NA, nrow = length(methods), ncol = length(methods))
rownames(pairwise_acc_pvalues) <- methods
colnames(pairwise_acc_pvalues) <- methods
for (i in 1:(length(methods))) {
  for (j in 1:length(methods)) {
    method1 <- methods[i]
    method2 <- methods[j]
    cm1 <- confusionMatrix(data[[method1]], data$`Ground Truth`, positive = "1")
    cm2 <- confusionMatrix(data[[method2]], data$`Ground Truth`, positive = "1")
    tp1 <- cm1$table[2,2]
    tn1 <- cm1$table[1,1]
    fp1 <- cm1$table[1,2]
    fn1 <- cm1$table[2,1]
    tp2 <- cm2$table[2,2]
    tn2 <- cm2$table[1,1]
    fp2 <- cm2$table[1,2]
    fn2 <- cm2$table[2,1]
    pair_table <- matrix(c(tp1 + tn1, fp1 + fn1,
                           tp2 + tn2, fp2 + fn2), nrow = 2, byrow = TRUE)
    colnames(pair_table) <- c("Correct", "Incorrect")
    rownames(pair_table) <- c(method1, method2)
    pair_chisq <- chisq.test(pair_table)
    pairwise_acc_pvalues[i, j] <- pair_chisq$p.value
  }
}
print(pairwise_acc_pvalues)
# Adjust p-values using Bonferroni correction，输出矩阵
pairwise_acc_pvalues[lower.tri(pairwise_acc_pvalues)] <- t(pairwise_acc_pvalues)[lower.tri(pairwise_acc_pvalues)]
pairwise_acc_pvalues_adj <- p.adjust(as.vector(na.omit(as.vector(pairwise_acc_pvalues))), method = "bonferroni")
pairwise_acc_pvalues_adj_matrix <- matrix(NA, nrow = length(methods), ncol = length(methods))
rownames(pairwise_acc_pvalues_adj_matrix) <- methods
colnames(pairwise_acc_pvalues_adj_matrix) <- methods
k <- 1
for (i in 1:(length(methods))) {
  for (j in 1:length(methods)) {
    pairwise_acc_pvalues_adj_matrix[i, j] <- round(pairwise_acc_pvalues_adj[k], 3)
    k <- k + 1
  }
}
print(pairwise_acc_pvalues_adj_matrix)
# 对角线赋值为NA,pval<0.001赋值为"<0.001",pval>=0.999赋值为">0.999"
for(i in 1:nrow(pairwise_acc_pvalues_adj_matrix)) {
  for (j in 1:ncol(pairwise_acc_pvalues_adj_matrix)) {
    if (i == j) {
      pairwise_acc_pvalues_adj_matrix[i, j] <- "NA"
    }else if(pairwise_acc_pvalues_adj_matrix[i, j] < 0.001) {
      pairwise_acc_pvalues_adj_matrix[i, j] <- "<0.001"
    } else if (pairwise_acc_pvalues_adj_matrix[i, j] >= 0.999) {
      pairwise_acc_pvalues_adj_matrix[i, j] <- ">0.999"
    } 
  }
}
print(pairwise_acc_pvalues_adj_matrix)

# export(as.data.frame(pairwise_acc_pvalues_adj_matrix), 
#        paste0("20251213_Model_evaluation_pairwise_ACC_pvalues_", file.suffix, ".xlsx"))

## 5.2 计算SEN的差异并两两比较----
sen_table <- matrix(nrow = length(methods), ncol = 2)
for (i in 1:length(methods)) {
  method <- methods[i]
  cm <- confusionMatrix(data[[method]], data$`Ground Truth`, positive = "1")
  tp <- cm$table[2,2]
  fn <- cm$table[2,1]
  sen_table[i, ] <- c(tp, fn)
}
rownames(sen_table) <- methods
colnames(sen_table) <- c("TP", "FN")
sen_chisq <- chisq.test(sen_table)
print(sen_chisq)
# 两两比较
pairwise_sen_pvalues <- matrix(NA, nrow = length(methods), ncol = length(methods))
rownames(pairwise_sen_pvalues) <- methods
colnames(pairwise_sen_pvalues) <- methods
for (i in 1:(length(methods))) {
  for (j in 1:length(methods)) {
    method1 <- methods[i]
    method2 <- methods[j]
    cm1 <- confusionMatrix(data[[method1]], data$`Ground Truth`, positive = "1")
    cm2 <- confusionMatrix(data[[method2]], data$`Ground Truth`, positive = "1")
    tp1 <- cm1$table[2,2]
    fn1 <- cm1$table[2,1]
    tp2 <- cm2$table[2,2]
    fn2 <- cm2$table[2,1]
    pair_table <- matrix(c(tp1, fn1,
                           tp2, fn2), nrow = 2, byrow = TRUE)
    colnames(pair_table) <- c("TP", "FN")
    rownames(pair_table) <- c(method1, method2)
    pair_chisq <- chisq.test(pair_table)
    pairwise_sen_pvalues[i, j] <- pair_chisq$p.value
  }
}
print(pairwise_sen_pvalues)
# Adjust p-values using Bonferroni correction
pairwise_sen_pvalues[lower.tri(pairwise_sen_pvalues)] <- t(pairwise_sen_pvalues)[lower.tri(pairwise_sen_pvalues)]
pairwise_sen_pvalues_adj <- p.adjust(as.vector(na.omit(as.vector(pairwise_sen_pvalues))), method = "bonferroni")
pairwise_sen_pvalues_adj_matrix <- matrix(NA, nrow = length(methods), ncol = length(methods))
rownames(pairwise_sen_pvalues_adj_matrix) <- methods 
colnames(pairwise_sen_pvalues_adj_matrix) <- methods
k <- 1
for (i in 1:(length(methods))) {
  for (j in 1:length(methods)) {
    pairwise_sen_pvalues_adj_matrix[i, j] <- round(pairwise_sen_pvalues_adj[k], 3)
    k <- k + 1
  }
}
print(pairwise_sen_pvalues_adj_matrix)
# 对角线赋值为NA,pval<0.001赋值为"<0.001",pval>=0.999赋值为">0.999"
pairwise_sen_pvalues_adj_matrix_formatted <- matrix(NA, nrow = nrow(pairwise_sen_pvalues_adj_matrix), ncol = ncol(pairwise_sen_pvalues_adj_matrix))
rownames(pairwise_sen_pvalues_adj_matrix_formatted) <- rownames(pairwise_sen_pvalues_adj_matrix)
colnames(pairwise_sen_pvalues_adj_matrix_formatted) <- colnames(pairwise_sen_pvalues_adj_matrix)
for (i in 1:nrow(pairwise_sen_pvalues_adj_matrix)) {
  for (j in 1:ncol(pairwise_sen_pvalues_adj_matrix)) {
    p_value <- pairwise_sen_pvalues_adj_matrix[i, j]
    if (i == j) {
      pairwise_sen_pvalues_adj_matrix_formatted[i, j] <- "NA"
    } else if (p_value < 0.001) {
      pairwise_sen_pvalues_adj_matrix_formatted[i, j] <- "<0.001"
    } else if (p_value > 0.999) {
      pairwise_sen_pvalues_adj_matrix_formatted[i, j] <- ">0.999"
    } else {
      pairwise_sen_pvalues_adj_matrix_formatted[i, j] <- sprintf("%.3f", p_value)
    }
  }
} 
print(pairwise_sen_pvalues_adj_matrix_formatted)
export(as.data.frame(pairwise_sen_pvalues_adj_matrix_formatted), 
       paste0("20251213_Model_evaluation_pairwise_SEN_pvalues_", file.suffix, ".xlsx"))
## 5.3 计算SPEC的差异并两两比较----
spec_table <- matrix(nrow = length(methods), ncol = 2)
for (i in 1:length(methods)) {
  method <- methods[i]
  cm <- confusionMatrix(data[[method]], data$`Ground Truth`, positive = "1")
  tn <- cm$table[1,1]
  fp <- cm$table[1,2]
  spec_table[i, ] <- c(tn, fp)
}
rownames(spec_table) <- methods
colnames(spec_table) <- c("TN", "FP")
spec_chisq <- chisq.test(spec_table)
print(spec_chisq)
# 两两比较
pairwise_spec_pvalues <- matrix(NA, nrow = length(methods), ncol = length(methods))
rownames(pairwise_spec_pvalues) <- methods
colnames(pairwise_spec_pvalues) <- methods
for (i in 1:(length(methods))) {
  for (j in 1:length(methods)) {
    method1 <- methods[i]
    method2 <- methods[j]
    cm1 <- confusionMatrix(data[[method1]], data$GroundTruth_Class, positive = "1")
    cm2 <- confusionMatrix(data[[method2]], data$GroundTruth_Class, positive = "1")
    tn1 <- cm1$table[1,1]
    fp1 <- cm1$table[1,2]
    tn2 <- cm2$table[1,1]
    fp2 <- cm2$table[1,2]
    pair_table <- matrix(c(tn1, fp1,
                           tn2, fp2), nrow = 2, byrow = TRUE)
    colnames(pair_table) <- c("TN", "FP")
    rownames(pair_table) <- c(method1, method2)
    pair_chisq <- chisq.test(pair_table)
    pairwise_spec_pvalues[i, j] <- pair_chisq$p.value
  }
}
print(pairwise_spec_pvalues)
# Adjust p-values using Bonferroni correction
pairwise_spec_pvalues[lower.tri(pairwise_spec_pvalues)] <- t(pairwise_spec_pvalues)[lower.tri(pairwise_spec_pvalues)]
# 逐中判断判断pairwise_spec_pvalues中是否有NA值，是的话，将其替换为-1，再进行调整
if (any(is.na(pairwise_spec_pvalues))) {
  pairwise_spec_pvalues[is.na(pairwise_spec_pvalues)] <- -1
}
pairwise_spec_pvalues_adj <- p.adjust(as.vector(pairwise_spec_pvalues), method = "bonferroni")
pairwise_spec_pvalues_adj_matrix <- matrix(NA, nrow = length(methods), ncol = length(methods))
rownames(pairwise_spec_pvalues_adj_matrix) <- methods 
colnames(pairwise_spec_pvalues_adj_matrix) <- methods
k <- 1
for (i in 1:(length(methods))) {
  for (j in 1:length(methods)) {
    pairwise_spec_pvalues_adj_matrix[i, j] <- round(pairwise_spec_pvalues_adj[k], 3)
    k <- k + 1
  }
}
print(pairwise_spec_pvalues_adj_matrix)
# 输出的csv中，保留3位小数；如果值=0，则显示为"<0.000"
pairwise_spec_pvalues_adj_matrix_formatted <- matrix(NA, nrow = nrow(pairwise_spec_pvalues_adj_matrix), ncol = ncol(pairwise_spec_pvalues_adj_matrix))
rownames(pairwise_spec_pvalues_adj_matrix_formatted) <- rownames(pairwise_spec_pvalues_adj_matrix)
colnames(pairwise_spec_pvalues_adj_matrix_formatted) <- colnames(pairwise_spec_pvalues_adj_matrix)
for (i in 1:nrow(pairwise_spec_pvalues_adj_matrix)) {
  for (j in 1:ncol(pairwise_spec_pvalues_adj_matrix)) {
    p_value <- pairwise_spec_pvalues_adj_matrix[i, j]
    if (!is.na(p_value)) {
      if (p_value < 0) {
        pairwise_spec_pvalues_adj_matrix_formatted[i, j] <- "NA"
      } else {
        if (p_value < 0.0005) {
          pairwise_spec_pvalues_adj_matrix_formatted[i, j] <- "<0.001"
          } else {
            if (p_value > 0.999) {
              pairwise_spec_pvalues_adj_matrix_formatted[i, j] <- ">0.999"
              } else {
                pairwise_spec_pvalues_adj_matrix_formatted[i, j] <- sprintf("%.3f", p_value)
              }
        }
      }
    }
  }
}
print(pairwise_spec_pvalues_adj_matrix_formatted)
# export(as.data.frame(pairwise_spec_pvalues_adj_matrix_formatted), 
#        paste0("20251213_Model_evaluation_pairwise_SPEC_pvalues_", file.suffix, ".xlsx"))
## 5.4 计算PPV的差异并两两比较----
ppv_table <- matrix(nrow = length(methods), ncol = 2)
for (i in 1:length(methods)) {
  method <- methods[i]
  cm <- confusionMatrix(data[[method]], data$GroundTruth_Class, positive = "1")
  tp <- cm$table[2,2]
  fp <- cm$table[1,2]
  ppv_table[i, ] <- c(tp, fp)
}
rownames(ppv_table) <- methods
colnames(ppv_table) <- c("TP", "FP")
ppv_chisq <- chisq.test(ppv_table)
print(ppv_chisq)
# 两两比较
pairwise_ppv_pvalues <- matrix(NA, nrow = length(methods), ncol = length(methods))
rownames(pairwise_ppv_pvalues) <- methods
colnames(pairwise_ppv_pvalues) <- methods
for (i in 1:(length(methods))) {
  for (j in 1:length(methods)) {
    method1 <- methods[i]
    method2 <- methods[j]
    cm1 <- confusionMatrix(data[[method1]], data$GroundTruth_Class, positive = "1")
    cm2 <- confusionMatrix(data[[method2]], data$GroundTruth_Class, positive = "1")
    tp1 <- cm1$table[2,2]
    fp1 <- cm1$table[1,2]
    tp2 <- cm2$table[2,2]
    fp2 <- cm2$table[1,2]
    pair_table <- matrix(c(tp1, fp1,
                           tp2, fp2), nrow = 2, byrow = TRUE)
    colnames(pair_table) <- c("TP", "FP")
    rownames(pair_table) <- c(method1, method2)
    pair_chisq <- chisq.test(pair_table)
    pairwise_ppv_pvalues[i, j] <- pair_chisq$p.value
  }
}
print(pairwise_ppv_pvalues)
# Adjust p-values using Bonferroni correction
pairwise_ppv_pvalues[lower.tri(pairwise_ppv_pvalues)] <- t(pairwise_ppv_pvalues)[lower.tri(pairwise_ppv_pvalues)]
# 逐中判断判断pairwise_spec_pvalues中是否有NA值，是的话，将其替换为-1，再进行调整
if (any(is.na(pairwise_ppv_pvalues))) {
  pairwise_ppv_pvalues[is.na(pairwise_ppv_pvalues)] <- -1
}
pairwise_ppv_pvalues_adj <- p.adjust(as.vector(pairwise_ppv_pvalues), method = "bonferroni")
pairwise_ppv_pvalues_adj_matrix <- matrix(NA, nrow = length(methods), ncol = length(methods))
rownames(pairwise_ppv_pvalues_adj_matrix) <- methods
colnames(pairwise_ppv_pvalues_adj_matrix) <- methods
k <- 1
for (i in 1:(length(methods))) {
  for (j in 1:length(methods)) {
    pairwise_ppv_pvalues_adj_matrix[i, j] <- round(pairwise_ppv_pvalues_adj[k],3)
    k <- k + 1
  }
}

print(pairwise_ppv_pvalues_adj_matrix)
# 输出的csv中，保留3位小数；如果值=1，则显示为">0.999"；如果值=0，则显示为"<0.001"
pairwise_ppv_pvalues_adj_matrix_formatted <- matrix(NA, nrow = nrow(pairwise_ppv_pvalues_adj_matrix), ncol = ncol(pairwise_ppv_pvalues_adj_matrix))
rownames(pairwise_ppv_pvalues_adj_matrix_formatted) <- rownames(pairwise_ppv_pvalues_adj_matrix)
colnames(pairwise_ppv_pvalues_adj_matrix_formatted) <- colnames(pairwise_ppv_pvalues_adj_matrix)
for (i in 1:nrow(pairwise_ppv_pvalues_adj_matrix)) {
  for (j in 1:ncol(pairwise_ppv_pvalues_adj_matrix)) {
    p_value <- pairwise_ppv_pvalues_adj_matrix[i, j]
    if (!is.na(p_value)) {
      if (p_value < 0) {
        pairwise_spec_pvalues_adj_matrix_formatted[i, j] <- "NA"
      } else {
        if (p_value < 0.001) {
          pairwise_ppv_pvalues_adj_matrix_formatted[i, j] <- "<0.001"
          } else {
            if (p_value > 0.999) {
              pairwise_ppv_pvalues_adj_matrix_formatted[i, j] <- ">0.999"
              } else {
                pairwise_ppv_pvalues_adj_matrix_formatted[i, j] <- sprintf("%.3f", p_value)
              }
        }
      }
    }
  }
}
print(pairwise_ppv_pvalues_adj_matrix_formatted)
export(as.data.frame(pairwise_ppv_pvalues_adj_matrix_formatted), 
       paste0("20251213_Model_evaluation_pairwise_PPV_pvalues_", file.suffix, ".xlsx"))
## 5.5 计算NPV的差异并两两比较----
npv_table <- matrix(nrow = length(methods), ncol = 2)
for (i in 1:length(methods)) {
  method <- methods[i]
  cm <- confusionMatrix(data[[method]], data$GroundTruth_Class, positive = "1")
  tn <- cm$table[1,1]
  fn <- cm$table[2,1]
  npv_table[i, ] <- c(tn, fn)
}
rownames(npv_table) <- methods
colnames(npv_table) <- c("TN", "FN")
npv_chisq <- chisq.test(npv_table)
print(npv_chisq)
# 两两比较
pairwise_npv_pvalues <- matrix(NA, nrow = length(methods), ncol = length(methods))
rownames(pairwise_npv_pvalues) <- methods
colnames(pairwise_npv_pvalues) <- methods
for (i in 1:(length(methods))) {
  for (j in 1:length(methods)) {
    method1 <- methods[i]
    method2 <- methods[j]
    cm1 <- confusionMatrix(data[[method1]], data$GroundTruth_Class, positive = "1")
    cm2 <- confusionMatrix(data[[method2]], data$GroundTruth_Class, positive = "1")
    tn1 <- cm1$table[1,1]
    fn1 <- cm1$table[2,1]
    tn2 <- cm2$table[1,1]
    fn2 <- cm2$table[2,1]
    pair_table <- matrix(c(tn1, fn1,
                           tn2, fn2), nrow = 2, byrow = TRUE)
    colnames(pair_table) <- c("TN", "FN")
    rownames(pair_table) <- c(method1, method2)
    pair_chisq <- chisq.test(pair_table)
    pairwise_npv_pvalues[i, j] <- pair_chisq$p.value
  }
}
print(pairwise_npv_pvalues)
# Adjust p-values using Bonferroni correction
pairwise_npv_pvalues[lower.tri(pairwise_npv_pvalues)] <- t(pairwise_npv_pvalues)[lower.tri(pairwise_npv_pvalues)]
pairwise_npv_pvalues_adj <- p.adjust(as.vector(na.omit(as.vector(pairwise_npv_pvalues))), method = "bonferroni")
pairwise_npv_pvalues_adj_matrix <- matrix(NA, nrow = length(methods), ncol = length(methods))
rownames(pairwise_npv_pvalues_adj_matrix) <- methods
colnames(pairwise_npv_pvalues_adj_matrix) <- methods
k <- 1
for (i in 1:(length(methods))) {
  for (j in 1:length(methods)) {
    pairwise_npv_pvalues_adj_matrix[i, j] <- pairwise_npv_pvalues_adj[k]
    k <- k + 1
  }
}
print(pairwise_npv_pvalues_adj_matrix)
# 输出的csv中，保留3位小数；如果值=1，则显示为">0.999"；如果值=0，则显示为"<0.001"
pairwise_npv_pvalues_adj_matrix_formatted <- matrix(NA, nrow = nrow(pairwise_npv_pvalues_adj_matrix), ncol = ncol(pairwise_npv_pvalues_adj_matrix))
rownames(pairwise_npv_pvalues_adj_matrix_formatted) <- rownames(pairwise_npv_pvalues_adj_matrix)
colnames(pairwise_npv_pvalues_adj_matrix_formatted) <- colnames(pairwise_npv_pvalues_adj_matrix)
for (i in 1:nrow(pairwise_npv_pvalues_adj_matrix)) {
  for (j in 1:ncol(pairwise_npv_pvalues_adj_matrix)) {
    p_value <- pairwise_npv_pvalues_adj_matrix[i, j]
    if (!is.na(p_value)) {
      if (p_value < 0.001) {
        pairwise_npv_pvalues_adj_matrix_formatted[i, j] <- "<0.001"
      } else {
        if (p_value > 0.999) {
          pairwise_npv_pvalues_adj_matrix_formatted[i, j] <- ">0.999"
        } else {
          pairwise_npv_pvalues_adj_matrix_formatted[i, j] <- sprintf("%.3f", p_value)
        }
      }
    }
  }
}
print(pairwise_npv_pvalues_adj_matrix_formatted)
# export(as.data.frame(pairwise_npv_pvalues_adj_matrix_formatted), 
#        paste0("20251213_Model_evaluation_pairwise_NPV_pvalues_", file.suffix, ".xlsx"))

# 6 绘制森林图，显示各方法的所有评价指标----
# 分成多个facet_grid绘制（auroc,auprc,accuracy,sensitivity, specificity, PPV, NPV）及其95% CI----
mycolor <- brewer.pal(12, "Set3")[c(1,3,4,5,6,7,10,12)]
summary(ci_results$Method)
ci_results$Method <- factor(ci_results$Method,
                            levels = c("Frozen Section Pathology","AI Model", 
                                       "Logic OR RULE","Logic AND RULE",
                                       "Logistic Regression","Naive Bayes","Random Forest",
                                       "Stacking Ensemble"))
acc <- ggplot(ci_results %>% filter(Metric == "Accuracy"), 
              aes(x = Method, y = Estimate)) +
  geom_point(col = mycolor[1:8]) +
  geom_errorbar(aes(ymin = Lower_CI, ymax = Upper_CI), width = 0.2,
                col = mycolor[1:8]) +
  coord_flip() +
  ylim(0,1) +
  labs(title = "Accuracy", y = "", x = "") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
print(acc)

sen <- ggplot(ci_results %>% filter(Metric == "Sensitivity"), 
              aes(x = Method, y = Estimate)) +
  geom_point(col = mycolor[1:8]) +
  geom_errorbar(aes(ymin = Lower_CI, ymax = Upper_CI), width = 0.2,
                col = mycolor[1:8]) +
  scale_x_discrete(labels = NULL) +
  coord_flip() +
  ylim(0,1) +
  labs(title = "Sensitivity", y = "", x = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5))
print(sen)

spec <- ggplot(ci_results %>% filter(Metric == "Specificity"), 
               aes(x = Method, y = Estimate)) +
  geom_point(col = mycolor[1:8]) +
  geom_errorbar(aes(ymin = Lower_CI, ymax = Upper_CI), width = 0.2,
                col = mycolor[1:8]) +
  scale_x_discrete(labels = NULL) +
  coord_flip() +
  ylim(0,1) +
  labs(title = "Specificity", y = "", x = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5))
print(spec)

ppv <- ggplot(ci_results %>% filter(Metric == "PPV"), 
              aes(x = Method, y = Estimate)) +
  geom_point(col = mycolor[1:8]) +
  geom_errorbar(aes(ymin = Lower_CI, ymax = Upper_CI), width = 0.2,
                col = mycolor[1:8]) +
  scale_x_discrete(labels = NULL) +
  coord_flip() +
  ylim(0,1) +
  labs(title = "PPV", y = "", x = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5))
print(ppv)

npv <- ggplot(ci_results %>% filter(Metric == "NPV"), 
              aes(x = Method, y = Estimate)) +
  geom_point(col = mycolor[1:8]) +
  geom_errorbar(aes(ymin = Lower_CI, ymax = Upper_CI), width = 0.2,
                col = mycolor[1:8]) +
  scale_x_discrete(labels = NULL) +
  coord_flip() +
  ylim(0,1) +
  labs(title = "NPV", y = "", x = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5))
print(npv)


#将各图拼接在一起----
library(gridExtra)
forest_plot <- grid.arrange(acc, sen, spec, ppv, npv, nrow = 1,
                            widths = c(1.6,1,1,1,1))
ggsave(paste0("Figure_3c_Model_evaluation_Forest_plot_", file.suffix, ".png"), forest_plot, 
       width = 30, 
       height = 8, 
       units = "cm",
       dpi = 600)

