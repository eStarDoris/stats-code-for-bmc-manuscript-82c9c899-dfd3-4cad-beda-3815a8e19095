# ============================================================
# Patient-level nested stacking with ridge logistic meta-learner
# ============================================================

# Required columns in the input data.frame `data`:
# patient_id         Patient identifier; all nodules from one patient stay together
# GroundTruth_Class  Reference outcome: 0 = non-IAC, 1 = IAC
# AI_Prob           Pretrained AI probability
# FS_Class          FS category (categorical)
# Logical_OR        Predefined OR rule: 0/1
# Logical_AND       Predefined AND rule: 0/1

# Example:
# data <- read.csv("your_data.csv")
# data$patient_id <- as.character(data$patient_id)
# data$GroundTruth_Class <- as.integer(data$GroundTruth_Class)
# data$FS_Class <- factor(data$FS_Class)
# data$Logical_OR <- as.integer(data$Logical_OR)
# data$Logical_AND <- as.integer(data$Logical_AND)

# Install once if needed:
# install.packages(c("caret", "randomForest", "e1071", "glmnet",
#                    "pROC", "PRROC", "fastshap", "shapviz"))

library(caret)
library(randomForest)
library(e1071)
library(glmnet)
library(pROC)
library(PRROC)
library(fastshap)
library(shapviz)

set.seed(42)
output_dir <- "results"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------
# 1. Input checks and model formula
# ------------------------------------------------------------

required_columns <- c(
  "patient_id", "GroundTruth_Class", "AI_Prob", "FS_Class",
  "Logical_OR", "Logical_AND"
)
stopifnot(all(required_columns %in% colnames(data)))
stopifnot(all(data$GroundTruth_Class %in% c(0, 1)))
stopifnot(!anyNA(data[, required_columns]))

data$patient_id <- as.character(data$patient_id)
data$FS_Class <- factor(data$FS_Class)

base_formula <- GroundTruth_Class ~ AI_Prob + FS_Class
meta_formula <- ~ AI_Prob + FS_Class + Logical_OR + Logical_AND +
  LR_Prob + Bayes_Prob + RF_Prob

# ------------------------------------------------------------
# 2. Patient-level fold construction
# ------------------------------------------------------------

make_patient_folds <- function(df, k = 5, seed = 42) {
  patient_table <- data.frame(
    patient_id = unique(df$patient_id),
    stringsAsFactors = FALSE
  )
  patient_table$patient_event <- vapply(
    patient_table$patient_id,
    function(id) as.integer(any(df$GroundTruth_Class[df$patient_id == id] == 1)),
    integer(1)
  )

  set.seed(seed)
  fold_id <- caret::createFolds(
    factor(patient_table$patient_event),
    k = k,
    list = FALSE
  )
  patient_table$fold <- as.integer(fold_id)

  fold_vector <- patient_table$fold[
    match(df$patient_id, patient_table$patient_id)
  ]
  return(fold_vector)
}

# ------------------------------------------------------------
# 3. Base-model fitting and prediction
# ------------------------------------------------------------

fit_base_models <- function(train_df, seed = 42) {
  train_df$GroundTruth_Class <- factor(
    train_df$GroundTruth_Class,
    levels = c(0, 1)
  )

  lr_model <- glm(
    base_formula,
    data = train_df,
    family = binomial()
  )

  nb_model <- e1071::naiveBayes(
    base_formula,
    data = train_df,
    laplace = 0
  )

  set.seed(seed)
  rf_model <- randomForest::randomForest(
    base_formula,
    data = train_df,
    ntree = 500,
    mtry = max(1, floor(sqrt(2))),
    replace = TRUE,
    sampsize = nrow(train_df),
    nodesize = 5,
    maxnodes = 20,
    classwt = NULL
  )

  list(lr = lr_model, nb = nb_model, rf = rf_model)
}

predict_base_models <- function(models, new_df) {
  lr_prob <- as.numeric(
    predict(models$lr, newdata = new_df, type = "response")
  )

  nb_raw <- predict(models$nb, newdata = new_df, type = "raw")
  bayes_prob <- as.numeric(nb_raw[, "1"])

  rf_raw <- predict(models$rf, newdata = new_df, type = "prob")
  rf_prob <- as.numeric(rf_raw[, "1"])

  data.frame(
    LR_Prob = lr_prob,
    Bayes_Prob = bayes_prob,
    RF_Prob = rf_prob
  )
}

make_meta_frame <- function(df, base_probabilities) {
  cbind(
    df[, c("AI_Prob", "FS_Class", "Logical_OR", "Logical_AND")],
    base_probabilities
  )
}

make_design_matrix <- function(meta_df, required_columns = NULL) {
  x <- model.matrix(meta_formula, data = meta_df)[, -1, drop = FALSE]
  if (is.null(required_columns)) return(x)

  aligned <- matrix(
    0,
    nrow = nrow(x),
    ncol = length(required_columns),
    dimnames = list(NULL, required_columns)
  )
  shared <- intersect(required_columns, colnames(x))
  aligned[, shared] <- x[, shared, drop = FALSE]
  aligned
}

# ------------------------------------------------------------
# 4. Outer nested cross-validation
# ------------------------------------------------------------

outer_folds <- make_patient_folds(data, k = 5, seed = 42)
outer_predictions <- rep(NA_real_, nrow(data))
outer_lambda <- numeric(5)
outer_coefficients <- vector("list", 5)

for (outer_k in 1:5) {

  outer_train <- data[outer_folds != outer_k, , drop = FALSE]
  outer_test <- data[outer_folds == outer_k, , drop = FALSE]

  # Inner folds are constructed using patients only from the outer training set
  inner_folds <- make_patient_folds(
    outer_train,
    k = 5,
    seed = 42 + outer_k
  )

  inner_oof <- data.frame(
    LR_Prob = rep(NA_real_, nrow(outer_train)),
    Bayes_Prob = rep(NA_real_, nrow(outer_train)),
    RF_Prob = rep(NA_real_, nrow(outer_train))
  )

  # Generate inner OOF predictions exclusively within the outer training set
  for (inner_k in 1:5) {
    inner_train <- outer_train[inner_folds != inner_k, , drop = FALSE]
    inner_valid <- outer_train[inner_folds == inner_k, , drop = FALSE]

    inner_models <- fit_base_models(
      inner_train,
      seed = 100 * outer_k + inner_k
    )
    inner_oof[inner_folds == inner_k, ] <- predict_base_models(
      inner_models,
      inner_valid
    )
  }

  meta_train <- make_meta_frame(outer_train, inner_oof)
  x_train <- make_design_matrix(meta_train)
  y_train <- outer_train$GroundTruth_Class

  # Refit base models on the entire outer training set
  outer_models <- fit_base_models(
    outer_train,
    seed = 1000 + outer_k
  )
  outer_base_prob <- predict_base_models(outer_models, outer_test)
  meta_test <- make_meta_frame(outer_test, outer_base_prob)
  x_test <- make_design_matrix(
    meta_test,
    required_columns = colnames(x_train)
  )

  # Tune ridge lambda using only outer-training samples
  ridge_cv <- cv.glmnet(
    x = x_train,
    y = y_train,
    family = "binomial",
    alpha = 0,
    foldid = inner_folds,
    type.measure = "deviance",
    standardize = TRUE
  )

  outer_lambda[outer_k] <- ridge_cv$lambda.1se
  outer_coefficients[[outer_k]] <- as.matrix(
    coef(ridge_cv, s = "lambda.1se")
  )

  outer_predictions[outer_folds == outer_k] <- as.numeric(
    predict(
      ridge_cv,
      newx = x_test,
      s = "lambda.1se",
      type = "response"
    )
  )
}

stopifnot(!anyNA(outer_predictions))
data$Stacking_OOF_Prob <- outer_predictions

# ------------------------------------------------------------
# 5. Outer-fold performance evaluation
# ------------------------------------------------------------

y <- data$GroundTruth_Class
prob <- data$Stacking_OOF_Prob

roc_oof <- pROC::roc(y, prob, levels = c(0, 1), direction = "<", quiet = TRUE)
pr_oof <- PRROC::pr.curve(
  scores.class0 = prob[y == 1],
  scores.class1 = prob[y == 0],
  curve = FALSE
)
brier_oof <- mean((y - prob)^2)

pred_class <- ifelse(prob >= 0.5, 1, 0)
confusion_oof <- caret::confusionMatrix(
  factor(pred_class, levels = c(0, 1)),
  factor(y, levels = c(0, 1)),
  positive = "1"
)

# Calibration intercept and slope
prob_adjusted <- pmin(pmax(prob, 1e-6), 1 - 1e-6)
logit_prob <- qlogis(prob_adjusted)
cal_intercept_model <- glm(y ~ offset(logit_prob), family = binomial())
cal_slope_model <- glm(y ~ logit_prob, family = binomial())

performance_summary <- list(
  AUROC = as.numeric(auc(roc_oof)),
  AUROC_95CI = ci.auc(roc_oof, method = "delong"),
  AUPRC = pr_oof$auc.integral,
  Brier_score = brier_oof,
  Calibration_intercept = unname(coef(cal_intercept_model)[1]),
  Calibration_slope = unname(coef(cal_slope_model)[2]),
  Accuracy = unname(confusion_oof$overall["Accuracy"]),
  Sensitivity = unname(confusion_oof$byClass["Sensitivity"]),
  Specificity = unname(confusion_oof$byClass["Specificity"]),
  PPV = unname(confusion_oof$byClass["Pos Pred Value"]),
  NPV = unname(confusion_oof$byClass["Neg Pred Value"])
)

print(performance_summary)
print(data.frame(Outer_fold = 1:5, Lambda_1se = outer_lambda))

write.csv(
  data.frame(
    patient_id = data$patient_id,
    GroundTruth_Class = y,
    Stacking_OOF_Prob = prob,
    Outer_fold = outer_folds
  ),
  file.path(output_dir, "stacking_outer_fold_predictions.csv"),
  row.names = FALSE
)

# ------------------------------------------------------------
# 6. Fit the final full-cohort stacking model
# ------------------------------------------------------------

# Full-cohort OOF predictions are used ONLY to train the final model,
# not to estimate nested outer-fold performance.
full_oof <- data.frame(
  LR_Prob = rep(NA_real_, nrow(data)),
  Bayes_Prob = rep(NA_real_, nrow(data)),
  RF_Prob = rep(NA_real_, nrow(data))
)

for (k in 1:5) {
  train_k <- data[outer_folds != k, , drop = FALSE]
  valid_k <- data[outer_folds == k, , drop = FALSE]
  models_k <- fit_base_models(train_k, seed = 2000 + k)
  full_oof[outer_folds == k, ] <- predict_base_models(models_k, valid_k)
}

final_meta_train <- make_meta_frame(data, full_oof)
x_final <- make_design_matrix(final_meta_train)
y_final <- data$GroundTruth_Class

cv_ridge <- cv.glmnet(
  x = x_final,
  y = y_final,
  family = "binomial",
  alpha = 0,
  foldid = outer_folds,
  type.measure = "deviance",
  standardize = TRUE
)

print(cv_ridge$lambda.min)
print(cv_ridge$lambda.1se)
print(coef(cv_ridge, s = "lambda.1se"))

# Fit base models on all nodules for future inference
final_base_models <- fit_base_models(data, seed = 3000)

# Predict probabilities for a new data.frame with the same raw columns
predict_final_stacking <- function(new_data) {
  new_data$FS_Class <- factor(
    new_data$FS_Class,
    levels = levels(data$FS_Class)
  )
  new_base_prob <- predict_base_models(final_base_models, new_data)
  new_meta <- make_meta_frame(new_data, new_base_prob)
  new_x <- make_design_matrix(
    new_meta,
    required_columns = colnames(x_final)
  )
  as.numeric(
    predict(
      cv_ridge,
      newx = new_x,
      s = "lambda.1se",
      type = "response"
    )
  )
}

data$Stacking_Full_Model_Prob <- predict_final_stacking(data)

# ------------------------------------------------------------
# 7. SHAP interpretation of the final full-cohort model
# ------------------------------------------------------------

x_shap <- as.data.frame(x_final)

pred_link <- function(object, newdata) {
  newx <- as.matrix(newdata)
  as.numeric(
    predict(
      object,
      newx = newx,
      s = "lambda.1se",
      type = "link"
    )
  )
}

set.seed(42)
shap_ridge <- fastshap::explain(
  object = cv_ridge,
  X = x_shap,
  newdata = x_shap,
  pred_wrapper = pred_link,
  nsim = 200,
  adjust = TRUE
)

sv_ridge <- shapviz(shap_ridge, X = x_shap)

shap_importance <- data.frame(
  Predictor = colnames(shap_ridge),
  Mean_abs_SHAP = colMeans(abs(shap_ridge))
)
shap_importance <- shap_importance[
  order(-shap_importance$Mean_abs_SHAP),
]
print(shap_importance)

png(
  file.path(output_dir, "SHAP_beeswarm.png"),
  width = 2000,
  height = 1600,
  res = 300
)
print(sv_importance(sv_ridge, kind = "beeswarm", max_display = 10))
dev.off()

png(
  file.path(output_dir, "SHAP_global_importance.png"),
  width = 2000,
  height = 1600,
  res = 300
)
print(sv_importance(sv_ridge, kind = "bar", max_display = 10))
dev.off()

png(
  file.path(output_dir, "SHAP_waterfall_case2.png"),
  width = 2000,
  height = 1600,
  res = 300
)
print(sv_waterfall(sv_ridge, row_id = 2))
dev.off()

png(
  file.path(output_dir, "SHAP_waterfall_case200.png"),
  width = 2000,
  height = 1600,
  res = 300
)
print(sv_waterfall(sv_ridge, row_id = 200))
dev.off()

# ------------------------------------------------------------
# 8. Save models and results
# ------------------------------------------------------------

saveRDS(
  list(
    final_meta_model = cv_ridge,
    final_base_models = final_base_models,
    design_columns = colnames(x_final),
    fs_levels = levels(data$FS_Class),
    outer_lambda = outer_lambda,
    outer_coefficients = outer_coefficients,
    outer_predictions = outer_predictions,
    performance_summary = performance_summary,
    shap_importance = shap_importance
  ),
  file.path(output_dir, "final_stacking_model_and_results.rds")
)
