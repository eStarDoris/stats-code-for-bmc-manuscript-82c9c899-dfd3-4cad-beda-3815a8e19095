# Decision-Level Fusion of AI and Frozen-Section Pathology for pGGN Classification

This repository contains the R code used to develop and evaluate decision-level fusion models for distinguishing invasive adenocarcinoma (IAC) from non-IAC lesions in pure ground-glass nodules (pGGNs).

The intended application is **intraoperative decision support for patients with persistent pGGNs already scheduled for surgical resection**. The code is provided for research and reproducibility, not for autonomous clinical decision-making or population screening.

## Analytical workflow

The analysis includes:

1. Direct evaluation of frozen-section pathology, the pretrained Lung-PNet model, and predefined logical rules.
2. Evaluation of logistic regression, naïve Bayes, and random forest using out-of-fold predictions.
3. Development of a stacking ensemble with an outer cross-validation loop and inner out-of-fold meta-feature generation.
4. Ridge-penalized logistic regression as the meta-learner, with the regularization parameter selected within the training data.
5. Performance evaluation using ROC and precision–recall metrics, classification measures, reclassification analyses, and decision curve analysis.
6. Sensitivity analyses using Firth and ridge logistic regression.
7. SHAP-based model interpretation on the log-odds scale.

**Important:** All cross-validation partitions must be generated at the patient level. Multiple nodules from the same patient must remain in the same fold. Full-cohort out-of-fold predictions must not be reused for nested stacking; base-model meta-features must be regenerated within each outer training set.

## Requirements

The analyses were performed using R 4.3.0. A compatible later version may also be used.

The main required packages are:

- `randomForest`
- `e1071`
- `glmnet`
- `caret`
- `pROC`
- `PRROC`
- `ggplot2`
- `dplyr`
- `tidyr`
- `logistf`
- `car`
- `detectseparation`
- `fastshap`
- `shapviz`

Required packages can be installed using:

```r
install.packages(c(
  "randomForest", "e1071", "glmnet", "caret", "pROC", "PRROC",
  "ggplot2", "dplyr", "tidyr", "logistf", "car",
  "detectseparation", "fastshap", "shapviz"
))
```

## Reproducibility

- Random seed: **42**
- Outer cross-validation: **5-fold**
- Inner cross-validation for stacking: **5-fold**
- Ridge meta-learner: `glmnet` with `alpha = 0`
- Regularization selection: binomial deviance with `lambda.1se`
- SHAP computation: 200 Monte Carlo repetitions on the log-odds scale

Run the analysis scripts in the order indicated in the repository. Review and modify input paths and output directories before execution.

## Data availability

Patient-level data are not required to understand the implementation. De-identified datasets supporting the study findings may be available upon reasonable request to the corresponding author, subject to institutional ethics and privacy requirements.

The repository does not grant permission to use patient data for commercial purposes or to redistribute identifiable clinical information.

## Citation

If you use this code, please cite the associated manuscript:

*Fusion of Preoperative CT-Based AI Prediction and Intraoperative Frozen Section Pathology Enhances Clinical Decision-Making for Invasive Adenocarcinoma Classification in Pure Ground-Glass Nodules.*

Please also cite the original Lung-PNet publication when using its predictions or implementation:

Qi K, et al. *Lung-PNet: An Automated Deep Learning Model for the Diagnosis of Invasive Adenocarcinoma in Pure Ground-Glass Nodules on Chest CT.* AJR Am J Roentgenol. https://doi.org/10.2214/AJR.23.29674

## Contact

For questions regarding the code or data access, contact the corresponding author at **zhxd2009@gmail.com**.
