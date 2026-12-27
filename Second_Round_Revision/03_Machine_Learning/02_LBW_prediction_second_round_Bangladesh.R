
#### BANGLADESH DHS — LBW PREDICTION ANALYSIS (Second Round Revisions) ####

#### LOAD PACKAGES ####

library(dplyr)
library(haven)
library(tidyr)
library(ggplot2)
library(caret)
library(recipes)
library(themis)
library(randomForest)
library(rpart)
library(kernlab)
library(xgboost)
library(pROC)
library(dcurves)
library(fastshap)
library(shapviz)
library(patchwork)
library(scales)
library(flextable)
library(officer)
library(Boruta)

#### PATHS ####

data_path   <- "E:/f drives/Machine learning based/LBW/Data and Codes/BD_clean.dta"
out_table   <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Bangladesh/Tables"
out_figure  <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Bangladesh/Figures"

for (p in c(out_table, out_figure)) {
  if (!dir.exists(p)) dir.create(p, recursive = TRUE)
}

#### LOAD DATA ####

data <- read_dta(data_path)
df <- data

#### CONVERT CATEGORICALS TO FACTORS ####

categorical_cols <- setdiff(names(df), "lbw")

df[categorical_cols] <- lapply(df[categorical_cols], function(x) {
  if ("haven_labelled" %in% class(x)) {
    haven::as_factor(x, levels = "default")
  } else if (is.numeric(x)) {
    as.factor(x)
  } else x
})

df$lbw <- as.numeric(df$lbw)

cat("Data loaded:", nrow(df), "rows\n")
cat("LBW distribution:\n"); print(table(df$lbw))

#### PRESPECIFIED PREDICTORS (a priori, booking-time) ####

prespecified_predictors <- c(
  "mat_age", "mat_edu", "mat_working", "wealth_cat_req", "residence",
  "hh_size_group", "hh_head_sex_bin", "husb_edu", "hh_religion",
  "parity", "age_first_sex", "mat_age1st", "pbi_cat", "preg_loss",
  "ANC_visit", "health_ins", "media", "internet_use",
  "deci_make", "IPV", "preg_pressure"
)

prespecified_predictors <- intersect(prespecified_predictors, names(df))

cat("\nPrespecified predictors used (", length(prespecified_predictors), "):\n")
print(prespecified_predictors)

#### BUILD MODELING DATA ####

df_model <- df[, c("lbw", prespecified_predictors)]

#### TRAIN-TEST SPLIT (stratified 80:20) ####

set.seed(42)
train_index <- createDataPartition(df_model$lbw, p = 0.8, list = FALSE)

train_df <- df_model[train_index, ]
test_df  <- df_model[-train_index, ]

train_df$lbw <- factor(train_df$lbw, levels = c(1, 0), labels = c("LBW", "Normal"))
test_df$lbw  <- factor(test_df$lbw,  levels = c(1, 0), labels = c("LBW", "Normal"))

cat("\nTrain N:", nrow(train_df), " Test N:", nrow(test_df), "\n")
cat("Train LBW:\n"); print(table(train_df$lbw))
cat("Test LBW:\n");  print(table(test_df$lbw))

#### IDENTICAL CV FOLDS FOR ALL MODELS ####

set.seed(42)
cv_index     <- createMultiFolds(train_df$lbw, k = 5, times = 5)
cv_index_out <- lapply(cv_index, function(x) setdiff(seq_len(nrow(train_df)), x))

set.seed(42)
cv_seeds <- vector("list", length(cv_index) + 1)
for (i in seq_along(cv_index)) cv_seeds[[i]] <- sample.int(1e6, 100)
cv_seeds[[length(cv_index) + 1]] <- sample.int(1e6, 1)

ctrl <- trainControl(
  method          = "repeatedcv",
  number          = 5,
  repeats         = 5,
  index           = cv_index,
  indexOut        = cv_index_out,
  classProbs      = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final",
  returnResamp    = "final",
  selectionFunction = "best",
  seeds           = cv_seeds,
  allowParallel   = TRUE
)

#### LEAKAGE-FREE PREPROCESSING RECIPE (CLASS-WEIGHTED) ####

base_recipe <- recipe(lbw ~ ., data = train_df) %>%
  step_novel(all_nominal_predictors()) %>%
  step_impute_mode(all_nominal_predictors()) %>%
  step_impute_median(all_numeric_predictors()) %>%
  step_dummy(all_nominal_predictors(), one_hot = FALSE) %>%
  step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors()) %>%
  themis::step_downsample(lbw, under_ratio = 1, skip = TRUE)

cat("\nPreprocessing recipe ready (no SMOTE; downsampling majority class only).\n")

#### DETERMINE NUMBER OF PREDICTORS AFTER PREP ####

set.seed(42)
recipe_preview <- prep(base_recipe, training = train_df, retain = TRUE)
recipe_preview_data <- juice(recipe_preview)
n_predictors <- ncol(recipe_preview_data) - 1
cat("Predictors after dummy encoding:", n_predictors, "\n")

#### TUNING GRIDS ####

dt_grid <- expand.grid(cp = c(0.001, 0.005, 0.010, 0.020, 0.050))

rf_grid <- expand.grid(mtry = unique(pmin(c(2, 4, 6, 8, 10, 12), n_predictors)))

svm_grid <- expand.grid(
  sigma = c(0.005, 0.010, 0.020, 0.050),
  C     = c(0.5, 1, 2, 4)
)

xgb_grid <- expand.grid(
  nrounds          = c(100, 200),
  max_depth        = c(2, 4),
  eta              = c(0.03, 0.10),
  gamma            = 0,
  colsample_bytree = 0.80,
  min_child_weight = c(1, 5),
  subsample        = 0.80
)

#### TRAIN FIVE MODELS ####

cat("\nTraining Logistic Regression...\n")
set.seed(42)
fit_lr <- train(base_recipe, data = train_df,
                method = "glm", family = binomial(),
                metric = "ROC", trControl = ctrl)

cat("\nTraining Decision Tree...\n")
set.seed(42)
fit_dt <- train(base_recipe, data = train_df,
                method = "rpart", tuneGrid = dt_grid,
                metric = "ROC", trControl = ctrl)

cat("\nTraining Random Forest...\n")
set.seed(42)
fit_rf <- train(base_recipe, data = train_df,
                method = "rf", tuneGrid = rf_grid,
                metric = "ROC", ntree = 1000,
                importance = TRUE, trControl = ctrl)

cat("\nTraining SVM...\n")
set.seed(42)
fit_svm <- train(base_recipe, data = train_df,
                 method = "svmRadial", tuneGrid = svm_grid,
                 metric = "ROC", trControl = ctrl)

cat("\nTraining XGBoost...\n")
set.seed(42)
fit_xgb <- train(base_recipe, data = train_df,
                 method = "xgbTree", tuneGrid = xgb_grid,
                 metric = "ROC", trControl = ctrl, verbose = FALSE)

fits <- list(
  LogisticRegression = fit_lr,
  DecisionTree       = fit_dt,
  RandomForest       = fit_rf,
  SVM                = fit_svm,
  XGBoost            = fit_xgb
)

#### EXTRACT OOF PREDICTIONS FOR RECALIBRATION ####

get_oof <- function(fit) {
  best <- fit$bestTune
  p <- fit$pred
  for (v in names(best)) p <- p[p[[v]] == best[[v]], ]
  p <- p[order(p$rowIndex), ]
  p <- p[!duplicated(p$rowIndex), ]
  data.frame(rowIndex = p$rowIndex,
             obs      = ifelse(p$obs == "LBW", 1, 0),
             prob     = p$LBW)
}

oof_list <- lapply(fits, get_oof)

#### RECALIBRATION MODELS (fit on OOF only) ####

fit_recal <- function(oof) {
  lp <- qlogis(pmin(pmax(oof$prob, 1e-6), 1 - 1e-6))
  glm(oof$obs ~ lp, family = binomial())
}

recal_models <- lapply(oof_list, fit_recal)

apply_recal <- function(prob, recal) {
  lp <- qlogis(pmin(pmax(prob, 1e-6), 1 - 1e-6))
  plogis(coef(recal)[1] + coef(recal)[2] * lp)
}

cat("\nRecalibration models fitted on OOF predictions.\n")

#### TEST PREDICTIONS (raw and recalibrated) ####

test_predictors <- test_df[, setdiff(names(test_df), "lbw")]
actual_test <- as.numeric(test_df$lbw == "LBW")

test_prob_raw   <- lapply(fits, function(f) predict(f, newdata = test_predictors, type = "prob")[, "LBW"])
test_prob_recal <- lapply(seq_along(fits), function(i) apply_recal(test_prob_raw[[i]], recal_models[[i]]))
names(test_prob_raw)   <- names(fits)
names(test_prob_recal) <- names(fits)

#### METRIC HELPERS ####

safediv <- function(a, b) ifelse(is.na(b) | b == 0, NA_real_, a / b)

avg_precision <- function(actual, prob) {
  ord <- order(prob, decreasing = TRUE)
  a <- actual[ord]
  tp <- cumsum(a == 1)
  prec <- tp / seq_along(a)
  pos <- which(a == 1)
  if (length(pos) == 0) return(NA_real_)
  mean(prec[pos])
}

fast_auc <- function(actual, prob) {
  n1 <- sum(actual == 1); n0 <- sum(actual == 0)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(prob, ties.method = "average")
  (sum(r[actual == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

calc_metrics <- function(actual, prob, thr = 0.5) {
  prob <- pmin(pmax(prob, 1e-6), 1 - 1e-6)
  pred <- ifelse(prob >= thr, 1, 0)
  TP <- sum(pred == 1 & actual == 1); TN <- sum(pred == 0 & actual == 0)
  FP <- sum(pred == 1 & actual == 0); FN <- sum(pred == 0 & actual == 1)
  N  <- length(actual)
  
  accuracy    <- safediv(TP + TN, N)
  sensitivity <- safediv(TP, TP + FN)
  specificity <- safediv(TN, TN + FP)
  precision   <- safediv(TP, TP + FP)
  npv         <- safediv(TN, TN + FN)
  f1          <- safediv(2 * precision * sensitivity, precision + sensitivity)
  bal_acc     <- mean(c(sensitivity, specificity), na.rm = TRUE)
  gmean       <- sqrt(sensitivity * specificity)
  
  auc_roc   <- fast_auc(actual, prob)
  pr_auc    <- avg_precision(actual, prob)
  brier     <- mean((actual - prob)^2)
  log_loss  <- -mean(actual * log(prob) + (1 - actual) * log(1 - prob))
  
  lp <- qlogis(prob)
  cal_int <- tryCatch(as.numeric(coef(glm(actual ~ 1 + offset(lp), family = binomial()))[1]), error = function(e) NA_real_)
  cal_slp <- tryCatch(as.numeric(coef(glm(actual ~ lp, family = binomial()))[2]),           error = function(e) NA_real_)
  
  c(Accuracy = accuracy,
    Sensitivity = sensitivity,
    Specificity = specificity,
    PPV = precision,
    NPV = npv,
    F1 = f1,
    BalancedAccuracy = bal_acc,
    GMean = gmean,
    ROC_AUC = auc_roc,
    PR_AUC = pr_auc,
    Brier = brier,
    LogLoss = log_loss,
    CalibrationIntercept = cal_int,
    CalibrationSlope = cal_slp)
}

boot_ci <- function(actual, prob, B = 2000, seed = 2026) {
  pos <- which(actual == 1); neg <- which(actual == 0)
  pt  <- calc_metrics(actual, prob)
  set.seed(seed)
  M <- matrix(NA_real_, B, length(pt), dimnames = list(NULL, names(pt)))
  for (b in seq_len(B)) {
    idx <- c(sample(pos, length(pos), replace = TRUE),
             sample(neg, length(neg), replace = TRUE))
    M[b, ] <- calc_metrics(actual[idx], prob[idx])
  }
  ci <- t(apply(M, 2, function(x) {
    x <- x[is.finite(x)]
    if (!length(x)) return(c(NA_real_, NA_real_))
    quantile(x, c(0.025, 0.975), na.rm = TRUE)
  }))
  colnames(ci) <- c("Lower", "Upper")
  list(point = pt, ci = ci, boot = M)
}

#### EVALUATE ALL MODELS ON TEST SET ####

BOOT_B <- 2000

oof_recal_list <- lapply(names(oof_list), function(nm) {
  o <- oof_list[[nm]]
  o$prob_recal <- apply_recal(o$prob, recal_models[[nm]])
  o
})
names(oof_recal_list) <- names(oof_list)

youden_thr_recal <- sapply(oof_recal_list, function(o) {
  r <- pROC::roc(o$obs, o$prob_recal, levels = c(0, 1), direction = "<", quiet = TRUE)
  as.numeric(pROC::coords(r, x = "best", best.method = "youden",
                          ret = "threshold")$threshold)
})
cat("\n=== Youden thresholds on RECALIBRATED OOF ===\n")
print(round(youden_thr_recal, 3))

cat("\n=== Test recalibrated prob summary vs threshold ===\n")
for (nm in names(fits)) {
  p <- test_prob_recal[[nm]]
  cat(sprintf("%-20s thr=%.3f  n>=thr=%d (%.1f%%)  max=%.3f\n",
              nm, youden_thr_recal[[nm]],
              sum(p >= youden_thr_recal[[nm]]),
              100 * mean(p >= youden_thr_recal[[nm]]),
              max(p)))
}

eval_raw    <- list()
eval_recal  <- list()
roc_objects <- list()

for (nm in names(fits)) {
  cat("\nEvaluating:", nm, "\n")
  
  p_raw <- test_prob_raw[[nm]]
  ev_raw <- boot_ci(actual_test, p_raw, B = BOOT_B)
  roc_r  <- pROC::roc(actual_test, p_raw, levels = c(0, 1), direction = "<", quiet = TRUE)
  ci_r   <- as.numeric(pROC::ci.auc(roc_r, method = "delong"))
  ev_raw$ci["ROC_AUC", ] <- c(ci_r[1], ci_r[3])
  eval_raw[[nm]] <- ev_raw
  roc_objects[[nm]] <- roc_r
  
  thr    <- youden_thr_recal[[nm]]
  p_rec  <- test_prob_recal[[nm]]
  pt     <- calc_metrics(actual_test, p_rec, thr = thr)
  
  pos <- which(actual_test == 1); neg <- which(actual_test == 0)
  set.seed(2026)
  M <- matrix(NA_real_, BOOT_B, length(pt), dimnames = list(NULL, names(pt)))
  for (b in seq_len(BOOT_B)) {
    idx <- c(sample(pos, length(pos), TRUE), sample(neg, length(neg), TRUE))
    M[b, ] <- calc_metrics(actual_test[idx], p_rec[idx], thr = thr)
  }
  ci_rec <- t(apply(M, 2, function(x) quantile(x[is.finite(x)], c(.025, .975), na.rm = TRUE)))
  colnames(ci_rec) <- c("Lower", "Upper")
  
  roc_p <- pROC::roc(actual_test, p_rec, levels = c(0, 1), direction = "<", quiet = TRUE)
  auc_ci <- as.numeric(pROC::ci.auc(roc_p, method = "delong"))
  ci_rec["ROC_AUC", ] <- c(auc_ci[1], auc_ci[3])
  
  eval_recal[[nm]] <- list(point = pt, ci = ci_rec, thr = thr)
}

cat("\nAll models evaluated.\n")

#### BUILD PERFORMANCE TABLES ####

build_table <- function(eval_list) {
  bind_rows(lapply(names(eval_list), function(nm) {
    e <- eval_list[[nm]]
    data.frame(
      Model    = nm,
      Metric   = names(e$point),
      Estimate = round(as.numeric(e$point), 3),
      Lower    = round(as.numeric(e$ci[, "Lower"]), 3),
      Upper    = round(as.numeric(e$ci[, "Upper"]), 3),
      row.names = NULL
    ) %>%
      mutate(Estimate_CI = sprintf("%.3f (%.3f–%.3f)", Estimate, Lower, Upper))
  }))
}

perf_raw   <- build_table(eval_raw)
perf_recal <- build_table(eval_recal)

primary_metrics <- c("Accuracy","Sensitivity","Specificity","PPV","F1",
                     "BalancedAccuracy","GMean",
                     "ROC_AUC","PR_AUC","Brier","LogLoss",
                     "CalibrationIntercept","CalibrationSlope")

primary_table <- perf_recal %>%
  filter(Metric %in% primary_metrics) %>%
  select(Model, Metric, Estimate_CI) %>%
  pivot_wider(names_from = Metric, values_from = Estimate_CI)

cat("\n=== PRIMARY PERFORMANCE TABLE (recalibrated, Youden threshold) ===\n")
print(primary_table, width = Inf)

thr_summary <- data.frame(
  Model = names(youden_thr_recal),
  Youden_Threshold = round(youden_thr_recal, 3)
)
cat("\n=== Youden thresholds used ===\n")
print(thr_summary)

write.csv(primary_table, file.path(out_table, "Table_Primary_Performance_Bangladesh.csv"), row.names = FALSE)
write.csv(perf_raw,      file.path(out_table, "Table_Performance_Raw_Bangladesh.csv"), row.names = FALSE)
write.csv(perf_recal,    file.path(out_table, "Table_Performance_Recalibrated_Bangladesh.csv"), row.names = FALSE)
write.csv(thr_summary,   file.path(out_table, "Table_Youden_Thresholds_Bangladesh.csv"), row.names = FALSE)

#### PAIRED MODEL COMPARISONS (DeLong) ####

model_names <- names(roc_objects)
pairs <- combn(model_names, 2, simplify = FALSE)

delong_results <- bind_rows(lapply(pairs, function(pr) {
  test <- pROC::roc.test(roc_objects[[pr[1]]], roc_objects[[pr[2]]], method = "delong")
  data.frame(Model_1 = pr[1], Model_2 = pr[2],
             AUC_1 = round(as.numeric(pROC::auc(roc_objects[[pr[1]]])), 3),
             AUC_2 = round(as.numeric(pROC::auc(roc_objects[[pr[2]]])), 3),
             Z     = round(as.numeric(test$statistic), 3),
             p_value = as.numeric(test$p.value),
             p_adj_BH = NA_real_)
}))

delong_results$p_adj_BH   <- p.adjust(delong_results$p_value, method = "BH")
delong_results$p_adj_Bonf <- p.adjust(delong_results$p_value, method = "bonferroni")

cat("\n=== PAIRED DeLong AUC TESTS ===\n")
print(delong_results)

write.csv(delong_results, file.path(out_table, "Table_DeLong_Bangladesh.csv"), row.names = FALSE)

#### CALIBRATION PLOT (recalibrated probabilities) ####

calibration_data <- dplyr::bind_rows(lapply(names(test_prob_recal), function(nm) {
  data.frame(
    Model       = nm,
    Probability = test_prob_recal[[nm]],
    Actual      = actual_test,
    stringsAsFactors = FALSE
  )
})) %>%
  dplyr::group_by(Model) %>%
  dplyr::mutate(Group = dplyr::ntile(Probability, 10)) %>%
  dplyr::ungroup() %>%
  dplyr::group_by(Model, Group) %>%
  dplyr::summarise(
    Mean_Predicted = mean(Probability),
    Observed       = mean(Actual),
    N              = length(Probability),
    .groups        = "drop"
  )

model_colors <- c(
  LogisticRegression = "#0072B2",
  DecisionTree       = "#D55E00",
  RandomForest       = "#009E73",
  SVM                = "#CC79A7",
  XGBoost            = "#E69F00"
)

lim_max <- max(c(calibration_data$Mean_Predicted,
                 calibration_data$Observed), na.rm = TRUE) * 1.15
lim_max <- ceiling(lim_max * 10) / 10

calibration_plot <- ggplot(calibration_data,
                           aes(x = Mean_Predicted, y = Observed, color = Model)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray40") +
  geom_line(linewidth = 1.1, alpha = 0.9) +
  geom_point(size = 3.5, shape = 21, stroke = 0.8, color = "white",
             aes(fill = Model)) +
  facet_wrap(~ Model, ncol = 3) +
  scale_color_manual(values = model_colors) +
  scale_fill_manual(values = model_colors) +
  scale_x_continuous(limits = c(0, lim_max),
                     breaks = seq(0, lim_max, by = 0.1)) +
  scale_y_continuous(limits = c(0, lim_max),
                     breaks = seq(0, lim_max, by = 0.1)) +
  coord_equal() +
  labs(title = "Calibration (recalibrated)",
       subtitle = "Observed vs predicted LBW probability — independent test set",
       x = "Mean predicted probability",
       y = "Observed LBW proportion") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 15, hjust = 0.5),
    plot.subtitle    = element_text(size = 11, hjust = 0.5, color = "gray35"),
    strip.text       = element_text(face = "bold", size = 10),
    strip.background = element_rect(fill = "gray95", color = "gray75"),
    panel.border     = element_rect(color = "gray50", fill = NA, linewidth = 0.5),
    legend.position  = "none"
  )

print(calibration_plot)

ggsave(file.path(out_figure, "Figure_3_Calibration_Recalibrated_Bangladesh.tiff"),
       calibration_plot, width = 10, height = 7, dpi = 300, compression = "lzw")

write.csv(calibration_data, file.path(out_table, "Table_Calibration_Deciles_Bangladesh.csv"), row.names = FALSE)

#### DECISION CURVE ANALYSIS (DCA) ####

dca_data <- data.frame(
  lbw = actual_test,
  `Logistic Regression` = test_prob_recal$LogisticRegression,
  `Decision Tree`       = test_prob_recal$DecisionTree,
  `Random Forest`       = test_prob_recal$RandomForest,
  `SVM`                 = test_prob_recal$SVM,
  `XGBoost`             = test_prob_recal$XGBoost,
  check.names = FALSE
)

dca_fit <- dcurves::dca(
  lbw ~ `Logistic Regression` + `Decision Tree` +
    `Random Forest` + `SVM` + `XGBoost`,
  data = dca_data
)

dca_plot <- plot(dca_fit) +
  labs(title = "Decision Curve Analysis — LBW Prediction",
       subtitle = "Net benefit vs threshold probability",
       x = "Threshold probability", y = "Net benefit") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, color = "gray35"),
        legend.position = "bottom")

print(dca_plot)




#### Decision Curve Analysis — Nature Medicine-inspired style ####

# --- 1. Prepare DCA data ---
dca_data <- data.frame(
  lbw = actual_test,
  `Logistic Regression` = test_prob_recal$LogisticRegression,
  `Decision Tree`       = test_prob_recal$DecisionTree,
  `Random Forest`       = test_prob_recal$RandomForest,
  `SVM`                 = test_prob_recal$SVM,
  `XGBoost`             = test_prob_recal$XGBoost,
  check.names = FALSE
)

# --- 2. Fit decision curve analysis ---
dca_fit <- dcurves::dca(
  lbw ~ `Logistic Regression` + `Decision Tree` +
    `Random Forest` + `SVM` + `XGBoost`,
  data = dca_data
)

# --- 3. Extract plotting data (FIXED: as_tibble + rename variable -> Model) ---
plot_df <- as_tibble(dca_fit)
names(plot_df) <- gsub("\\.", "_", names(plot_df))
plot_df <- plot_df |>
  dplyr::rename(Model = variable)

# --- 4. Model labels and publication palette ---
labels <- c(
  "Logistic Regression",
  "Decision Tree",
  "Random Forest",
  "SVM",
  "XGBoost",
  "Treat all",
  "Treat none"
)

cols <- c(
  "Logistic Regression" = "#0072B2",
  "Decision Tree"       = "#E69F00",
  "Random Forest"       = "#009E73",
  "SVM"                 = "#CC79A7",
  "XGBoost"             = "#D55E00",
  "Treat all"           = "#737373",
  "Treat none"          = "#252525"
)

ltys <- c(
  "Logistic Regression" = "solid",
  "Decision Tree"       = "solid",
  "Random Forest"       = "solid",
  "SVM"                 = "solid",
  "XGBoost"             = "solid",
  "Treat all"           = "dashed",
  "Treat none"          = "dotted"
)

lwds <- c(
  "Logistic Regression" = 0.85,
  "Decision Tree"       = 0.85,
  "Random Forest"       = 1.10,
  "SVM"                 = 0.85,
  "XGBoost"             = 1.00,
  "Treat all"           = 0.65,
  "Treat none"          = 0.65
)

# --- 5. Validate and prepare plotting data ---
plot_df <- plot_df |>
  dplyr::filter(
    is.finite(threshold),
    is.finite(net_benefit)
  ) |>
  dplyr::mutate(
    Model = factor(Model, levels = labels)
  )

plot_df <- plot_df |>
  dplyr::filter(!is.na(Model))

y_min <- min(plot_df$net_benefit, na.rm = TRUE)
y_max <- max(plot_df$net_benefit, na.rm = TRUE)

y_pad <- max((y_max - y_min) * 0.06, 0.005)

y_min <- min(y_min - y_pad, 0)
y_max <- y_max + y_pad

# --- 6. Construct publication-quality DCA plot ---
dca_plot <- ggplot(
  plot_df,
  aes(
    x = threshold,
    y = net_benefit,
    group = Model
  )
)

for (m in rev(labels)) {
  
  d <- plot_df[plot_df$Model == m, ]
  
  if (nrow(d) == 0) next
  
  is_ref <- m %in% c("Treat all", "Treat none")
  
  dca_plot <- dca_plot +
    geom_line(
      data = d,
      colour = "white",
      linewidth = lwds[[m]] + ifelse(is_ref, 0.30, 0.45),
      show.legend = FALSE
    ) +
    geom_line(
      data = d,
      aes(
        colour = Model,
        linetype = Model,
        linewidth = Model
      ),
      lineend = "round",
      show.legend = TRUE
    )
}

# --- 7. Add clinical threshold region and reference markers ---
dca_plot <- dca_plot +
  
  annotate(
    "rect",
    xmin = 0.10,
    xmax = 0.30,
    ymin = -Inf,
    ymax = Inf,
    fill = "#56B4E9",
    alpha = 0.09
  ) +
  
  annotate(
    "segment",
    x = 0.10,
    xend = 0.10,
    y = y_min,
    yend = y_max,
    colour = "#0072B2",
    alpha = 0.35,
    linetype = "dotted",
    linewidth = 0.45
  ) +
  
  geom_point(
    data = subset(
      plot_df,
      abs(threshold - 0.15) < 0.005 &
        !(Model %in% c("Treat all", "Treat none"))
    ),
    aes(
      x = threshold,
      y = net_benefit,
      colour = Model
    ),
    size = 2.3,
    shape = 21,
    fill = "white",
    stroke = 0.9,
    show.legend = FALSE
  ) +
  
  # --- 8. Colour and line scales ---
  scale_colour_manual(
    values = cols,
    limits = labels,
    drop = FALSE
  ) +
  
  scale_linetype_manual(
    values = ltys,
    limits = labels,
    drop = FALSE
  ) +
  
  scale_linewidth_manual(
    values = lwds,
    limits = labels,
    drop = FALSE
  ) +
  
  # --- 9. Axes ---
  scale_x_continuous(
    labels = scales::label_percent(accuracy = 1),
    breaks = seq(0, 0.50, 0.10),
    limits = c(0, 0.50),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  
  scale_y_continuous(
    breaks = scales::breaks_pretty(6),
    limits = c(y_min, y_max),
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  
  coord_cartesian(clip = "off") +
  
  # --- 10. Publication labels ---
  labs(
    title = "Decision curve analysis",
    subtitle = paste(
      "Low birth weight prediction",
      "Independent test set"
    ),
    x = "Threshold probability",
    y = "Net benefit",
    colour = NULL,
    linetype = NULL,
    linewidth = NULL,
    caption = paste0(
      "Shaded region: 10–30% threshold probability range.  ",
      "Markers: model net benefit at 15% threshold.  ",
      "Dashed line: treat-all strategy.  ",
      "Dotted line: treat-none strategy."
    )
  ) +
  
  # --- 11. Clean Nature Medicine-inspired theme ---
  theme_classic(
    base_size = 11,
    base_family = "sans"
  ) +
  
  theme(
    
    plot.title = element_text(
      face = "bold",
      size = 14,
      colour = "#172B3A",
      hjust = 0,
      margin = ggplot2::margin(b = 5)
    ),
    
    plot.subtitle = element_text(
      size = 10,
      colour = "#526575",
      hjust = 0,
      margin = ggplot2::margin(b = 12)
    ),
    
    axis.title = element_text(
      face = "bold",
      size = 10.5,
      colour = "#243746"
    ),
    
    axis.text = element_text(
      size = 9.5,
      colour = "#465563"
    ),
    
    axis.line = element_line(
      colour = "#455A64",
      linewidth = 0.40
    ),
    
    axis.ticks = element_line(
      colour = "#455A64",
      linewidth = 0.35
    ),
    
    axis.ticks.length = grid::unit(1.4, "mm"),
    
    panel.grid.major.y = element_line(
      colour = "#E9EEF2",
      linewidth = 0.35
    ),
    
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    
    panel.background = element_rect(
      fill = "#FFFFFF",
      colour = NA
    ),
    
    plot.background = element_rect(
      fill = "#FFFFFF",
      colour = NA
    ),
    
    legend.position = "inside",
    legend.position.inside = c(0.98, 0.98),
    legend.justification = c(1, 1),
    
    legend.background = element_rect(
      fill = "#FFFFFF",
      colour = "#DCE4EA",
      linewidth = 0.35
    ),
    
    legend.title = element_blank(),
    
    legend.text = element_text(
      size = 8.5,
      colour = "#263746"
    ),
    
    legend.margin = ggplot2::margin(5, 8, 5, 7),
    
    legend.key.height = grid::unit(3.5, "mm"),
    legend.key.width = grid::unit(8, "mm"),
    legend.key.spacing.y = grid::unit(1, "mm"),
    
    plot.caption = element_text(
      size = 8,
      colour = "#657582",
      hjust = 0,
      margin = ggplot2::margin(t = 10)
    ),
    
    plot.margin = ggplot2::margin(
      t = 12,
      r = 16,
      b = 10,
      l = 10
    )
  )

# --- 12. Display final plot ---
print(dca_plot)
ggsave(file.path(out_figure, "Figure_4_DCA_Bangladesh.tiff"),
       dca_plot, width = 10, height = 7, dpi = 300, compression = "lzw")

dca_summary <- dca_fit$dca %>%
  dplyr::filter(
    is.finite(net_benefit),
    abs(threshold - 0.10) < 1e-6 |
      abs(threshold - 0.15) < 1e-6 |
      abs(threshold - 0.20) < 1e-6 |
      abs(threshold - 0.25) < 1e-6 |
      abs(threshold - 0.30) < 1e-6 |
      abs(threshold - 0.40) < 1e-6 |
      abs(threshold - 0.50) < 1e-6
  ) %>%
  dplyr::select(variable, threshold, net_benefit)

cat("\n=== DCA NET BENEFIT AT SELECTED THRESHOLDS ===\n")
print(dca_summary)

write.csv(dca_summary, file.path(out_table, "Table_DCA_Net_Benefit_Bangladesh.csv"), row.names = FALSE)

#### SHAP EXPLAINABILITY (XGBoost) ####

# --- 1) SHAP computation (test set) ---
best_model_name <- "XGBoost"

# Rebuild test_predictors directly from test_df (raw factor columns)
test_predictors <- test_df[, setdiff(names(test_df), "lbw"), drop = FALSE]

# Prep the recipe on training data, then bake the test data
recipe_fit <- prep(base_recipe, training = train_df)
test_baked <- bake(recipe_fit, new_data = test_predictors)

# Drop outcome column if present, coerce to numeric matrix
test_xgb_mat <- as.matrix(
  test_baked[, setdiff(colnames(test_baked), "lbw"), drop = FALSE]
)
storage.mode(test_xgb_mat) <- "double"

cat("Baked matrix dims :", dim(test_xgb_mat), "\n")
cat("First cols        :", paste(head(colnames(test_xgb_mat), 5), collapse = ", "), "\n")

# --- 1b) Sanity-check: direct finalModel prediction (NOT caret::predict) ---
# caret::predict(fit_xgb, newdata = <baked matrix>) fails because it re-bakes
# the recipe. Use the underlying xgb.Booster instead.
p_caret <- predict(fit_xgb, newdata = test_predictors, type = "prob")[, "LBW"]
p_raw   <- plogis(predict(fit_xgb$finalModel, newdata = test_xgb_mat))
cat("Max |caret - finalModel| prob diff:", round(max(abs(p_caret - p_raw)), 6), "\n")
# If diff is large, remove plogis() below (xgb.Booster may already return probs)

# --- 2) Compute SHAP values ---
# IMPORTANT: pred_wrapper must call object$finalModel directly, not caret::predict
set.seed(42)
shap_mat <- fastshap::explain(
  object       = fit_xgb,
  X            = as.data.frame(test_xgb_mat),
  pred_wrapper = function(object, newdata) {
    plogis(predict(object$finalModel, newdata = as.matrix(newdata)))
  },
  nsim         = 50,
  adjust       = TRUE,
  shap_only    = TRUE
)

shap_mat   <- as.matrix(shap_mat)
X_shap_num <- test_xgb_mat

baseline_prob <- mean(
  plogis(predict(fit_xgb$finalModel, newdata = test_xgb_mat))
)

cat("\nSHAP matrix dims:", dim(shap_mat), "\n")
cat("Baseline probability:", round(baseline_prob, 4), "\n")

# --- 3) Feature name mapping ---
feature_names <- c(
  parity        = "Parity",
  preg_loss     = "Pregnancy loss",
  ANC_visit     = "ANC visits (≥4)",
  internet_use  = "Internet use",
  mat_edu       = "Maternal education",
  age_first_sex = "Age at first sex",
  hh_size_group = "Household size",
  residence     = "Residence",
  hh_religion   = "Religion",
  husb_edu      = "Husband's education",
  mat_age       = "Maternal age",
  mat_working   = "Maternal working",
  health_ins    = "Health insurance",
  IPV           = "IPV justification",
  pbi_cat       = "Birth interval",
  deci_make     = "Decision autonomy",
  mat_age1st    = "Age at first birth",
  preg_pressure = "Pregnancy pressure",
  media         = "Media exposure"
)

raw_names  <- colnames(shap_mat)
nice_names <- ifelse(raw_names %in% names(feature_names),
                     feature_names[raw_names],
                     tools::toTitleCase(gsub("_", " ", raw_names)))
names(nice_names) <- raw_names

# --- 4) Waterfall geometry ---
case_id <- which.max(test_prob_recal[[best_model_name]])
s_vec   <- as.numeric(shap_mat[case_id, ])

ord_w      <- order(abs(s_vec))
s_w        <- s_vec[ord_w]
feat_w     <- unname(nice_names[raw_names[ord_w]])
n_feat     <- length(s_w)
start_w    <- c(baseline_prob, baseline_prob + head(cumsum(s_w), -1))
end_w      <- baseline_prob + cumsum(s_w)
final_pred <- baseline_prob + sum(s_vec)
col_w      <- ifelse(s_w >= 0, "#FF8C00", "#0077CC")

# --- 5) Beeswarm geometry ---
mean_abs <- colMeans(abs(shap_mat))
ord_b    <- order(mean_abs)
feat_b   <- unname(nice_names[raw_names[ord_b]])
shap_b   <- shap_mat[, ord_b, drop = FALSE]
x_b      <- X_shap_num[, ord_b, drop = FALSE]

set.seed(42)
y_b_jit <- unlist(lapply(seq_len(ncol(shap_b)), function(k) {
  v <- shap_b[, k]
  if (stats::sd(v, na.rm = TRUE) == 0) return(rep(k, length(v)))
  d    <- stats::density(v, n = 128, na.rm = TRUE)
  dens <- stats::approx(d$x, d$y, xout = v)$y
  amp  <- 0.38 * dens / max(dens, na.rm = TRUE)
  k + stats::runif(length(v), -amp, amp)
}))

x_scaled <- apply(x_b, 2, function(z) {
  r <- range(z, na.rm = TRUE)
  if (diff(r) == 0) return(rep(0.5, length(z)))
  (z - r[1]) / diff(r)
})

pal_vir <- grDevices::colorRampPalette(
  c("#4B0C6B", "#3B528B", "#21908C", "#5DC863", "#FDE725")
)(100)
pt_cols <- pal_vir[pmax(1, pmin(100, round(as.vector(x_scaled) * 99) + 1))]

# --- 6) Combined SHAP figure (Panel A + Panel B) ---
graphics.off()

tiff(
  filename    = file.path(out_figure, "Figure_5_SHAP_XGBoost_Bangladesh.tiff"),
  width       = 14,
  height      = 8,
  units       = "in",
  res         = 300,
  compression = "lzw"
)

graphics::layout(matrix(c(1, 2), nrow = 1), widths = c(1.05, 1.20))
graphics::par(oma = c(0, 0, 2.6, 0))

# PANEL A — Local SHAP Waterfall
graphics::par(mar = c(4.8, 7.5, 3.2, 1.2),
              family = "sans", bg = "#FCFDFE", fg = "#4A4A4A",
              col.axis = "#4A4A4A", col.lab = "#0A0A0A",
              las = 1, tcl = -0.25)

x_rng  <- range(c(start_w, end_w, baseline_prob))
span   <- diff(x_rng)
xlim_w <- c(x_rng[1] - 0.03 * span, x_rng[2] + 0.03 * span)

graphics::plot(NA, xlim = xlim_w, ylim = c(0.5, n_feat + 0.5),
               axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i")

xt_w <- pretty(x_rng, n = 4)
graphics::abline(v = xt_w, col = "#F2F2F2", lwd = 0.8)
graphics::abline(h = seq_len(n_feat), col = "#F7F7F7", lwd = 0.8)

graphics::segments(baseline_prob, 0.5, baseline_prob, n_feat + 0.5,
                   lty = 2, col = "#A0A4A8", lwd = 1.1)
graphics::segments(final_pred, 0.5, final_pred, n_feat + 0.5,
                   lty = 1, col = "#0A0A0A", lwd = 1.2)

graphics::segments(start_w[-1], 1:(n_feat - 1),
                   start_w[-1], 2:n_feat,
                   col = "#C9CDD1", lwd = 0.9)

graphics::segments(start_w, seq_len(n_feat), end_w, seq_len(n_feat),
                   col = col_w, lwd = 3.2, lend = "round")
graphics::points(end_w, seq_len(n_feat), pch = 21, bg = col_w,
                 col = "white", cex = 0.9, lwd = 0.5)

graphics::axis(1, at = xt_w, labels = sprintf("%.2f", xt_w),
               cex.axis = 0.85, lwd = 0.8, col = "#4A4A4A")
graphics::axis(2, at = seq_len(n_feat), labels = feat_w,
               las = 1, cex.axis = 0.82, tick = FALSE, line = -0.5)

graphics::mtext(expression(bold("A") ~ "  Local SHAP Waterfall"),
                side = 3, line = 1.7, adj = 0, cex = 1.0, col = "#0A0A0A")
graphics::mtext(sprintf("Highest-risk case · Observed = %s",
                        ifelse(actual_test[case_id] == 1, "LBW", "Normal")),
                side = 3, line = 0.85, adj = 0, cex = 0.76, col = "#808080")
graphics::mtext(sprintf("Baseline %.3f", baseline_prob),
                side = 3, at = baseline_prob, line = 0.0,
                cex = 0.68, col = "#808080")
graphics::mtext(sprintf("Predicted %.3f", final_pred),
                side = 3, at = final_pred, line = 0.0,
                cex = 0.72, font = 2, col = "#0A0A0A")

graphics::par(xpd = NA)
graphics::legend(
  x = grconvertX(0.50, "npc"), y = grconvertY(-0.115, "npc"),
  xjust = 0.5, yjust = 0.5, horiz = TRUE, bty = "n",
  legend = c("Increases risk", "Decreases risk"),
  col = c("#FF8C00", "#0077CC"), lwd = 2.8, seg.len = 1.1, cex = 0.72
)
graphics::par(xpd = FALSE)

# PANEL B — Global SHAP Beeswarm
graphics::par(mar = c(4.8, 7.2, 3.2, 5.2), bg = "#FCFDFE")

xlim_b <- range(shap_b, na.rm = TRUE)
pad    <- diff(xlim_b) * 0.05
xlim_b <- c(xlim_b[1] - pad, xlim_b[2] + pad)

graphics::plot(NA, xlim = xlim_b, ylim = c(0.5, n_feat + 0.5),
               axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i")

xt_b <- pretty(xlim_b, n = 5)
graphics::abline(v = xt_b, col = "#F2F2F2", lwd = 0.8)
graphics::abline(h = seq_len(n_feat), col = "#F7F7F7", lwd = 0.8)
graphics::segments(0, 0.5, 0, n_feat + 0.5, lty = 2, col = "#A0A4A8", lwd = 1.1)

graphics::points(as.vector(shap_b), y_b_jit, pch = 21,
                 bg = grDevices::adjustcolor(pt_cols, alpha.f = 0.88),
                 col = grDevices::adjustcolor("white", alpha.f = 0.6),
                 cex = 0.44, lwd = 0.15)

graphics::axis(1, at = xt_b, labels = sprintf("%.2f", xt_b),
               cex.axis = 0.85, lwd = 0.8, col = "#4A4A4A")
graphics::axis(2, at = seq_len(n_feat), labels = feat_b,
               las = 1, cex.axis = 0.82, tick = FALSE, line = -0.5)

graphics::mtext(expression(bold("B") ~ "  Global SHAP Effects (Beeswarm)"),
                side = 3, line = 1.7, adj = 0, cex = 1.0, col = "#0A0A0A")
graphics::mtext("Each point = one observation from test set",
                side = 3, line = 0.85, adj = 0, cex = 0.76, col = "#808080")
graphics::mtext("SHAP value (impact on predicted LBW risk)",
                side = 1, line = 2.2, cex = 0.88, font = 2, col = "#0A0A0A")

# Feature-value colourbar
graphics::par(xpd = NA)
span_b  <- diff(xlim_b)
x_bar0  <- xlim_b[2] + 0.06 * span_b
x_bar1  <- x_bar0      + 0.045 * span_b
y_bar0  <- 0.8
y_bar1  <- n_feat - 0.8
y_seq   <- seq(y_bar0, y_bar1, length.out = 101)

for (i in 1:100) {
  graphics::rect(x_bar0, y_seq[i], x_bar1, y_seq[i + 1],
                 col = pal_vir[i], border = NA)
}
graphics::rect(x_bar0, y_bar0, x_bar1, y_bar1,
               col = NA, border = "gray65", lwd = 0.7)

tick_probs <- seq(0, 1, by = 0.25)
tick_y     <- y_bar0 + tick_probs * (y_bar1 - y_bar0)
graphics::segments(x_bar1, tick_y, x_bar1 + 0.015 * span_b, tick_y,
                   col = "gray55", lwd = 0.6)
graphics::text(x_bar1 + 0.025 * span_b, tick_y,
               labels = sprintf("%.2f", tick_probs),
               adj = 0, cex = 0.68, col = "#4A4A4A")
graphics::text((x_bar0 + x_bar1) / 2, y_bar1 + 0.55,
               labels = "Feature\nvalue", adj = c(0.5, 0),
               cex = 0.72, font = 2, col = "#0A0A0A")
graphics::par(xpd = FALSE)

# Main title across both panels
graphics::mtext("XGBoost SHAP Analysis", outer = TRUE,
                line = 1.45, font = 2, cex = 1.30, col = "#0A0A0A")
graphics::mtext("Global feature effects and local explanation summary — Bangladesh",
                outer = TRUE, line = 0.55, font = 1, cex = 0.88, col = "#808080")

dev.off()
cat("\nSaved SHAP figure:", file.exists(file.path(out_figure, "Figure_5_SHAP_XGBoost_Bangladesh.tiff")), "\n")

#### SENSITIVITY: CLASS-WEIGHT SENSITIVITY (no downsampling) ####

base_recipe_unweighted <- recipes::recipe(lbw ~ ., data = train_df) %>%
  recipes::step_novel(recipes::all_nominal_predictors()) %>%
  recipes::step_impute_mode(recipes::all_nominal_predictors()) %>%
  recipes::step_impute_median(recipes::all_numeric_predictors()) %>%
  recipes::step_dummy(recipes::all_nominal_predictors(), one_hot = FALSE) %>%
  recipes::step_zv(recipes::all_predictors()) %>%
  recipes::step_normalize(recipes::all_numeric_predictors())

set.seed(42)
fit_rf_unw <- caret::train(
  base_recipe_unweighted, data = train_df,
  method = "rf", tuneGrid = rf_grid,
  metric = "ROC", ntree = 1000,
  importance = TRUE, trControl = ctrl
)

set.seed(42)
fit_xgb_unw <- caret::train(
  base_recipe_unweighted, data = train_df,
  method = "xgbTree", tuneGrid = xgb_grid,
  metric = "ROC", trControl = ctrl, verbose = FALSE
)

# Predict on RAW test_predictors (so caret can apply its own recipe internally)
p_rf_unw  <- predict(fit_rf_unw,  newdata = test_predictors, type = "prob")[, "LBW"]
p_xgb_unw <- predict(fit_xgb_unw, newdata = test_predictors, type = "prob")[, "LBW"]

get_youden_thr <- function(fit) {
  best <- fit$bestTune
  p <- fit$pred
  for (v in names(best)) p <- p[p[[v]] == best[[v]], ]
  p <- p[order(p$rowIndex), ]
  p <- p[!duplicated(p$rowIndex), ]
  obs  <- ifelse(p$obs == "LBW", 1, 0)
  prob <- p$LBW
  r <- pROC::roc(obs, prob, levels = c(0, 1), direction = "<", quiet = TRUE)
  as.numeric(pROC::coords(r, x = "best", best.method = "youden",
                          ret = "threshold")$threshold)
}

thr_rf_unw  <- get_youden_thr(fit_rf_unw)
thr_xgb_unw <- get_youden_thr(fit_xgb_unw)

cat("\nYouden thresholds (unweighted models):\n")
cat("  RF (unweighted)  =", round(thr_rf_unw, 3), "\n")
cat("  XGB (unweighted) =", round(thr_xgb_unw, 3), "\n")

sens_unweighted <- dplyr::bind_rows(
  data.frame(
    Model    = "RF (no weighting)",
    Metric   = names(calc_metrics(actual_test, p_rf_unw, thr = thr_rf_unw)),
    Estimate = as.numeric(calc_metrics(actual_test, p_rf_unw, thr = thr_rf_unw))
  ),
  data.frame(
    Model    = "XGB (no weighting)",
    Metric   = names(calc_metrics(actual_test, p_xgb_unw, thr = thr_xgb_unw)),
    Estimate = as.numeric(calc_metrics(actual_test, p_xgb_unw, thr = thr_xgb_unw))
  )
)

sens_primary <- dplyr::bind_rows(
  data.frame(
    Model    = "RF (class-weighted)",
    Metric   = names(eval_recal[["RandomForest"]]$point),
    Estimate = as.numeric(eval_recal[["RandomForest"]]$point)
  ),
  data.frame(
    Model    = "XGB (class-weighted)",
    Metric   = names(eval_recal[["XGBoost"]]$point),
    Estimate = as.numeric(eval_recal[["XGBoost"]]$point)
  )
)

sens_compare <- dplyr::bind_rows(sens_unweighted, sens_primary) %>%
  dplyr::mutate(Estimate = round(Estimate, 3)) %>%
  tidyr::pivot_wider(names_from = Model, values_from = Estimate)

cat("\n=== CLASS-WEIGHT SENSITIVITY ===\n")
print(sens_compare, width = Inf)

#### SENSITIVITY: BORUTA (supplementary only) ####

set.seed(42)
boruta_fit <- Boruta::Boruta(
  x       = as.data.frame(train_df[, prespecified_predictors, drop = FALSE]),
  y       = train_df$lbw,
  maxRuns = 100,
  doTrace = 0
)

boruta_confirmed <- Boruta::getSelectedAttributes(boruta_fit, withTentative = FALSE)
cat("\nBoruta-confirmed features (sensitivity):\n")
print(boruta_confirmed)

cat("\nPrespecified vs Boruta-confirmed — dropped by Boruta:\n")
print(setdiff(prespecified_predictors, boruta_confirmed))

#### BORUTA VISUALIZATION — ggplot2 ####

if (!exists("label_map")) {
  label_map <- c(
    parity        = "Parity",
    preg_loss     = "Pregnancy loss",
    ANC_visit     = "ANC visits (≥4)",
    internet_use  = "Internet use",
    mat_edu       = "Maternal education",
    age_first_sex = "Age at first sex",
    hh_size_group = "Household size",
    residence     = "Residence",
    hh_religion   = "Religion",
    husb_edu      = "Husband's education",
    mat_age       = "Maternal age",
    mat_working   = "Maternal working",
    health_ins    = "Health insurance",
    IPV           = "IPV justification",
    pbi_cat       = "Birth interval",
    deci_make     = "Decision autonomy",
    mat_age1st    = "Age at first birth",
    preg_pressure = "Pregnancy pressure",
    media         = "Media exposure"
  )
}

stats_b <- Boruta::attStats(boruta_fit)
stats_b$Feature <- rownames(stats_b)
stats_b <- stats_b[order(stats_b$meanImp), ]
stats_b$label <- ifelse(stats_b$Feature %in% names(label_map),
                        label_map[stats_b$Feature],
                        stats_b$Feature)
stats_b$label <- factor(stats_b$label, levels = stats_b$label)

p_boruta <- ggplot(stats_b, aes(x = meanImp, y = label, fill = decision)) +
  geom_col(width = 0.7, colour = "gray30", linewidth = 0.25) +
  geom_errorbarh(aes(xmin = minImp, xmax = maxImp),
                 height = 0.15, colour = "gray40", linewidth = 0.4) +
  scale_fill_manual(values = c(Confirmed = "#2E7D32",
                               Tentative = "#F9A825",
                               Rejected  = "#C62828"),
                    name = "Boruta decision") +
  labs(
    title    = "Boruta feature importance — LBW prediction (Bangladesh)",
    subtitle = "Training data only · 100 random-forest runs",
    x        = "Mean importance (Z-score, with min–max whiskers)",
    y        = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title         = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle      = element_text(hjust = 0.5, color = "gray35", size = 10.5),
    axis.title.x       = element_text(face = "bold"),
    axis.text.y        = element_text(size = 10),
    legend.position    = "bottom",
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank()
  )

print(p_boruta)
ggsave(file.path(out_figure, "Figure_6_Boruta_Feature_Selection_Bangladesh.tiff"),
       p_boruta, width = 10, height = 8, dpi = 300, compression = "lzw")

#### TABLES S7 + S8 — FINAL ####

out_table_bd <- "E:/f drives/Machine learning based/LBW/Second Roudn Revisions/Analysis/Bangladesh/Tables"
if (!dir.exists(out_table_bd)) dir.create(out_table_bd, recursive = TRUE)

stopifnot(exists("sens_compare"), exists("dca_fit"))
cat("sens_compare dims :", dim(sens_compare), "\n")
cat("dca_fit strategies:", paste(unique(as.character(dca_fit$dca$variable)),
                                 collapse = ", "), "\n")

# TABLE S7 — Class-weight (downsampling) sensitivity

metric_labels <- c(
  Accuracy             = "Accuracy",
  Sensitivity          = "Sensitivity",
  Specificity          = "Specificity",
  PPV                  = "PPV",
  NPV                  = "NPV",
  F1                   = "F1-score",
  BalancedAccuracy     = "Balanced accuracy",
  GMean                = "G-mean",
  ROC_AUC              = "ROC-AUC",
  PR_AUC               = "PR-AUC",
  Brier                = "Brier score",
  LogLoss              = "Log loss",
  CalibrationIntercept = "Calibration intercept",
  CalibrationSlope     = "Calibration slope"
)

tab_s7 <- sens_compare %>%
  dplyr::mutate(
    Metric = dplyr::recode(Metric, !!!metric_labels),
    Metric = factor(Metric, levels = unname(metric_labels))
  ) %>%
  dplyr::arrange(Metric) %>%
  dplyr::mutate(Metric = as.character(Metric))

colnames(tab_s7) <- c(
  "Metric",
  "RF (no weighting)",   "XGB (no weighting)",
  "RF (downsampled)",    "XGB (downsampled)"
)

ft_s7 <- flextable::flextable(tab_s7) %>%
  flextable::font(fontname = "Times New Roman", part = "all") %>%
  flextable::fontsize(size = 9.5, part = "all") %>%
  flextable::bold(part = "header") %>%
  flextable::align(align = "left",   j = 1,               part = "all") %>%
  flextable::align(align = "center", j = 2:ncol(tab_s7),  part = "all") %>%
  flextable::border_remove() %>%
  flextable::hline_top(border = officer::fp_border(color = "black", width = 1),
                       part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 0.5),
                          part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 1),
                          part = "body") %>%
  flextable::autofit() %>%
  flextable::set_table_properties(layout = "autofit")

doc_s7 <- officer::read_docx() %>%
  officer::body_add_par(
    "Table S7. Class-imbalance sensitivity analysis: unweighted vs downsampled RF and XGBoost — Bangladesh test set",
    style = "heading 2"
  ) %>%
  flextable::body_add_flextable(ft_s7) %>%
  officer::body_add_par(
    paste0(
      "Note. 'Downsampled' refers to majority-class downsampling applied inside ",
      "training folds (themis::step_downsample, ratio 1:1, skip = TRUE), which ",
      "functions equivalently to class weighting without generating synthetic ",
      "observations (SMOTE was removed from primary analysis). ",
      "Unweighted models were evaluated at their own Youden thresholds; ",
      "downsampled models at recalibrated OOF Youden thresholds. ",
      "Values rounded to 3 decimals."
    ),
    style = "Normal"
  )

print(doc_s7, target = file.path(out_table_bd, "Supplementary_Table_S7_Class_Weight_Sensitivity_Bangladesh.docx"))
cat("Saved Table S7:", file.exists(file.path(out_table_bd, "Supplementary_Table_S7_Class_Weight_Sensitivity_Bangladesh.docx")), "\n")

# TABLE S8 — DCA net benefit

dca_summary <- dca_fit$dca %>%
  dplyr::filter(
    is.finite(net_benefit),
    abs(threshold - 0.10) < 1e-6 |
      abs(threshold - 0.15) < 1e-6 |
      abs(threshold - 0.20) < 1e-6 |
      abs(threshold - 0.25) < 1e-6 |
      abs(threshold - 0.30) < 1e-6 |
      abs(threshold - 0.40) < 1e-6 |
      abs(threshold - 0.50) < 1e-6
  ) %>%
  dplyr::select(variable, threshold, net_benefit)

cat("\ndca_summary rows:", nrow(dca_summary), "\n")
cat("thresholds present:",
    paste(sort(unique(round(dca_summary$threshold, 2))), collapse = ", "), "\n")
cat("strategies present:",
    paste(unique(as.character(dca_summary$variable)), collapse = ", "), "\n")

dca_wide <- dca_summary %>%
  dplyr::mutate(
    variable = dplyr::recode(
      as.character(variable),
      "LR"   = "Logistic regression",
      "DT"   = "Decision tree",
      "RF"   = "Random forest",
      "SVM"  = "Support vector machine",
      "XGB"  = "XGBoost",
      "all"  = "Treat all",
      "All"  = "Treat all",
      "none" = "Treat none",
      "None" = "Treat none"
    ),
    threshold_pct = paste0(round(threshold * 100), "%")
  ) %>%
  dplyr::select(variable, threshold_pct, net_benefit) %>%
  tidyr::pivot_wider(names_from = threshold_pct, values_from = net_benefit) %>%
  dplyr::arrange(variable)

thr_order <- paste0(c(10, 15, 20, 25, 30, 40, 50), "%")
thr_order <- intersect(thr_order, colnames(dca_wide))

dca_wide <- dca_wide %>%
  dplyr::select(variable, dplyr::all_of(thr_order)) %>%
  dplyr::rename(Model = variable)

dca_wide[ , -1] <- lapply(dca_wide[ , -1], function(x) round(x, 3))

cat("\n=== Table S8 preview ===\n")
print(dca_wide, n = Inf)

ft_s8 <- flextable::flextable(dca_wide) %>%
  flextable::font(fontname = "Times New Roman", part = "all") %>%
  flextable::fontsize(size = 9.5, part = "all") %>%
  flextable::bold(part = "header") %>%
  flextable::align(align = "left",   j = 1,                part = "all") %>%
  flextable::align(align = "center", j = 2:ncol(dca_wide), part = "all") %>%
  flextable::border_remove() %>%
  flextable::hline_top(border = officer::fp_border(color = "black", width = 1),
                       part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 0.5),
                          part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 1),
                          part = "body") %>%
  flextable::autofit() %>%
  flextable::set_table_properties(layout = "autofit") %>%
  flextable::set_header_labels(Model = "Model")

doc_s8 <- officer::read_docx() %>%
  officer::body_add_par(
    "Table S8. Decision curve analysis: net benefit at selected threshold probabilities — Bangladesh (recalibrated probabilities, independent test set)",
    style = "heading 2"
  ) %>%
  flextable::body_add_flextable(ft_s8) %>%
  officer::body_add_par(
    paste0(
      "Note. Columns are threshold probabilities (10%–50%). Net benefit is shown ",
      "for each model, the treat-all strategy, and the treat-none strategy ",
      "(net benefit = 0). Higher net benefit indicates greater clinical utility ",
      "at that threshold."
    ),
    style = "Normal"
  )

print(doc_s8, target = file.path(out_table_bd, "Supplementary_Table_S8_DCA_Net_Benefit_Bangladesh.docx"))
cat("Saved Table S8:", file.exists(file.path(out_table_bd, "Supplementary_Table_S8_DCA_Net_Benefit_Bangladesh.docx")), "\n")

#### VERIFY ####

cat("\n=== Final output verification ===\n")
cat("Table S7 :", file.exists(file.path(out_table_bd, "Supplementary_Table_S7_Class_Weight_Sensitivity_Bangladesh.docx")), "\n")
cat("Table S8 :", file.exists(file.path(out_table_bd, "Supplementary_Table_S8_DCA_Net_Benefit_Bangladesh.docx")), "\n")
cat("\nOutput folder:", out_table_bd, "\n")

cat("\n=== Table S7 preview ===\n"); print(tab_s7, n = Inf)
cat("\n=== Table S8 preview ===\n"); print(dca_wide, n = Inf)




