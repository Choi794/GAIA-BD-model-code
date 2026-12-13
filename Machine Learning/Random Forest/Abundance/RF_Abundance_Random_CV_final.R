# ============================================================
# GAIA-BD Abundance Random Forest - Random Nested 5-fold CV
# Outer: independent performance evaluation (5 folds)
# Inner: hyperparameter tuning (5 folds within outer training)
# ============================================================
rm(list = ls())
library(data.table)
library(ranger)
library(caret)
library(ggplot2)
library(ggExtra)

# 1. Configuration
input_file <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/data/Abundance_covariate_new14.csv"
output_dir <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/data/RandomForest/abundance_final/Original_CV3_888"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
seed <- 88779L
outer_k <- 5L
inner_k <- 5L
num_trees <- 500L  

independent_vars <- c(
  "GDP", "BC20", "AC", "AS", paste0("BC", 1:19),
  "dx", "dxx", "dy", "dyy", "EL", "BC21", "HF", "PC",
  "RO", "SL", "TC", "TP", "TR", "BD", "CL", "OC",
  "pH", "EC", "CN", "N2"
)
dependent_var <- "log_NO"
model_vars <- c(dependent_var, independent_vars)
tune_grid <- expand.grid(
  mtry = c(2, 4, 6, 8, 10),
  splitrule = "variance",
  min.node.size = c(1, 3, 5)
)
stopifnot(!anyDuplicated(independent_vars), max(tune_grid$mtry) <= length(independent_vars))

# 2. Read and filter on model variables only
data <- fread(input_file)
stopifnot(all(c("NO", independent_vars) %in% names(data)))
stopifnot(is.numeric(data$NO))
stopifnot(all(is.na(data$NO) | (is.finite(data$NO) & data$NO >= 0)))
data[, log_NO := log1p(NO)]
keep <- complete.cases(data[, ..model_vars]) &
  Reduce(`&`, lapply(data[, ..model_vars], function(x) is.numeric(x) & is.finite(x)))
cat("Rows before filtering:", nrow(data), "\n")
cat("Rows excluded for incomplete model variables:", sum(!keep), "\n")
data <- data[keep]
stopifnot(nrow(data) >= outer_k * inner_k)
cat("Rows after filtering:", nrow(data), "\n")
cat("Excluded rows:", sum(!keep), "\n")
if ("hexID" %in% names(data)) stopifnot(!anyDuplicated(data$hexID))
model_data <- as.data.frame(data[, ..model_vars])
model_formula <- reformulate(independent_vars, response = dependent_var)

# 3. Outer random stratified 5-fold CV (each observation tested exactly once)
set.seed(seed)
outer_folds <- createFolds(model_data[[dependent_var]], k = outer_k, returnTrain = FALSE)
outer_fold_id <- integer(nrow(model_data))
for (f in seq_along(outer_folds)) outer_fold_id[outer_folds[[f]]] <- f
stopifnot(
  all(outer_fold_id > 0),
  setequal(
    unlist(outer_folds),
    seq_len(nrow(model_data))
  ),
  length(unlist(outer_folds)) == nrow(model_data),
  !anyDuplicated(unlist(outer_folds))
)
# 4. Outer loop: Inner CV tuning only on outer training data
all_predictions <- vector("list", outer_k)
all_tuning <- vector("list", outer_k)
all_importance <- vector("list", outer_k)

all_fold_performance <- vector("list", outer_k)

for (f in seq_len(outer_k)) {
  cat("\n================ OUTER FOLD", f, "of", outer_k, "================\n")
  test_idx <- outer_folds[[f]]
  train_idx <- setdiff(seq_len(nrow(model_data)), test_idx)
  outer_train <- model_data[train_idx, , drop = FALSE]
  outer_test <- model_data[test_idx, , drop = FALSE]
  stopifnot(length(intersect(train_idx, test_idx)) == 0L)

  
  set.seed(seed)
  inner_folds <- createFolds(outer_train[[dependent_var]], k = inner_k, returnTrain = FALSE)
  inner_index_out <- lapply(inner_folds, as.integer)
  inner_index <- lapply(inner_index_out, function(ix) setdiff(seq_len(nrow(outer_train)), ix))
  inner_control <- trainControl(
    method = "cv", number = inner_k,
    index = inner_index, indexOut = inner_index_out,
    savePredictions = "final", returnResamp = "all",
    allowParallel = TRUE
  )

  set.seed(seed)
  tuned <- caret::train(
    model_formula, data = outer_train,
    method = "ranger", tuneGrid = tune_grid,
    trControl = inner_control,
    metric = "RMSE", importance = "impurity",
    num.trees = num_trees
  )
  print(tuned$bestTune)
  fold_importance <- ranger::importance(tuned$finalModel)
  
  stopifnot(
    length(fold_importance) == length(independent_vars),
    setequal(names(fold_importance), independent_vars),
    all(is.finite(fold_importance))
  )
  
  all_importance[[f]] <- data.table(
    OuterFold = f,
    Variable = names(fold_importance),
    Importance = unname(fold_importance)
  )
  
  pred <- as.numeric(predict(tuned, newdata = outer_test))
  obs <- outer_test[[dependent_var]]
  all_predictions[[f]] <- data.table(
    rowIndex = test_idx, OuterFold = f,
    obs = obs, pred = pred
  )
  all_tuning[[f]] <- as.data.table(tuned$results)[, OuterFold := f]
  
  sst <- sum((obs - mean(obs))^2)
  all_fold_performance[[f]] <- data.table(
    OuterFold = f, N = length(obs),
    R2 = if (sst > 0) 1 - sum((obs - pred)^2) / sst else NA_real_,
    RMSE = sqrt(mean((obs - pred)^2)), MAE = mean(abs(obs - pred))
  )
  cat(sprintf(
    "Fold %d: N=%d | best mtry=%d | R2=%.4f | RMSE=%.4f | MAE=%.4f\n",
    f, length(obs), tuned$bestTune$mtry,
    all_fold_performance[[f]]$R2,
    all_fold_performance[[f]]$RMSE,
    all_fold_performance[[f]]$MAE
  ))
}

# 5. Pool independent outer-test predictions
cv_predictions <- rbindlist(all_predictions)
setorder(cv_predictions, rowIndex)
stopifnot(nrow(cv_predictions) == nrow(model_data),
          uniqueN(cv_predictions$rowIndex) == nrow(model_data),
          identical(cv_predictions$rowIndex, seq_len(nrow(model_data))))
if ("hexID" %in% names(data)) cv_predictions[, hexID := data$hexID[rowIndex]]
if ("country" %in% names(data)) cv_predictions[, country := data$country[rowIndex]]
fwrite(cv_predictions, file.path(output_dir, "Abundance_Random_CV_Predictions.csv"))
fwrite(rbindlist(all_tuning), file.path(output_dir, "Abundance_Random_CV_Inner_Tuning_Results.csv"))



actual <- cv_predictions$obs
predicted <- cv_predictions$pred
sst <- sum((actual - mean(actual))^2)
R2 <- if (sst > 0) 1 - sum((actual - predicted)^2) / sst else NA_real_
RMSE <- sqrt(mean((actual - predicted)^2))
MAE <- mean(abs(actual - predicted))
Correlation_R2 <- if (sd(actual) > 0 && sd(predicted) > 0) cor(actual, predicted)^2 else NA_real_
overall <- data.table(
  Method = "Random Nested 5x5-fold CV", N = length(actual),
  R2 = R2, RMSE = RMSE, MAE = MAE, Correlation_R2 = Correlation_R2,
  OuterFolds = outer_k, InnerFolds = inner_k, NumTrees = num_trees
)
print(overall)
fwrite(overall, file.path(output_dir, "Abundance_Random_CV_Overall_Performance.csv"))

# 6. Observed vs. Predicted Plot with Marginal Density Distributions

plot_data <- data.frame(Actual = actual, Predicted = predicted)

metric_label <- sprintf("R²   = %.2f\nRMSE = %.2f\nMAE  = %.2f", R2, RMSE, MAE)

p <- ggplot(plot_data, aes(x = Predicted, y = Actual)) +
  geom_point(color = "steelblue", alpha = 0.5, size = 2) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              color = "firebrick4", linewidth = 1.2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              color = "black", linewidth = 1) +
  annotate("text", x = 18.5, y = -4.1,
           label = metric_label, size = 10,
           hjust = 1, vjust = 0, lineheight = 1.1) +
  scale_x_continuous(
    breaks = c(-5, 0, 5, 10, 15),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    breaks = c(-5, 0, 5, 10, 15),
    expand = c(0, 0)
  ) +
  coord_fixed(ratio = 1,
              xlim = c(-5, 19.5),
              ylim = c(-5, 19.5),
              expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 15) +
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    axis.text = element_text(size = 30, color = "black"),
    plot.margin = margin(10, 15, 10, 10)
  )

p_marginal <- ggMarginal(
  p,
  type = "density",
  fill = "skyblue",
  color = "black",
  size = 5
)

print(p_marginal)

jpeg(file.path(output_dir, "RF_Original_CV_Density_abundance2.jpg"),
     width = 10, height = 10, units = "in", res = 600)

print(p_marginal)

dev.off()

cat("\nFinished. Results saved to:", output_dir, "\n")



# 7. Summarize and plot variable importance across outer-fold models
importance_by_fold <- rbindlist(all_importance)

importance_dt <- importance_by_fold[, .(
  Importance = mean(Importance)
), by = Variable]

total_importance <- sum(importance_dt$Importance)
if (!is.finite(total_importance) || total_importance <= 0) {
  stop("Total mean impurity importance must be finite and positive.")
}

setorder(importance_dt, -Importance, Variable)
importance_dt[, ImportancePercent := 100 * Importance / total_importance]
importance_dt[, Rank := seq_len(.N)]
setcolorder(
  importance_dt,
  c("Rank", "Variable", "Importance", "ImportancePercent")
)

importance_dir <- paste0(
  "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/",
  "barplot/abundance"
)
dir.create(importance_dir, recursive = TRUE, showWarnings = FALSE)

fwrite(
  importance_dt,
  file.path(importance_dir, "Abundance_Tuned_RF_Variable_Importance.csv")
)

print(importance_dt, nrows = nrow(importance_dt))


importance_plot_data <- copy(importance_dt)
importance_plot_data[, Variable := factor(Variable, levels = rev(Variable))]

plot_importance <- function(value_col, axis_label) {
  ggplot(
    importance_plot_data,
    aes(x = .data[[value_col]], y = Variable, fill = .data[[value_col]])
  ) +
    geom_col(width = 0.9, show.legend = FALSE) +
    scale_fill_gradient(low = "lightblue", high = "darkblue") +
    labs(x = axis_label, y = "Predictors") +
    theme_minimal(base_size = 13) +
    theme(
      axis.text.y = element_text(size = 10),
      panel.grid.minor = element_blank()
    )
}

p_importance <- plot_importance("Importance", "Mean node impurity importance")
p_percent <- plot_importance("ImportancePercent", "Variable importance (%)")

ggsave(
  filename = file.path(importance_dir, "Abundance_Tuned_RF_Importance.jpeg"),
  plot = p_importance,
  width = 8, height = 10, units = "in", dpi = 300, bg = "white"
)

ggsave(
  filename = file.path(importance_dir, "Abundance_Tuned_RF_Importance_Percent2.jpeg"),
  plot = p_percent,
  width = 8, height = 10, units = "in", dpi = 300, bg = "white"
)

message("Variable importance results saved to: ", importance_dir)

