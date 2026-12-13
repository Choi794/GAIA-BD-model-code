# ============================================================
# GAIA-BD Incidence XGBoost - Random Nested 5 x 5 CV
# Outer: Random stratified 5-fold CV for performance evaluation
# Inner: Random stratified 5-fold CV within each outer training set
#        for hyperparameter tuning
# ============================================================

rm(list = ls())
library(data.table)
library(xgboost)
library(caret)
library(ggplot2)
library(ggExtra)

# 1. Configuration
input_file <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/data/Incidence_covariate_new14.csv"
output_dir <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/data/XGBoost/Incidence_final/Original_CV3_3"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
seed <- 88779L
outer_k <- 5L
inner_k <- 5L
nthreads <- 4L  
max_rounds <- 500L
early_stopping_rounds <- 20L

independent_vars <- c(
  "GDP", "BC20", "AC", "AS", paste0("BC", 1:19),
  "dx", "dxx", "dy", "dyy", "EL", "BC21", "HF", "PC",
  "RO", "SL", "TC", "TP", "TR", "BD", "CL", "OC",
  "pH", "EC", "CN", "N2"
)
dependent_var <- "log_NO"
model_vars <- c(dependent_var, independent_vars)
stopifnot(!anyDuplicated(independent_vars))


full_grid <- FALSE
if (full_grid) {
  tune_grid <- expand.grid(
    eta = c(0.01, 0.05, 0.1), max_depth = c(4L, 6L, 8L),
    min_child_weight = c(1, 5, 10), subsample = c(0.6, 0.8, 1),
    colsample_bytree = c(0.6, 0.8, 1)
  )
} else {
  tune_grid <- expand.grid(
    eta = c(0.03, 0.1), max_depth = c(4L, 6L, 8L),
    min_child_weight = c(1, 5), subsample = c(0.8, 1),
    colsample_bytree = c(0.8, 1)
  )  
}
cat("XGBoost tuning combinations:", nrow(tune_grid), "\n")

# 2. Filter complete cases for model variables
raw_data <- fread(input_file)
stopifnot(all(c("NO", independent_vars) %in% names(raw_data)))
stopifnot(is.numeric(raw_data$NO))
stopifnot(all(is.na(raw_data$NO) | (is.finite(raw_data$NO) & raw_data$NO >= 0)))
raw_data[, log_NO := log1p(NO)]
stopifnot(all(vapply(raw_data[, ..model_vars], is.numeric, logical(1))))
keep <- complete.cases(raw_data[, ..model_vars]) &
  Reduce(`&`, lapply(raw_data[, ..model_vars], is.finite))
data <- copy(raw_data[keep])
data[, sourceRow := which(keep)]
stopifnot(nrow(data) >= outer_k * inner_k)
cat("Rows before filtering:", nrow(raw_data), "\n")
cat("Rows after filtering:", nrow(data), "\n")
X <- as.matrix(data[, ..independent_vars]); storage.mode(X) <- "double"
y <- data[[dependent_var]]
stopifnot(all(is.finite(X)), all(is.finite(y)))

# 3. Random stratified outer folds (caret::createFolds).
set.seed(seed)
outer_folds <- caret::createFolds(y, k = outer_k, returnTrain = FALSE)
outer_fold_id <- integer(nrow(data))
for (f in seq_along(outer_folds)) outer_fold_id[outer_folds[[f]]] <- f
stopifnot(all(outer_fold_id > 0L),
          length(unlist(outer_folds)) == nrow(data),
          !anyDuplicated(unlist(outer_folds)),
          setequal(unlist(outer_folds), seq_len(nrow(data))))
data[, OuterFold := outer_fold_id]
assignment_cols <- intersect(c("sourceRow", "hexID", "country", "OuterFold"), names(data))
fwrite(data[, ..assignment_cols],
       file.path(output_dir, "XGBoost_Random_Nested_Hexagon_Fold_Assignments.csv"))


tune_xgb <- function(X_train, y_train) {
  set.seed(seed)
  val_folds <- caret::createFolds(y_train, k = inner_k, returnTrain = FALSE)
  stopifnot(length(unlist(val_folds)) == length(y_train),
            !anyDuplicated(unlist(val_folds)))
  dtrain <- xgb.DMatrix(data = X_train, label = y_train)
  tuning <- vector("list", nrow(tune_grid))
  tuning_start_time <- Sys.time()
  for (i in seq_len(nrow(tune_grid))) {
    params <- list(
      objective = "reg:squarederror", eval_metric = "rmse",
      eta = tune_grid$eta[i], max_depth = as.integer(tune_grid$max_depth[i]),
      min_child_weight = tune_grid$min_child_weight[i],
      subsample = tune_grid$subsample[i],
      colsample_bytree = tune_grid$colsample_bytree[i],
      nthread = nthreads, seed = as.integer(seed)
    )
    set.seed(seed)
    cv <- xgb.cv(
      params = params, data = dtrain, nrounds = max_rounds,
      folds = val_folds, early_stopping_rounds = early_stopping_rounds,
      maximize = FALSE, verbose = 0, showsd = TRUE
    )
    
    best_iteration <- as.integer(cv$best_iteration)
    if (length(best_iteration) != 1L || is.na(best_iteration))
      stop("Could not identify best_iteration for parameter set ", i)
    eval_log <- as.data.table(cv$evaluation_log)
    rmse_col <- grep("^test.*rmse.*mean$", names(eval_log), value = TRUE)
    if (length(rmse_col) != 1L) stop("Unexpected xgb.cv metric columns: ", paste(names(eval_log), collapse = ", "))
    best_rmse <- eval_log[[rmse_col]][best_iteration]
    tuning[[i]] <- data.table(tune_grid[i, ], best_iteration = best_iteration,
                              InnerCV_RMSE = best_rmse)
    if (i %% 10L == 0L || i == nrow(tune_grid)) {
      elapsed_sec <- as.numeric(
        difftime(Sys.time(), tuning_start_time, units = "secs")
      )
      
      eta_sec <- elapsed_sec / i * (nrow(tune_grid) - i)
      
      cat(sprintf(
        "  Tuned %d / %d parameter sets (%.0f%%) | elapsed: %.1f min | ETA: %.1f min\n",
        i, nrow(tune_grid),
        100 * i / nrow(tune_grid),
        elapsed_sec / 60,
        eta_sec / 60
      ))
      
      flush.console()
    }
  }
  results <- rbindlist(tuning)
  setorder(results, InnerCV_RMSE, best_iteration)
  list(best = results[1L], results = results)
}

# 4. Nested random evaluation
all_predictions <- vector("list", outer_k)
all_tuning <- vector("list", outer_k)

all_fold_performance <- vector("list", outer_k)
all_importance <- vector("list", outer_k)
for (f in seq_len(outer_k)) {
  cat("\n========== OUTER FOLD", f, "/", outer_k, "==========\n")
  test_idx <- outer_folds[[f]]
  train_idx <- setdiff(seq_len(nrow(data)), test_idx)
  stopifnot(length(intersect(train_idx, test_idx)) == 0L)
  tuned <- tune_xgb(X[train_idx, , drop = FALSE], y[train_idx])
  best <- tuned$best
  params <- list(
    objective = "reg:squarederror", eval_metric = "rmse",
    eta = best$eta, max_depth = as.integer(best$max_depth),
    min_child_weight = best$min_child_weight,
    subsample = best$subsample, colsample_bytree = best$colsample_bytree,
    nthread = nthreads, seed = as.integer(seed)
  )
  set.seed(seed)
  model <- xgb.train(params = params,
                     data = xgb.DMatrix(X[train_idx, , drop = FALSE], label = y[train_idx]),
                     nrounds = as.integer(best$best_iteration), verbose = 0)
  pred <- as.numeric(predict(model, xgb.DMatrix(X[test_idx, , drop = FALSE])))
  obs <- y[test_idx]
  stopifnot(length(pred) == length(test_idx), all(is.finite(pred)))
  fold_pred <- data.table(rowIndex = test_idx, sourceRow = data$sourceRow[test_idx],
                          OuterFold = f, obs = obs, pred = pred)
  if ("country" %in% names(data)) fold_pred[, country := data$country[test_idx]]
  if ("hexID" %in% names(data)) fold_pred[, hexID := data$hexID[test_idx]]
  all_predictions[[f]] <- fold_pred
  all_tuning[[f]] <- copy(tuned$results)[, OuterFold := f]
  
  sst <- sum((obs - mean(obs))^2)
  all_fold_performance[[f]] <- data.table(
    OuterFold = f, N = length(obs),
    R2 = if (sst > 0) 1 - sum((obs - pred)^2) / sst else NA_real_,
    RMSE = sqrt(mean((obs - pred)^2)), MAE = mean(abs(obs - pred))
  )
  imp <- xgb.importance(model = model, feature_names = independent_vars)
  if (nrow(imp)) all_importance[[f]] <- as.data.table(imp)[, OuterFold := f]
  cat(sprintf("Fold %d: N=%d | best rounds=%d | R2=%.4f | RMSE=%.4f | MAE=%.4f\n",
              f, length(obs), best$best_iteration,
              all_fold_performance[[f]]$R2, all_fold_performance[[f]]$RMSE,
              all_fold_performance[[f]]$MAE))
}

# 5. Save predictions and pooled out-of-fold performance
cv_predictions <- rbindlist(all_predictions)
setorder(cv_predictions, rowIndex)
stopifnot(nrow(cv_predictions) == nrow(data),
          identical(cv_predictions$rowIndex, seq_len(nrow(data))))
prefix <- "XGBoost_Original_CV_"
fwrite(cv_predictions, file.path(output_dir, paste0(prefix, "Predictions.csv")))
fwrite(rbindlist(all_tuning), file.path(output_dir, paste0(prefix, "Inner_Tuning_Results.csv")))


if (length(Filter(Negate(is.null), all_importance)))
  fwrite(rbindlist(all_importance), file.path(output_dir, paste0(prefix, "OuterFold_Variable_Importance.csv")))

actual <- cv_predictions$obs
predicted <- cv_predictions$pred
sst <- sum((actual - mean(actual))^2)
R2 <- if (sst > 0) 1 - sum((actual - predicted)^2) / sst else NA_real_
RMSE <- sqrt(mean((actual - predicted)^2))
MAE <- mean(abs(actual - predicted))
Correlation_R2 <- if (sd(actual) > 0 && sd(predicted) > 0)
  cor(actual, predicted)^2 else NA_real_
overall <- data.table(
  Model = "XGBoost", Method = "Random Nested 5x5-fold CV", N = length(actual),
  R2 = R2, RMSE = RMSE, MAE = MAE,
  Correlation_R2 = Correlation_R2, OuterFolds = outer_k, InnerFolds = inner_k
)
print(overall)
fwrite(overall, file.path(output_dir, paste0(prefix, "Overall_Performance.csv")))

# 6. Observed vs. Predicted Plot with Marginal Density Distributions
plot_data <- data.frame(Actual = actual, Predicted = predicted)

metric_label <- sprintf("R²   = %.2f\nRMSE = %.2f\nMAE  = %.2f", R2, RMSE, MAE)

p <- ggplot(plot_data, aes(x = Predicted, y = Actual)) +
  geom_point(color = "steelblue", alpha = 0.5, size = 2) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              color = "firebrick4", linewidth = 1.2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              color = "black", linewidth = 1) +
  annotate("text", x = 18.5,
           y = -4.1,
           label = metric_label, size = 10, hjust = 1, vjust = 0,
           lineheight = 1.1) +
  scale_x_continuous(
    breaks = c(-5, 0, 5, 10, 15),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    breaks = c(-5, 0, 5, 10, 15),
    expand = c(0, 0)
  ) +
  coord_fixed(ratio = 1, xlim = c(-5, 19.5), ylim = c(-5, 19.5),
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

jpeg(file.path(output_dir, "XGBoost_Random_CV_Density_incidence2.jpg"),
     width = 10, height = 10, units = "in", res = 600)
print(p_marginal)
dev.off()


cat("\nFinished. Results saved to:", output_dir, "\n")
