# ============================================================
# GAIA-BD Incidence Support Vector Regression - Leave-One-Biome-Out Nested CV
# Outer: Hold out one biome per fold for performance evaluation
# Inner: Random stratified 5-fold CV within each outer training set
#        for hyperparameter tuning
# ============================================================

rm(list = ls())
library(data.table)
library(caret)
library(kernlab)       
library(ggplot2)
library(ggExtra)


# 1. Settings
input_file <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/data/Incidence_covariate_new14.csv"
output_dir <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/data/SVR/incidence_final/Biome_CV3_3"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
seed <- 88779L
include_BM_zero <- FALSE  
inner_k <- 5L

tune_grid <- expand.grid(sigma = c(0.01, 0.05, 0.1), C = 2^(2:5))



independent_vars <- c(
  "GDP", "BC20", "AC", "AS", paste0("BC", 1:19),
  "dx", "dxx", "dy", "dyy", "EL", "BC21", "HF", "PC",
  "RO", "SL", "TC", "TP", "TR", "BD", "CL", "OC",
  "pH", "EC", "CN", "N2"
)
dependent_var <- "log_NO"
model_vars <- c(dependent_var, independent_vars)
stopifnot(!anyDuplicated(independent_vars))

# 2. Load data and match RF eligibility rules
raw_data <- fread(input_file)
stopifnot(all(c("NO", "BM", independent_vars) %in% names(raw_data)))
stopifnot(is.numeric(raw_data$NO))
stopifnot(all(is.na(raw_data$NO) | (is.finite(raw_data$NO) & raw_data$NO >= 0)))
raw_data[, log_NO := log1p(NO)]

stopifnot(all(vapply(raw_data[, ..model_vars], is.numeric, logical(1))))
complete_numeric <- complete.cases(raw_data[, ..model_vars]) &
  Reduce(`&`, lapply(raw_data[, ..model_vars], is.finite))
cat("Rows with complete model variables:", sum(complete_numeric), "\n")
keep <- complete_numeric
model_complete <- copy(raw_data[keep])

data <- copy(model_complete[!is.na(BM) & is.finite(BM)])
if (!include_BM_zero) data <- data[BM != 0]
biomes <- sort(unique(data$BM))
outer_k <- length(biomes)
stopifnot(outer_k >= 2L, nrow(data) > outer_k * inner_k)

eligible_raw_rows <- which(keep & !is.na(raw_data$BM) & is.finite(raw_data$BM) &
                           (include_BM_zero | raw_data$BM != 0))
data[, sourceRow := eligible_raw_rows]
stopifnot(length(eligible_raw_rows) == nrow(data))
cat("Rows used:", nrow(data), "\n")
model_data <- as.data.frame(data[, ..model_vars])
model_formula <- reformulate(independent_vars, response = dependent_var)


outer_folds <- lapply(biomes, function(b) which(data$BM == b))
names(outer_folds) <- as.character(biomes)
data[, OuterFold := match(BM, biomes)]
stopifnot(all(data$OuterFold > 0), length(unlist(outer_folds)) == nrow(data),
          !anyDuplicated(unlist(outer_folds)))
biome_counts <- data[, .(N = .N), by = BM][order(BM)]
fwrite(biome_counts, file.path(output_dir, "Biome_CV_Biome_Counts.csv"))
fwrite(data[, intersect(c("sourceRow", "hexID", "country", "BM", "OuterFold"), names(data)), with = FALSE],
       file.path(output_dir, "Biome_CV_Fold_Assignments.csv"))

# 4. Nested outer evaluation
all_predictions <- vector("list", outer_k)
all_tuning <- vector("list", outer_k)

all_fold_performance <- vector("list", outer_k)
cv_start <- Sys.time()
for (f in seq_len(outer_k)) {
  fold_start <- Sys.time()
  cat("\n========== OUTER FOLD", f, "/", outer_k, "==========\n")
  held_out <- biomes[f]
  test_idx <- outer_folds[[f]]
  train_idx <- which(data$BM != held_out)
  stopifnot(length(intersect(test_idx, train_idx)) == 0L)
  outer_train <- model_data[train_idx, , drop = FALSE]
  outer_test <- model_data[test_idx, , drop = FALSE]
  set.seed(seed)
  inner_folds <- createFolds(outer_train[[dependent_var]], k = inner_k, returnTrain = FALSE)
  inner_index_out <- lapply(inner_folds, as.integer)
  inner_index <- lapply(inner_index_out, function(ix) setdiff(seq_len(nrow(outer_train)), ix))
  inner_control <- trainControl(
    method = "cv", number = inner_k,
    index = inner_index, indexOut = inner_index_out,
    savePredictions = "final", returnResamp = "all",
    allowParallel = FALSE
  )
  
  set.seed(seed)
  tuned <- caret::train(
    model_formula, data = outer_train,
    method = "svmRadial", preProcess = c("center", "scale"),
    tuneGrid = tune_grid, trControl = inner_control,
    metric = "RMSE"
  )
  pred <- as.numeric(predict(tuned, newdata = outer_test))
  obs <- outer_test[[dependent_var]]
  stopifnot(length(pred) == length(obs), all(is.finite(pred)))
  fold_pred <- data.table(
    rowIndex = test_idx, sourceRow = data$sourceRow[test_idx],
    OuterFold = f, BM = held_out, obs = obs, pred = pred
  )
  if ("hexID" %in% names(data)) fold_pred[, hexID := data$hexID[test_idx]]
  if ("country" %in% names(data)) fold_pred[, country := data$country[test_idx]]
  
  all_predictions[[f]] <- fold_pred
  all_tuning[[f]] <- as.data.table(tuned$results)[, OuterFold := f]
  
  sst <- sum((obs - mean(obs))^2)
  all_fold_performance[[f]] <- data.table(
    OuterFold = f, BM = held_out, N = length(obs),
    R2 = if (sst > 0) 1 - sum((obs - pred)^2) / sst else NA_real_,
    RMSE = sqrt(mean((obs - pred)^2)), MAE = mean(abs(obs - pred))
  )
  elapsed <- as.numeric(difftime(Sys.time(), cv_start, units = "secs"))
  eta <- if (f < outer_k) elapsed / f * (outer_k - f) else 0
  cat(sprintf(
    "Fold %d: N=%d | best sigma=%.3f | best C=%.0f | R2=%.4f | RMSE=%.4f | MAE=%.4f\n",
    f, length(obs), tuned$bestTune$sigma, tuned$bestTune$C,
    all_fold_performance[[f]]$R2,
    all_fold_performance[[f]]$RMSE, all_fold_performance[[f]]$MAE
  ))
  cat(sprintf("Fold time: %.1f min | Approx. CV ETA: %.1f min\n",
              as.numeric(difftime(Sys.time(), fold_start, units = "mins")), eta / 60))
}

# 5. Pooled outer-test performance (not mean of fold R2)
cv_predictions <- rbindlist(all_predictions)
setorder(cv_predictions, rowIndex)
stopifnot(nrow(cv_predictions) == nrow(model_data),
          uniqueN(cv_predictions$rowIndex) == nrow(model_data),
          identical(cv_predictions$rowIndex, seq_len(nrow(model_data))))
fwrite(cv_predictions, file.path(output_dir, "Biome_CV_Predictions.csv"))
fwrite(rbindlist(all_tuning), file.path(output_dir, "Biome_CV_Inner_Tuning_Results.csv"))

actual <- cv_predictions$obs
predicted <- cv_predictions$pred
sst <- sum((actual - mean(actual))^2)
R2 <- if (sst > 0) 1 - sum((actual - predicted)^2) / sst else NA_real_
RMSE <- sqrt(mean((actual - predicted)^2))
MAE <- mean(abs(actual - predicted))
Correlation_R2 <- if (sd(actual) > 0 && sd(predicted) > 0)
  cor(actual, predicted)^2 else NA_real_
overall <- data.table(
  Method = "Leave-One-Biome-Out Nested CV", Model = "SVR", N = length(actual),
  R2 = R2, RMSE = RMSE, MAE = MAE, Correlation_R2 = Correlation_R2,
  OuterFolds = outer_k, InnerFolds = inner_k, IncludeBMZero = include_BM_zero
)
fwrite(overall, file.path(output_dir, "Biome_CV_Overall_Performance.csv"))
print(overall)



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

jpeg(file.path(output_dir, "SVR_Biome_CV_Density_incidence.jpg"),
     width = 10, height = 10, units = "in", res = 600)
print(p_marginal)
dev.off()


cat("\nFinished. Results saved to:", output_dir, "\n")
