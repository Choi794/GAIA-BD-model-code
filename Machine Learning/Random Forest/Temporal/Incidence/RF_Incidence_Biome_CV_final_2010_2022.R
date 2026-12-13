# ============================================================
# GAIA-BD Incidence Random Forest (2010-2022) - Leave-One-Biome-Out Nested CV
# Outer: Hold out one biome per fold for performance evaluation
# Inner: Random stratified 5-fold CV within each outer training set
#        for hyperparameter tuning
# ============================================================
rm(list = ls())
library(data.table)
library(ranger)
library(caret)
library(ggplot2)
library(ggExtra)

input_file <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/temporal/RF_incidence/Incidence_covariate_new14_2010_2022.csv"
output_dir <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/temporal/RF_incidence/RF_incidence_results_new14/Biome_CV4"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
seed <- 88779L
inner_k <- 5L
num_trees <- 500L
include_BM_zero <- FALSE

independent_vars <- c(
  "GDP", "BC20", "AC", "AS", paste0("BC", 1:19),
  "dx", "dxx", "dy", "dyy", "EL", "BC21", "HF", "PC",
  "RO", "SL", "TC", "TP", "TR", "BD", "CL", "OC",
  "pH", "EC", "CN", "N2"
)
dependent_var <- "log_NO_new"
model_vars <- c(dependent_var, independent_vars)
tune_grid <- expand.grid(
  mtry = c(2, 4, 6, 8, 10),
  splitrule = "variance",
  min.node.size = c(1, 3, 5)
)
stopifnot(!anyDuplicated(independent_vars), max(tune_grid$mtry) <= length(independent_vars))

# 1. Read and inspect BM before filtering
raw <- fread(input_file)
stopifnot(all(c("NO_new", "BM", independent_vars) %in% names(raw)))
stopifnot(is.numeric(raw$NO_new), all(is.na(raw$NO_new) | (is.finite(raw$NO_new) & raw$NO_new >= 0)))
cat("Rows in input:", nrow(raw), "\n")
cat("BM distribution before filtering (NA included):\n")
print(raw[, .N, by = BM][order(BM)])
raw[, log_NO_new := log1p(NO_new)]

# 2. Keep exactly the same complete-case model-variable rule as Random CV.
#    BM is a grouping label, NOT a predictor.
keep_model <- complete.cases(raw[, ..model_vars]) &
  Reduce(`&`, lapply(raw[, ..model_vars], function(x) is.numeric(x) & is.finite(x)))
model_complete <- raw[keep_model]
cat("Rows after model-variable filtering:", nrow(model_complete), "\n")
cat("BM missing after model-variable filtering:", sum(is.na(model_complete$BM)), "\n")

# Rows with no biome cannot be assigned to a held-out biome.
data <- model_complete[!is.na(BM) & is.finite(BM)]
if (!include_BM_zero) data <- data[BM != 0]
cat("Rows available for biome CV:", nrow(data), "\n")
cat("BM distribution used in CV:\n")
biome_counts <- data[, .(N = .N), by = BM][order(BM)]
print(biome_counts)
fwrite(biome_counts, file.path(output_dir, "Biome_CV_Biome_Counts.csv"))

biomes <- sort(unique(data$BM))
stopifnot(length(biomes) >= 2, all(data$BM %in% biomes))
model_formula <- reformulate(independent_vars, response = dependent_var)
model_data <- as.data.frame(data[, ..model_vars])

# 3. Outer leave-one-biome-out loop
all_predictions <- vector("list", length(biomes))
all_tuning <- vector("list", length(biomes))

all_fold_performance <- vector("list", length(biomes))

for (i in seq_along(biomes)) {
  held_out <- biomes[i]
  cat("\n========== HELD-OUT BIOME", held_out, "(", i, "of", length(biomes), ") ==========\n")
  test_idx <- which(data$BM == held_out)
  train_idx <- which(data$BM != held_out)
  stopifnot(length(test_idx) > 0, length(train_idx) >= inner_k,
            length(intersect(train_idx, test_idx)) == 0,
            !any(data$BM[train_idx] == held_out))
  outer_train <- model_data[train_idx, , drop = FALSE]
  outer_test <- model_data[test_idx, , drop = FALSE]

  # Inner tuning uses only outer-training data (same random 5-fold scheme
  # as the provided original script). No held-out biome enters tuning.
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
  pred <- as.numeric(predict(tuned, newdata = outer_test))
  obs <- outer_test[[dependent_var]]
  all_predictions[[i]] <- data.table(
    rowIndex = test_idx, OuterFold = i, HeldOutBiome = held_out,
    obs = obs, pred = pred
  )
  all_tuning[[i]] <- as.data.table(tuned$results)[, `:=`(OuterFold = i, HeldOutBiome = held_out)]
  
  sst <- sum((obs - mean(obs))^2)
  all_fold_performance[[i]] <- data.table(
    OuterFold = i, HeldOutBiome = held_out, N = length(obs),
    R2 = if (sst > 0) 1 - sum((obs - pred)^2) / sst else NA_real_,
    RMSE = sqrt(mean((obs - pred)^2)),
    MAE = mean(abs(obs - pred))
  )
  cat(sprintf("BM %s: N=%d | mtry=%d | R2=%.4f | RMSE=%.4f | MAE=%.4f\n",
              held_out, length(obs), tuned$bestTune$mtry,
              all_fold_performance[[i]]$R2,
              all_fold_performance[[i]]$RMSE,
              all_fold_performance[[i]]$MAE))
}

# 4. Pool outer-test predictions (each retained hexagon predicted once)
cv_predictions <- rbindlist(all_predictions)
setorder(cv_predictions, rowIndex)
stopifnot(nrow(cv_predictions) == nrow(model_data),
          uniqueN(cv_predictions$rowIndex) == nrow(model_data),
          identical(cv_predictions$rowIndex, seq_len(nrow(model_data))))
if ("hexID" %in% names(data)) cv_predictions[, hexID := data$hexID[rowIndex]]
if ("country" %in% names(data)) cv_predictions[, country := data$country[rowIndex]]
fwrite(cv_predictions, file.path(output_dir, "Biome_CV_Predictions.csv"))
fwrite(rbindlist(all_tuning), file.path(output_dir, "Biome_CV_Inner_Tuning_Results.csv"))



actual <- cv_predictions$obs
predicted <- cv_predictions$pred
sst <- sum((actual - mean(actual))^2)
R2 <- if (sst > 0) 1 - sum((actual - predicted)^2) / sst else NA_real_
RMSE <- sqrt(mean((actual - predicted)^2))
MAE <- mean(abs(actual - predicted))
Correlation_R2 <- if (sd(actual) > 0 && sd(predicted) > 0) cor(actual, predicted)^2 else NA_real_
overall <- data.table(
  Method = "Leave-One-Biome-Out Spatial Block CV",
  N = length(actual), R2 = R2, RMSE = RMSE, MAE = MAE,
  Correlation_R2 = Correlation_R2,
  OuterFolds = length(biomes), InnerFolds = inner_k,
  NumTrees = num_trees, IncludeBMZero = include_BM_zero
)
print(overall)
fwrite(overall, file.path(output_dir, "Biome_CV_Overall_Performance.csv"))

# 5. Observed vs. Predicted Plot with Marginal Density Distributions

plot_data <- data.frame(Actual = actual, Predicted = predicted)

metric_label <- sprintf("R²   = %.2f\nRMSE = %.2f\nMAE  = %.2f", R2, RMSE, MAE)

p <- ggplot(plot_data, aes(x = Predicted, y = Actual)) +
  geom_point(color = "steelblue", alpha = 0.5, size = 2) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              color = "firebrick4", linewidth = 1.2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              color = "black", linewidth = 1) +
  annotate("text", x = 17.3, y = 0,
           label = metric_label, size = 10,
           hjust = 1, vjust = 0, lineheight = 1.1) +
  scale_x_continuous(
    breaks = c(0, 5, 10, 15),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    breaks = c(0, 5, 10, 15),
    expand = c(0, 0)
  ) +
  coord_fixed(ratio = 1,
              xlim = c(-1, 18), ylim = c(-1, 18),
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

jpeg(file.path(output_dir, "RF_Biome_CV_Density_incidence2.jpg"),
     width = 10, height = 10, units = "in", res = 600)

print(p_marginal)

dev.off()

cat("\nFinished. Results saved to:", output_dir, "\n")
