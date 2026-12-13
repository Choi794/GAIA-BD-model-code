# ============================================================
# GAIA-BD Abundance Random Forest (2010-2022) - Country-Grouped Nested 5 x 5 CV
# Outer: Hold out groups of countries for performance evaluation
# Inner: Use country-grouped 5-fold CV within each outer training set
#        for hyperparameter tuning
# ============================================================

rm(list = ls())
library(data.table)
library(ranger)
library(caret)
library(ggplot2)
library(ggExtra)

# 1. Paths and settings
input_file <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/temporal/RF_abundance/Abundance_covariate_new14_2010_2022.csv"
output_dir <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/temporal/RF_abundance/RF_abundance_results/Country_CV3_3"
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
stopifnot(!anyDuplicated(independent_vars),
          max(tune_grid$mtry) <= length(independent_vars))

# 2. Read and filter
raw_data <- fread(input_file)
stopifnot(all(c("NO", "country", independent_vars) %in% names(raw_data)))
stopifnot(is.numeric(raw_data$NO))
stopifnot(all(is.na(raw_data$NO) | (is.finite(raw_data$NO) & raw_data$NO >= 0)))
raw_data[, country := trimws(as.character(country))]
raw_data[country %in% c("", "NA", "N/A", "NULL"), country := NA_character_]
raw_data[, log_NO := log1p(NO)]
stopifnot(all(vapply(raw_data[, ..model_vars], is.numeric, logical(1))))
complete_numeric <- complete.cases(raw_data[, ..model_vars]) &
  Reduce(`&`, lapply(raw_data[, ..model_vars], is.finite))
cat("Rows with complete model variables (Random CV sample):", sum(complete_numeric), "\n")
cat("Rows with complete model variables but missing country:",
    sum(complete_numeric & is.na(raw_data$country)), "\n")
keep <- complete_numeric & !is.na(raw_data$country)
data <- copy(raw_data[keep])
data[, sourceRow := which(keep)]
stopifnot(nrow(data) > 0, uniqueN(data$country) >= outer_k,
          all(is.finite(data$log_NO)))
cat("Country CV sample:", nrow(data), "hexagons in", uniqueN(data$country), "countries\n")
cat("Rows excluded compared with Random CV sample due to missing country:",
    sum(complete_numeric & is.na(raw_data$country)), "\n")
model_data <- as.data.frame(data[, ..model_vars])
model_formula <- reformulate(independent_vars, response = dependent_var)

# 3. Balanced country folds: whole countries are never split.
#    Same 70% hexagon / 30% country balancing logic as prior Country CV.
make_country_folds <- function(country, k, seed) {
  counts <- data.table(country = as.character(country))[, .(NumHexagons = .N), by = country]
  if (nrow(counts) < k) stop("Too few countries for ", k, " folds")
  set.seed(seed)
  counts <- counts[sample.int(nrow(counts))]
  setorder(counts, -NumHexagons)
  target_hex <- sum(counts$NumHexagons) / k
  target_country <- nrow(counts) / k
  fold_hex <- numeric(k)
  fold_country <- numeric(k)
  counts[, Fold := NA_integer_]
  
  for (i in seq_len(nrow(counts))) {
    n_hex <- counts$NumHexagons[i]
    if (i <= k) {
      f <- i
    } else {
      scores <- vapply(seq_len(k), function(f) {
        new_hex <- fold_hex; new_country <- fold_country
        new_hex[f] <- new_hex[f] + n_hex
        new_country[f] <- new_country[f] + 1
        0.7 * sum((new_hex - target_hex)^2) / target_hex^2 +
          0.3 * sum((new_country - target_country)^2) / target_country^2
      }, numeric(1))
      best <- which(abs(scores - min(scores)) < 1e-12)
      f <- if (length(best) > 1L) sample(best, 1L) else best
    }
    counts$Fold[i] <- f
    fold_hex[f] <- fold_hex[f] + n_hex
    fold_country[f] <- fold_country[f] + 1
  }
  fold_id <- counts$Fold[match(country, counts$country)]
  stopifnot(!anyNA(fold_id), setequal(unique(fold_id), seq_len(k)),
            all(data.table(country = country, Fold = fold_id)[,
              uniqueN(Fold), by = country]$V1 == 1L))
  list(fold_id = fold_id, assignment = counts)
}

outer <- make_country_folds(data$country, outer_k, seed)
data[, OuterFold := outer$fold_id]
fwrite(outer$assignment, file.path(output_dir, "Abundance_Country_Outer_Country_Assignments.csv"))
fold_summary <- data[, .(NumHexagons = .N, NumCountries = uniqueN(country)),
                     by = OuterFold][order(OuterFold)]
fold_summary[, TestPercent := round(100 * NumHexagons / sum(NumHexagons), 2)]
fwrite(fold_summary, file.path(output_dir, "Abundance_Country_Outer_Fold_Summary.csv"))
print(fold_summary)
assignment_cols <- intersect(c("sourceRow", "hexID", "country", "OuterFold"), names(data))
fwrite(data[, ..assignment_cols], file.path(output_dir, "Abundance_Country_Hexagon_Fold_Assignments.csv"))

# 4. Nested outer evaluation; each inner CV contains TRAIN countries only
all_predictions <- vector("list", outer_k)
all_tuning <- vector("list", outer_k)

all_fold_performance <- vector("list", outer_k)
for (f in seq_len(outer_k)) {
  cat("\n========== OUTER FOLD", f, "/", outer_k, "==========\n")
  test_idx <- which(data$OuterFold == f)
  train_idx <- which(data$OuterFold != f)
  train_countries <- unique(data$country[train_idx])
  test_countries <- unique(data$country[test_idx])
  stopifnot(length(intersect(train_idx, test_idx)) == 0L,
            length(intersect(train_countries, test_countries)) == 0L)
  outer_train <- model_data[train_idx, , drop = FALSE]
  outer_test <- model_data[test_idx, , drop = FALSE]
  inner <- make_country_folds(data$country[train_idx], inner_k, seed)
  inner_index_out <- lapply(seq_len(inner_k), function(j) which(inner$fold_id == j))
  inner_index <- lapply(inner_index_out, function(ix)
    setdiff(seq_len(nrow(outer_train)), ix))
  names(inner_index) <- names(inner_index_out) <- paste0("Fold", seq_len(inner_k))
  
  for (j in seq_len(inner_k)) {
    stopifnot(length(intersect(
      unique(data$country[train_idx][inner_index[[j]]]),
      unique(data$country[train_idx][inner_index_out[[j]]])
    )) == 0L)
  }
  inner_control <- trainControl(
    method = "cv", number = inner_k,
    index = inner_index, indexOut = inner_index_out,
    savePredictions = "final", returnResamp = "all", allowParallel = TRUE
  )
  set.seed(seed)
  tuned <- caret::train(
    model_formula, data = outer_train,
    method = "ranger", tuneGrid = tune_grid,
    trControl = inner_control, metric = "RMSE",
    importance = "impurity", num.trees = num_trees
  )
  pred <- as.numeric(predict(tuned, newdata = outer_test))
  obs <- outer_test[[dependent_var]]
  stopifnot(length(pred) == length(test_idx), all(is.finite(pred)))
  fold_pred <- data.table(rowIndex = test_idx, sourceRow = data$sourceRow[test_idx],
                          OuterFold = f, country = data$country[test_idx],
                          obs = obs, pred = pred)
  if ("hexID" %in% names(data)) fold_pred[, hexID := data$hexID[test_idx]]
  all_predictions[[f]] <- fold_pred
  all_tuning[[f]] <- as.data.table(tuned$results)[, OuterFold := f]
  
  ss <- sum((obs - mean(obs))^2)
  all_fold_performance[[f]] <- data.table(
    OuterFold = f, N = length(obs), NumCountries = length(test_countries),
    R2 = if (ss > 0) 1 - sum((obs - pred)^2) / ss else NA_real_,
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

# 5. Pooled OOF performance (not mean of fold R2 values)
cv_predictions <- rbindlist(all_predictions)
setorder(cv_predictions, rowIndex)
stopifnot(nrow(cv_predictions) == nrow(model_data),
          uniqueN(cv_predictions$rowIndex) == nrow(model_data),
          all(cv_predictions$rowIndex == seq_len(nrow(model_data))))
fwrite(cv_predictions, file.path(output_dir, "Abundance_Country_CV_Predictions.csv"))
fwrite(rbindlist(all_tuning), file.path(output_dir, "Abundance_Country_CV_Inner_Tuning_Results.csv"))



actual <- cv_predictions$obs
predicted <- cv_predictions$pred
sst <- sum((actual - mean(actual))^2)
R2 <- if (sst > 0) 1 - sum((actual - predicted)^2) / sst else NA_real_
RMSE <- sqrt(mean((actual - predicted)^2))
MAE <- mean(abs(actual - predicted))
Correlation_R2 <- if (sd(actual) > 0 && sd(predicted) > 0)
  cor(actual, predicted)^2 else NA_real_
overall <- data.table(
  Method = "Country Nested 5x5-fold CV", N = length(actual),
  NumCountries = uniqueN(data$country), R2 = R2, RMSE = RMSE,
  MAE = MAE, Correlation_R2 = Correlation_R2,
  OuterFolds = outer_k, InnerFolds = inner_k, NumTrees = num_trees
)
fwrite(overall, file.path(output_dir, "Abundance_Country_CV_Overall_Performance.csv"))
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

jpeg(file.path(output_dir, "RF_Country_CV_Density_abundance2.jpg"),
     width = 10, height = 10, units = "in", res = 600)

print(p_marginal)

dev.off()

cat("\nFinished. Results saved to:", output_dir, "\n")