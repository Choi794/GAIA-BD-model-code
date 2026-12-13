# ============================================================
# GAIA-BD Abundance XGBoost - Continent Nested 6 x 5 CV
# Outer: Hold out one continent group per fold for performance evaluation
# Inner: Hold out one training continent group per fold for hyperparameter tuning
# ============================================================

rm(list = ls())
library(data.table)
library(xgboost)
library(countrycode)
library(ggplot2)
library(ggExtra)

# 1. Configuration
input_file <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/data/Abundance_covariate_new14.csv"
output_dir <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/data/XGBoost/Abundance_final/Continent_CV3_3"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
seed <- 88779L
outer_k <- 6L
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

# 2. Read and filter: identical eligibility to RF Continent CV3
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
cat("Random CV eligible rows:", sum(complete_numeric), "\n")
cat("Rows without country:", sum(complete_numeric & is.na(raw_data$country)), "\n")
keep <- complete_numeric & !is.na(raw_data$country)
data <- copy(raw_data[keep])
data[, sourceRow := which(keep)]
stopifnot(nrow(data) > 0L)
if ("hexID" %in% names(data)) stopifnot(!anyDuplicated(data$hexID))
X <- as.matrix(data[, ..independent_vars]); storage.mode(X) <- "double"
y <- data[[dependent_var]]
stopifnot(all(is.finite(X)), all(is.finite(y)))
cat("Continent CV eligible rows:", nrow(data), "\n")

# 3. Country to continent mapping (UN M49-based groups)
alias <- c(
  'Congo, Dem. Rep. of the' = 'COD', 'Congo, Republic of' = 'COG',
  'Central African Rep.' = 'CAF', 'S. Sudan' = 'SSD',
  'Ivory Coast' = 'CIV', 'S. Korea' = 'KOR', 'N. Korea' = 'PRK',
  'Turkiye' = 'TUR', 'Czech Rep.' = 'CZE',
  'Dominican Rep.' = 'DOM', 'Bosnia and Herz.' = 'BIH',
  'Micronesia, Fed. States of' = 'FSM',
  'Guinea Bissau' = 'GNB', 'Laos' = 'LAO',
  'Russia' = 'RUS', 'Iran' = 'IRN', 'Syria' = 'SYR',
  'Venezuela' = 'VEN', 'Bolivia' = 'BOL',
  'Tanzania' = 'TZA', 'Vietnam' = 'VNM',
  'Moldova' = 'MDA', 'Brunei Darussalam' = 'BRN',
  'St. Vincent and the Grenadines' = 'VCT',
  'Kosovo' = 'XKX', 'Curacao' = 'CUW',
  'French Guiana' = 'GUF', 'New Caledonia' = 'NCL',
  'French Polynesia' = 'PYF'
)

country_lookup <- unique(data[, .(country)])
country_lookup[, iso3c := countrycode::countrycode(
  country, origin = 'country.name', destination = 'iso3c',
  custom_match = alias, warn = FALSE
)]

# Look up UN M49 geographic classifications from countrycode reference table.
cc <- as.data.table(countrycode::codelist)
required_cc <- c('iso3c', 'un.region.name', 'un.regionsub.name')
stopifnot(all(required_cc %in% names(cc)))
cc <- unique(cc[, .(
  iso3c = as.character(iso3c),
  UN_Macroregion = as.character(un.region.name),
  UN_Subregion = as.character(un.regionsub.name)
)], by = 'iso3c')
country_lookup <- merge(country_lookup, cc, by = 'iso3c', all.x = TRUE, sort = FALSE)

# Exception: Kosovo is not separately coded in the UN M49 standard.
# Assign it to Europe for analysis; mark this as a researcher-defined exception.
country_lookup[, MappingNote := 'UN M49 reference']
country_lookup[country == 'Kosovo', `:=`(
  UN_Macroregion = 'Europe',
  UN_Subregion = 'Southern Europe',
  MappingNote = 'Researcher-defined: Kosovo is not separately classified in UN M49'
)]

# ============================================================
# Define six continent groups using UN M49
# ============================================================

country_lookup[, Continent := fifelse(
  UN_Macroregion == "Americas" &
    UN_Subregion == "Northern America",
  "Northern America",
  
  fifelse(
    UN_Macroregion == "Americas",
    "Latin America & Caribbean",
    UN_Macroregion
  )
)]


print(
  country_lookup[, .N, by = Continent][order(Continent)]
)



continent_order <- c('Africa', 'Asia', 'Europe',
                     'Northern America', 'Latin America & Caribbean', 'Oceania')
invalid <- country_lookup[is.na(Continent) | !Continent %in% continent_order]
if (nrow(invalid) > 0L) {
  fwrite(invalid, file.path(output_dir, 'UNMATCHED_UN_M49_Countries_REVIEW.csv'))
  print(invalid)
  stop('Unmatched UN M49 countries/territories. Review the CSV before running XGBoost.')
}

fwrite(country_lookup[order(country)],
       file.path(output_dir, 'UN_M49_Country_Continent_Mapping.csv'))
data[, Continent := country_lookup$Continent[match(country, country_lookup$country)]]
stopifnot(!anyNA(data$Continent),
          all(data[, uniqueN(Continent), by = country]$V1 == 1L))


# 4. Outer continent folds
continents <- continent_order[continent_order %in% unique(data$Continent)]
stopifnot(length(continents) == outer_k)
data[, OuterFold := match(Continent, continents)]
fold_summary <- data[, .(N = .N, NumCountries = uniqueN(country)),
                     by = .(OuterFold, Continent)][order(OuterFold)]
fold_summary[, TestPercent := round(100 * N / sum(N), 2)]
print(fold_summary)
fwrite(fold_summary, file.path(output_dir, "Continent_Nested_Outer_Fold_Summary.csv"))
assignment_cols <- intersect(c("sourceRow", "hexID", "country", "Continent", "OuterFold"), names(data))
fwrite(data[, ..assignment_cols], file.path(output_dir, "Continent_Nested_Fold_Assignments.csv"))

# 5. Inner XGBoost tuning: held-out continent folds 
tune_xgb <- function(X_train, y_train, train_continents, groups) {
  stopifnot(length(train_continents) == nrow(X_train),
            length(y_train) == nrow(X_train),
            length(groups) >= 2L,
            setequal(unique(train_continents), groups))
  val_folds <- lapply(groups, function(g) which(train_continents == g))
  stopifnot(all(lengths(val_folds) > 0L),
            length(unlist(val_folds)) == length(y_train),
            !anyDuplicated(unlist(val_folds)))
  for (j in seq_along(val_folds)) {
    train_j <- setdiff(seq_along(y_train), val_folds[[j]])
    stopifnot(length(intersect(unique(train_continents[train_j]),
                               unique(train_continents[val_folds[[j]]]))) == 0L)
  }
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
    if (length(best_iteration) != 1L || is.na(best_iteration) || best_iteration < 1L)
      stop("Could not identify best_iteration for parameter set ", i)
    eval_log <- as.data.table(cv$evaluation_log)
    rmse_col <- grep("^test.*rmse.*mean$", names(eval_log), value = TRUE)
    if (length(rmse_col) != 1L) stop("Unexpected xgb.cv metric columns: ", paste(names(eval_log), collapse = ", "))
    best_rmse <- eval_log[[rmse_col]][best_iteration]
    tuning[[i]] <- data.table(tune_grid[i, ], best_iteration = best_iteration,
                              InnerCV_RMSE = best_rmse)
    if (i %% 10L == 0L || i == nrow(tune_grid)) {
      elapsed_sec <- as.numeric(difftime(Sys.time(), tuning_start_time, units = "secs"))
      eta_sec <- elapsed_sec / i * (nrow(tune_grid) - i)
      cat(sprintf("  Tuned %d / %d parameter sets (%.0f%%) | elapsed: %.1f min | ETA: %.1f min\n",
                  i, nrow(tune_grid), 100 * i / nrow(tune_grid),
                  elapsed_sec / 60, eta_sec / 60))
      flush.console()
    }
  }
  results <- rbindlist(tuning)
  setorder(results, InnerCV_RMSE, best_iteration)
  list(best = results[1L], results = results)
}

# 6. Outer leave-one-continent-out evaluation
all_predictions <- vector("list", outer_k)
all_tuning <- vector("list", outer_k)

all_fold_performance <- vector("list", outer_k)
all_importance <- vector("list", outer_k)
for (f in seq_len(outer_k)) {
  test_idx <- which(data$OuterFold == f)
  train_idx <- which(data$OuterFold != f)
  test_group <- unique(data$Continent[test_idx])
  train_groups <- data$Continent[train_idx]
  stopifnot(length(test_group) == 1L,
            !test_group %in% unique(train_groups),
            uniqueN(train_groups) == inner_k)
  cat("\n========== OUTER FOLD", f, "/", outer_k, "(", test_group, ") ==========\n")
  inner_groups <- continents[continents != test_group]
  tuned <- tune_xgb(X[train_idx, , drop = FALSE], y[train_idx],
                    train_groups, inner_groups)
  best <- tuned$best
  params <- list(
    objective = "reg:squarederror", eval_metric = "rmse",
    eta = best$eta, max_depth = as.integer(best$max_depth),
    min_child_weight = best$min_child_weight,
    subsample = best$subsample, colsample_bytree = best$colsample_bytree,
    nthread = nthreads, seed = as.integer(seed)
  )
  set.seed(seed)
  model <- xgb.train(
    params = params,
    data = xgb.DMatrix(X[train_idx, , drop = FALSE], label = y[train_idx]),
    nrounds = as.integer(best$best_iteration), verbose = 0
  )
  pred <- as.numeric(predict(model, xgb.DMatrix(X[test_idx, , drop = FALSE])))
  obs <- y[test_idx]
  stopifnot(length(pred) == length(test_idx), all(is.finite(pred)))
  fold_pred <- data.table(
    rowIndex = test_idx, sourceRow = data$sourceRow[test_idx],
    OuterFold = f, Continent = test_group, country = data$country[test_idx],
    obs = obs, pred = pred
  )
  if ("hexID" %in% names(data)) fold_pred[, hexID := data$hexID[test_idx]]
  all_predictions[[f]] <- fold_pred
  all_tuning[[f]] <- copy(tuned$results)[, OuterFold := f]
  
  sst <- sum((obs - mean(obs))^2)
  all_fold_performance[[f]] <- data.table(
    OuterFold = f, Continent = test_group, N = length(obs),
    NumCountries = uniqueN(data$country[test_idx]),
    R2 = if (sst > 0) 1 - sum((obs - pred)^2) / sst else NA_real_,
    RMSE = sqrt(mean((obs - pred)^2)), MAE = mean(abs(obs - pred))
  )
  imp <- xgb.importance(model = model, feature_names = independent_vars)
  if (nrow(imp)) all_importance[[f]] <- as.data.table(imp)[, OuterFold := f]
  cat(sprintf("Fold %d (%s): N=%d | best rounds=%d | R2=%.4f | RMSE=%.4f | MAE=%.4f\n",
              f, test_group, length(obs), best$best_iteration,
              all_fold_performance[[f]]$R2, all_fold_performance[[f]]$RMSE,
              all_fold_performance[[f]]$MAE))
}

# 7. Pooled out-of-fold performance 
cv_predictions <- rbindlist(all_predictions)
setorder(cv_predictions, rowIndex)
stopifnot(nrow(cv_predictions) == nrow(data),
          identical(cv_predictions$rowIndex, seq_len(nrow(data))))
prefix <- "XGBoost_Continent_CV_"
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
  Model = "XGBoost", Method = "Continent Nested 6x5-fold CV", N = length(actual),
  NumCountries = uniqueN(data$country), NumContinents = outer_k,
  R2 = R2, RMSE = RMSE, MAE = MAE, Correlation_R2 = Correlation_R2,
  OuterFolds = outer_k, InnerFolds = inner_k
)
print(overall)

fwrite(overall, file.path(output_dir, paste0(prefix, "Overall_Performance.csv")))

# 8. Observed vs. Predicted Plot with Marginal Density Distributions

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

jpeg(file.path(output_dir, "XGBoost_Continent_CV_Density_abundance2.jpg"),
     width = 10, height = 10, units = "in", res = 600)

print(p_marginal)

dev.off()


cat("\nFinished. Results saved to:", output_dir, "\n")
