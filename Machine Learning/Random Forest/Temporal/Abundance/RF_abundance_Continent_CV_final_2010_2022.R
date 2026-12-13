# ============================================================
# GAIA-BD Abundance Random Forest (2010-2022) - Continent Nested CV
# Outer: Hold out one continent group per fold for performance evaluation (6 folds)
# Inner: Hold out one training continent group per fold for hyperparameter tuning (5 folds)
# ============================================================

rm(list = ls())
library(data.table)
library(ranger)
library(caret)
library(ggplot2)
library(ggExtra)
library(countrycode)

# 1. Paths and settings
input_file <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/temporal/RF_abundance/Abundance_covariate_new14_2010_2022.csv"
output_dir <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/temporal/RF_abundance/RF_abundance_results/Continent_CV3"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
seed <- 88779L
outer_k <- 6L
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
data <- fread(input_file)
stopifnot(all(c("NO", "country", independent_vars) %in% names(data)))
stopifnot(is.numeric(data$NO))
stopifnot(all(is.na(data$NO) | (is.finite(data$NO) & data$NO >= 0)))
data[, country := trimws(as.character(country))]
data[country %in% c("", "NA", "N/A", "NULL"), country := NA_character_]
data[, log_NO := log1p(NO)]
stopifnot(all(vapply(data[, ..model_vars], is.numeric, logical(1))))
complete_numeric <- complete.cases(data[, ..model_vars]) &
  Reduce(`&`, lapply(data[, ..model_vars], is.finite))
cat("Rows before filtering:", nrow(data), "\n")
cat("Rows excluded for incomplete model variables:", sum(!complete_numeric), "\n")
cat("Random CV eligible rows:", sum(complete_numeric), "\n")
cat("Rows without country:", sum(complete_numeric & is.na(data$country)), "\n")
keep <- complete_numeric & !is.na(data$country)
data <- copy(data[keep])
data[, sourceRow := which(keep)]
cat("Continent CV eligible rows:", nrow(data), "\n")
cat("Countries:", uniqueN(data$country), "\n")
if ("hexID" %in% names(data)) stopifnot(!anyDuplicated(data$hexID))
stopifnot(nrow(data) > 0L)
model_data <- as.data.frame(data[, ..model_vars])
model_formula <- reformulate(independent_vars, response = dependent_var)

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
  fwrite(invalid, file.path(output_dir, 'Abundance_UNMATCHED_UN_M49_Countries_REVIEW.csv'))
  print(invalid)
  stop('Unmatched UN M49 countries/territories. Review the CSV before running RF.')
}

fwrite(country_lookup[order(country)],
       file.path(output_dir, 'Abundance_UN_M49_Country_Continent_Mapping.csv'))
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
fwrite(fold_summary, file.path(output_dir, "Abundance_Continent_Outer_Fold_Summary.csv"))
assignment_cols <- intersect(c("sourceRow", "hexID", "country", "Continent", "OuterFold"), names(data))
fwrite(data[, ..assignment_cols], file.path(output_dir, "Abundance_Continent_Fold_Assignments.csv"))

# 5. Nested CV
all_predictions <- vector("list", outer_k)
all_tuning <- vector("list", outer_k)

all_fold_performance <- vector("list", outer_k)

for (f in seq_len(outer_k)) {
  cat("\n========== OUTER FOLD", f, "of", outer_k, "==========\n")
  test_idx <- which(data$OuterFold == f)
  train_idx <- which(data$OuterFold != f)
  outer_train <- model_data[train_idx, , drop = FALSE]
  outer_test <- model_data[test_idx, , drop = FALSE]
  train_groups <- data$Continent[train_idx]
  test_group <- unique(data$Continent[test_idx])
  stopifnot(length(test_group) == 1L, !test_group %in% unique(train_groups))
  stopifnot(uniqueN(train_groups) == inner_k)

  
  inner_groups <- continents[continents != test_group]
  inner_index_out <- lapply(inner_groups, function(g) which(train_groups == g))
  inner_index <- lapply(inner_index_out, function(ix)
    setdiff(seq_len(nrow(outer_train)), ix))
  names(inner_index) <- names(inner_index_out) <- paste0("Fold", seq_len(inner_k))
  stopifnot(all(lengths(inner_index_out) > 0),
            all(lengths(inner_index) > 0))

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
  fold_pred <- data.table(
    rowIndex = test_idx, sourceRow = data$sourceRow[test_idx],
    OuterFold = f, Continent = test_group,
    country = data$country[test_idx], obs = obs, pred = pred
  )
  if ("hexID" %in% names(data)) fold_pred[, hexID := data$hexID[test_idx]]
  all_predictions[[f]] <- fold_pred
  all_tuning[[f]] <- as.data.table(tuned$results)[, OuterFold := f]
  
  ss <- sum((obs - mean(obs))^2)
  all_fold_performance[[f]] <- data.table(
    OuterFold = f, Continent = test_group, N = length(obs),
    NumCountries = uniqueN(data$country[test_idx]),
    R2 = if (ss > 0) 1 - sum((obs - pred)^2) / ss else NA_real_,
    RMSE = sqrt(mean((obs - pred)^2)), MAE = mean(abs(obs - pred))
  )
  cat(sprintf(
    "Fold %d (%s): N=%d | best mtry=%d | R2=%.4f | RMSE=%.4f | MAE=%.4f\n",
    f, test_group, length(obs), tuned$bestTune$mtry,
    all_fold_performance[[f]]$R2,
    all_fold_performance[[f]]$RMSE,
    all_fold_performance[[f]]$MAE
  ))
}

# 6. Overall performance from pooled outer-test predictions
cv_predictions <- rbindlist(all_predictions)
setorder(cv_predictions, rowIndex)
stopifnot(nrow(cv_predictions) == nrow(model_data),
          uniqueN(cv_predictions$rowIndex) == nrow(model_data),
          all(cv_predictions$rowIndex == seq_len(nrow(model_data))))
fwrite(cv_predictions, file.path(output_dir, "Abundance_Continent_CV_Predictions.csv"))
fwrite(rbindlist(all_tuning), file.path(output_dir, "Abundance_Continent_CV_Inner_Tuning_Results.csv"))




actual <- cv_predictions$obs
predicted <- cv_predictions$pred
sst <- sum((actual - mean(actual))^2)
R2 <- if (sst > 0) 1 - sum((actual - predicted)^2) / sst else NA_real_
RMSE <- sqrt(mean((actual - predicted)^2))
MAE <- mean(abs(actual - predicted))
Correlation_R2 <- if (sd(actual) > 0 && sd(predicted) > 0)
  cor(actual, predicted)^2 else NA_real_
overall <- data.table(
  Method = "Continent Nested 6x5-fold CV", N = length(actual),
  NumCountries = uniqueN(data$country), NumContinents = outer_k,
  R2 = R2, RMSE = RMSE, MAE = MAE, Correlation_R2 = Correlation_R2,
  OuterFolds = outer_k, InnerFolds = inner_k, NumTrees = num_trees
)
print(overall)

fwrite(overall, file.path(output_dir, "Abundance_Continent_CV_Overall_Performance.csv"))


# 7. Observed vs. Predicted Plot with Marginal Density Distributions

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

jpeg(file.path(output_dir, "RF_Continent_CV_Density_abundance2.jpg"),
     width = 10, height = 10, units = "in", res = 600)

print(p_marginal)

dev.off()

cat("\nFinished. Results saved to:", output_dir, "\n")
