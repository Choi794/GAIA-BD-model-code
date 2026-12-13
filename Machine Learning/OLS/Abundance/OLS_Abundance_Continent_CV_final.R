# ============================================================
# GAIA-BD Abundance OLS - Leave-One-Continent-Group-Out CV
# Outer: Hold out one continent group per fold for performance evaluation (6 folds)
# Fit OLS on each outer training set using a fixed set of predictors
# ============================================================

rm(list = ls())
library(data.table)
library(caret)
library(ggplot2)
library(ggExtra)
library(countrycode)

input_file <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/data/Abundance_covariate_new14.csv"
output_dir <- "E:/GAIA_BD/The Biodiversity Knowledge Paradox/Revision/data/OLS/abundance_final/Continent_CV3_3"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
seed <- 88779L
outer_k <- 6L
independent_vars <- c(
  "GDP", "BC20", "AC", "AS", paste0("BC", 1:19),
  "dx", "dxx", "dy", "dyy", "EL", "BC21", "HF", "PC",
  "RO", "SL", "TC", "TP", "TR", "BD", "CL", "OC",
  "pH", "EC", "CN", "N2"
)
dependent_var <- "log_NO"
model_vars <- c(dependent_var, independent_vars)
stopifnot(!anyDuplicated(independent_vars))
raw_data <- fread(input_file)
stopifnot(all(c("NO", independent_vars, "country") %in% names(raw_data)))
stopifnot(is.numeric(raw_data$NO))
stopifnot(all(is.na(raw_data$NO) | (is.finite(raw_data$NO) & raw_data$NO >= 0)))
raw_data[, country := trimws(as.character(country))]
raw_data[country %in% c("", "NA", "N/A", "NULL"), country := NA_character_]
raw_data[, log_NO := log1p(NO)]
stopifnot(all(vapply(raw_data[, ..model_vars], is.numeric, logical(1))))
complete_numeric <- complete.cases(raw_data[, ..model_vars]) &
  Reduce(`&`, lapply(raw_data[, ..model_vars], is.finite))
cat("Rows with complete model variables:", sum(complete_numeric), "\n")
cat("Complete rows without country:", sum(complete_numeric & is.na(raw_data$country)), "\n")
keep <- complete_numeric & !is.na(raw_data$country)
data <- copy(raw_data[keep])
data[, sourceRow := which(keep)]
stopifnot(nrow(data) > outer_k)
cat("Rows used:", nrow(data), "\n")
model_data <- as.data.frame(data[, ..model_vars])
model_formula <- reformulate(independent_vars, response = dependent_var)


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


cc <- as.data.table(countrycode::codelist)
required_cc <- c('iso3c', 'un.region.name', 'un.regionsub.name')
stopifnot(all(required_cc %in% names(cc)))
cc <- unique(cc[, .(
  iso3c = as.character(iso3c),
  UN_Macroregion = as.character(un.region.name),
  UN_Subregion = as.character(un.regionsub.name)
)], by = 'iso3c')
country_lookup <- merge(country_lookup, cc, by = 'iso3c', all.x = TRUE, sort = FALSE)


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
  stop('Unmatched UN M49 countries/territories. Review the CSV before running OLS.')
}

fwrite(country_lookup[order(country)],
       file.path(output_dir, 'UN_M49_Country_Continent_Mapping.csv'))
data[, Continent := country_lookup$Continent[match(country, country_lookup$country)]]
stopifnot(!anyNA(data$Continent),
          all(data[, uniqueN(Continent), by = country]$V1 == 1L))


continents <- continent_order[continent_order %in% unique(data$Continent)]
stopifnot(length(continents) == outer_k)
data[, OuterFold := match(Continent, continents)]
fold_summary <- data[, .(N = .N, NumCountries = uniqueN(country)),
                     by = .(OuterFold, Continent)][order(OuterFold)]
fold_summary[, TestPercent := round(100 * N / sum(N), 2)]
fwrite(fold_summary, file.path(output_dir, "Continent_Outer_Outer_Fold_Summary.csv"))

assignment_cols <- intersect(c("sourceRow", "hexID", "country", "Continent", "OuterFold"), names(data))
fwrite(data[, ..assignment_cols], file.path(output_dir, "Continent_Outer_Fold_Assignments.csv"))


all_predictions <- vector("list", outer_k)
all_fold_performance <- vector("list", outer_k)
for (f in seq_len(outer_k)) {
  cat("\n========== OUTER FOLD", f, "/", outer_k, "==========\n")
  test_idx <- which(data$OuterFold == f)
  train_idx <- which(data$OuterFold != f)
  stopifnot(length(test_idx) > 0L, length(train_idx) > 0L,
            length(intersect(test_idx, train_idx)) == 0L)
  test_group <- unique(data$Continent[test_idx])
  stopifnot(length(test_group) == 1L,
            !(test_group %in% unique(data$Continent[train_idx])))
  outer_train <- model_data[train_idx, , drop = FALSE]
  outer_test <- model_data[test_idx, , drop = FALSE]
  fit <- lm(model_formula, data = outer_train)
  
  if (anyNA(coef(fit))) {
    warning("OLS rank deficiency in outer fold ", f,
            ": some coefficients are not estimable. Review collinearity.")
  }
  pred <- as.numeric(predict(fit, newdata = outer_test))
  obs <- outer_test[[dependent_var]]
  stopifnot(length(pred) == length(obs), all(is.finite(pred)))
  fold_pred <- data.table(rowIndex = test_idx, sourceRow = data$sourceRow[test_idx],
                          OuterFold = f, obs = obs, pred = pred)
  if ("hexID" %in% names(data)) fold_pred[, hexID := data$hexID[test_idx]]
  if ("country" %in% names(data)) fold_pred[, country := data$country[test_idx]]
  fold_pred[, Continent := data$Continent[test_idx]]
  all_predictions[[f]] <- fold_pred
  sst <- sum((obs - mean(obs))^2)
  all_fold_performance[[f]] <- data.table(
    OuterFold = f, N = length(obs),
    R2 = if (sst > 0) 1 - sum((obs - pred)^2) / sst else NA_real_,
    RMSE = sqrt(mean((obs - pred)^2)), MAE = mean(abs(obs - pred))
  )
  all_fold_performance[[f]][, `:=`(Continent = test_group, NumCountries = uniqueN(data$country[test_idx]))]
  cat(sprintf("Fold %d: N=%d | R2=%.4f | RMSE=%.4f | MAE=%.4f\n",
              f, length(obs), all_fold_performance[[f]]$R2,
              all_fold_performance[[f]]$RMSE, all_fold_performance[[f]]$MAE))
}

cv_predictions <- rbindlist(all_predictions)
setorder(cv_predictions, rowIndex)
stopifnot(nrow(cv_predictions) == nrow(model_data),
          uniqueN(cv_predictions$rowIndex) == nrow(model_data),
          identical(cv_predictions$rowIndex, seq_len(nrow(model_data))))
fwrite(cv_predictions, file.path(output_dir, "Continent_Outer_CV_Predictions.csv"))
fold_performance <- rbindlist(all_fold_performance)

actual <- cv_predictions$obs
predicted <- cv_predictions$pred
sst <- sum((actual - mean(actual))^2)
R2 <- if (sst > 0) 1 - sum((actual - predicted)^2) / sst else NA_real_
RMSE <- sqrt(mean((actual - predicted)^2))
MAE <- mean(abs(actual - predicted))
Correlation_R2 <- if (sd(actual) > 0 && sd(predicted) > 0)
  cor(actual, predicted)^2 else NA_real_
overall <- data.table(
  Method = "Continent 6-fold outer CV (OLS; no inner tuning)",
  Model = "OLS", N = length(actual), R2 = R2, RMSE = RMSE, MAE = MAE,
  Correlation_R2 = Correlation_R2, OuterFolds = outer_k,
  InnerFolds = NA_integer_
)
overall[, NumCountries := uniqueN(data$country)]
overall[, NumContinents := outer_k]
fwrite(overall, file.path(output_dir, "Continent_Outer_CV_Overall_Performance.csv"))
print(overall)
print(fold_performance)


plot_data <- data.frame(Actual = actual, Predicted = predicted)

metric_label <- sprintf("R²   = %.2f\nRMSE = %.2f\nMAE  = %.2f", R2, RMSE, MAE)

p <- ggplot(plot_data, aes(x = Predicted, y = Actual)) +
  geom_point(color = "steelblue", alpha = 0.5, size = 2) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              color = "firebrick4", linewidth = 1.2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              color = "black", linewidth = 1) +
  annotate("text", x = 37,
           y = -8.5,
           label = metric_label, size = 10, hjust = 1, vjust = 0,
           lineheight = 1.1) +
  scale_x_continuous(
    breaks = seq(-10, 40, by = 10),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    breaks = seq(-10, 40, by = 10),
    expand = c(0, 0)
  ) +
  coord_fixed(ratio = 1, xlim = c(-10, 40), ylim = c(-10, 40),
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

jpeg(file.path(output_dir, "OLS_Continent_CV_Density_abundance2.jpg"),
     width = 10, height = 10, units = "in", res = 600)
print(p_marginal)
dev.off()


cat("\nFinished. Results saved to:", output_dir, "\n")
