# GAIA-BD XGBoost analyses

Eight R scripts model hexagon-level observation counts separately for incidence and tree-abundance data. Each dataset is evaluated under four nested cross-validation (CV) schemes. The response is `log_NO = log1p(NO)`, the natural logarithm of one plus the observation count.

## Requirements

Use R 4.2.2. The accompanying manuscript reports the package versions used in the analyses. Install those versions when reproducing the reported results. All scripts use `data.table`, `xgboost`, `ggplot2`, and `ggExtra`. The Random and Biome CV scripts also use `caret`. The Continent CV scripts use `countrycode`.

To install the packages with the default versions available from your configured repository, run:

```r
install.packages(c("data.table", "xgboost", "caret", "ggplot2", "ggExtra", "countrycode"))
```

## Input data

- Incidence: `Incidence_covariate_new14.csv`
- Tree abundance: `Abundance_covariate_new14.csv`

Each CSV must contain the numeric observation count `NO` and the 43 numeric predictor columns listed in `independent_vars` in the scripts. Model fitting uses rows with complete, finite values for the response and predictors. Nonmissing counts must be finite and nonnegative.

- `country` is required for country and continent CV. Rows without a country label are excluded from these analyses.
- `BM` is required for biome CV. The scripts retain codes 1–9 and require all nine codes to be present after filtering.
- `hexID` is retained in prediction outputs when available. Country, biome, and hexagon identifiers serve as grouping or output fields.

## Cross-validation design

- **Random**
  - Outer: Five random folds stratified by the response for performance evaluation.
  - Inner: Five random folds stratified by the response within each outer training set for tuning.
- **Country**
  - Outer: Five folds that keep all hexagons assigned to the same country together.
  - Inner: Five country-grouped folds within each outer training set.
- **Continent**
  - Outer: Six folds, each holding out one continent group.
  - Inner: Five folds, each holding out one of the remaining continent groups.
- **Biome**
  - Outer: One fold per retained biome, with each held out in turn.
  - Inner: Five random folds stratified by the response within each outer training set.

The continent scripts use UN M49-based geographic groups and include explicit mappings for country and territory names. Kosovo is assigned to Europe as an analysis-specific exception.

## Model fitting and tuning

The scripts use XGBoost regression with the squared-error objective (`reg:squarederror`). Within each outer training set, `xgb.cv()` evaluates the candidate settings using the inner validation folds, up to 500 boosting rounds per candidate, and early stopping after 20 rounds without improvement.

The default grid (`full_grid = FALSE`) contains 48 combinations.

- `eta`: 0.03, 0.1
- `max_depth`: 4, 6, 8
- `min_child_weight`: 1, 5
- `subsample`: 0.8, 1
- `colsample_bytree`: 0.8, 1

The scripts select the setting with the lowest mean inner-validation RMSE at its best iteration, breaking ties in favor of fewer boosting rounds. They then refit the selected setting on the full outer training set for the selected number of rounds and predict the held-out fold. The scripts use seed `88779` and four XGBoost threads by default.

## Run the analyses

1. Download the two input CSVs and place them in a local data directory.
2. In each script, set `input_file` to the appropriate CSV and `output_dir` to a writable directory. The supplied scripts use machine-specific paths. Use separate output directories for each dataset and scheme.
3. From the directory containing the scripts, run the following commands with `Rscript`. Use the actual script filenames if they differ from those shown here.

```sh
Rscript XGBoost_Incidence_Random_CV_final.R
Rscript XGBoost_Incidence_Country_CV_final.R
Rscript XGBoost_Incidence_Continent_CV_final.R
Rscript XGBoost_Incidence_Biome_CV_final.R

Rscript XGBoost_Abundance_Random_CV_final.R
Rscript XGBoost_Abundance_Country_CV_final.R
Rscript XGBoost_Abundance_Continent_CV_final.R
Rscript XGBoost_Abundance_Biome_CV_final.R
```

For a single dataset and scheme, run its corresponding command. For example, run the incidence Random CV script with `Incidence_covariate_new14.csv` to generate its performance, prediction, tuning, and variable-importance outputs. Runtime depends on the dataset, CV scheme, and hardware.

## Outputs

Each script writes the pooled outer-fold predictions, inner-CV tuning results, an overall performance summary, and an observed-versus-predicted JPEG with marginal density plots to `output_dir`. All scripts also save fold assignments. The country and continent scripts save fold summaries. The continent scripts save the geographic mapping, and the biome scripts save the counts by retained biome code.

The performance CSV reports `R2`, `RMSE`, and `MAE` on the `log1p(NO)` scale. These metrics are calculated from pooled outer-fold predictions. The `R2` column is calculated as one minus the residual sum of squares divided by the total sum of squares around the pooled observed mean. `Correlation_R2` is the squared correlation between observed and predicted values.

When available, the scripts save per-outer-fold feature importance from `xgb.importance()` in a CSV ending in `OuterFold_Variable_Importance.csv`.

## License and code availability

The code is released under the MIT License and is available in the [GAIA-BD model code repository](https://github.com/Choi794/GAIA-BD-model-code).

- **Typical installation time:** Approximately 5 minutes to install the required R packages on [OS], with R 4.2.2 already installed.
- **Demo run time:** Approximately 3 hour to run the incidence Random CV demo with Abundance_covariate_new14.csv or Incidence_covariate_new14.csv on [CPU, RAM, OS].
