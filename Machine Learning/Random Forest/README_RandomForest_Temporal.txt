# GAIA-BD random forest temporal sensitivity analysis (2010–2022)

This analysis assesses the sensitivity of random forest predictive performance and predictor importance rankings to restricting observations to 2010–2022. Eight R scripts fit separate models for incidence and tree-abundance observation counts at the hexagon level using the same four nested cross-validation (CV) schemes as the full-period analysis. The scripts read prepared CSVs for the restricted observation period.

## Requirements

Use R 4.2.2. The accompanying manuscript reports the package versions used in the analyses. Install those versions when reproducing the reported results. The scripts directly use `data.table`, `ranger`, `caret`, `ggplot2`, and `ggExtra`. The two continent CV scripts additionally use `countrycode`.

To install the packages with the default versions available from your configured repository, run:

```r
install.packages(c("data.table", "ranger", "caret", "ggplot2", "ggExtra", "countrycode"))
```

## Input data

- Incidence: `Incidence_covariate_new14_2010_2022.csv`. The script uses the count column `NO_new` and computes `log_NO_new = log1p(NO_new)`.
- Tree abundance: `Abundance_covariate_new14_2010_2022.csv`. The script uses the count column `NO` and computes `log_NO = log1p(NO)`.

Each CSV must contain the 43 numeric predictors listed in `independent_vars`. Model fitting uses rows with complete, finite response and predictor values. Nonmissing counts must be finite and nonnegative.

- `hexID`: Required by the incidence Random CV script. Other scripts include it in prediction outputs when available.
- `country`: Required for country and continent CV. Rows with missing country labels are excluded.
- `BM`: Required for biome CV. Missing or non-finite codes and, under the supplied settings, `BM = 0` are excluded.

## Cross-validation design

- **Random**
  - Outer: Five random folds stratified by the response for performance evaluation.
  - Inner: Five random folds stratified by the response within each outer training set for hyperparameter tuning.
- **Country**
  - Outer: Five folds that keep hexagons assigned to the same country together.
  - Inner: Five country-grouped folds within each outer training set.
- **Continent**
  - Outer: Six folds, each holding out one continent group.
  - Inner: Five folds, each holding out one of the remaining continent groups.
- **Biome**
  - Outer: One held-out fold per biome code retained after filtering.
  - Inner: Five random folds stratified by the response within each outer training set.

The continent scripts use UN M49-based geographic groups and include explicit mappings for country and territory names. Kosovo is assigned to Europe as an analysis-specific exception.

Each outer training set is used to tune a 500-tree random forest with `caret` and `ranger`. The grid contains `mtry = c(2, 4, 6, 8, 10)`, `splitrule = "variance"`, and `min.node.size = c(1, 3, 5)`. The configuration is selected by inner-CV RMSE, then refitted on the full outer training set and used to predict the outer held-out fold. The scripts use seed `88779`.

## Run the analyses

1. Download the two input CSVs and place them in a local data directory.
2. In each script, set `input_file` to the appropriate CSV and `output_dir` to a writable directory. The supplied scripts use machine-specific paths. Use separate output directories for each dataset and scheme, and keep them separate from the full-period outputs.
3. From the directory containing the scripts, run the following commands with `Rscript`. Use the actual script filenames if they differ from those shown here.

```sh
Rscript RF_Incidence_Random_CV_2010_2022.R
Rscript RF_Incidence_Country_CV_final_2010_2022.R
Rscript RF_Incidence_Continent_CV_final_2010_2022.R
Rscript RF_Incidence_Biome_CV_final_2010_2022.R

Rscript RF_Abundance_Random_CV_final_2010_2022.R
Rscript RF_Abundance_Country_CV_final_2010_2022.R
Rscript RF_abundance_Continent_CV_final_2010_2022.R
Rscript RF_Abundance_Biome_CV_final_2010_2022.R
```

For a single dataset and scheme, run its corresponding command. For example, run the incidence Random CV script with `Incidence_covariate_new14_2010_2022.csv` to generate its performance, prediction, tuning, and variable-importance outputs. Runtime depends on the dataset, CV scheme, and hardware.

## Outputs

Each script writes the pooled outer-fold predictions, inner-CV tuning results, an overall performance summary, and an observed-versus-predicted JPEG with marginal density plots to `output_dir`. The country and continent scripts also save fold assignments and summaries. The continent scripts save the geographic mapping, and the biome scripts save the counts by retained biome code.

The performance CSV reports `R2`, `RMSE`, and `MAE` on the natural-log scale, `log(1 + count)`. These metrics are calculated from pooled outer-fold predictions. The `R2` column is calculated as one minus the residual sum of squares divided by the total sum of squares around the pooled observed mean. `Correlation_R2` is the squared correlation between observed and predicted values.

The two Random CV scripts save per-fold impurity-based variable importance, a ranked summary of mean importance across the five outer-fold models, and a variable importance bar plot in `output_dir`. Use the Random CV importance summaries to obtain the predictor rankings for the temporal sensitivity analysis. Use the country, continent, and biome performance summaries to compare spatial CV performance over 2010–2022.

## License and code availability

The code is released under the MIT License and is available in the [GAIA-BD model code repository](https://github.com/Choi794/GAIA-BD-model-code).

- **Typical installation time:** Approximately 5 minutes to install the required R packages on [OS], with R 4.2.2 already installed.
- **Demo run time:** Approximately 1 hour to run the incidence Random CV demo with Abundance_covariate_new14.csv or Incidence_covariate_new14.csv on [CPU, RAM, OS].
