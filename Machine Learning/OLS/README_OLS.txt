# GAIA-BD ordinary least squares analyses

Eight R scripts model hexagon-level observation counts separately for incidence and tree-abundance data. Each dataset is evaluated using ordinary least squares (OLS) regression under four cross-validation (CV) schemes. The response is `log_NO = log1p(NO)`, the natural logarithm of one plus the observation count.

## Requirements

Use R 4.2.2. The accompanying manuscript reports the package versions used in the analyses. Install those versions when reproducing the reported results. All scripts use `data.table`, `caret`, `ggplot2`, and `ggExtra`. The Continent CV scripts use `countrycode`.

To install the packages with the default versions available from your configured repository, run:

```r
install.packages(c("data.table", "caret", "ggplot2", "ggExtra", "countrycode"))
```

## Input data

- Incidence: `Incidence_covariate_new14.csv`
- Tree abundance: `Abundance_covariate_new14.csv`

Each CSV must contain the numeric observation count `NO` and the 43 numeric predictor columns listed in `independent_vars` in the scripts. Model fitting uses rows with complete, finite values for the response and predictors. Nonmissing counts must be finite and nonnegative.

- `country` is required for country and continent CV. Rows without a country label are excluded from these analyses.
- `BM` is required for biome CV. The scripts retain biome codes 1–9 and require all nine codes to be present after filtering.
- `hexID` is retained in prediction outputs when available. Country, biome, and hexagon identifiers serve as grouping or output fields.

## Cross-validation design

- Random: Five random folds stratified by the log-transformed response.
- Country: Five folds that keep all hexagons assigned to the same country together.
- Continent: Six folds, each holding out one continent group.
- Biome: Nine folds, each holding out one biome.

The continent scripts use UN M49-based geographic groups and include explicit mappings for country and territory names. Kosovo is assigned to Europe as an analysis-specific exception.

## Model fitting

For each fold, the scripts use base R `lm()` to fit OLS with the fixed predictor set on the training data and predict the held-out observations. This OLS specification has no hyperparameters to tune, so each scheme uses a single level of cross-validation. The Random and Country scripts use seed `88779` for fold construction.

## Run the analyses

1. Download the two input CSVs and place them in a local data directory.
2. In each script, set `input_file` to the appropriate CSV and `output_dir` to a writable directory. The supplied scripts use machine-specific paths. Use separate output directories for each dataset and scheme.
3. From the directory containing the scripts, run the following commands with `Rscript`. Use the actual script filenames if they differ from those shown here.

```sh
Rscript OLS_Incidence_Random_CV_final.R
Rscript OLS_Incidence_Country_CV_final.R
Rscript OLS_Incidence_Continent_CV_final.R
Rscript OLS_Incidence_Biome_CV_final.R

Rscript OLS_Abundance_Random_CV_final.R
Rscript OLS_Abundance_Country_CV_final.R
Rscript OLS_Abundance_Continent_CV_final.R
Rscript OLS_Abundance_Biome_CV_final.R
```

For a single dataset and scheme, run its corresponding command. For example, run the incidence Random CV script with `Incidence_covariate_new14.csv` to generate its performance summary, predictions, fold assignments, and observed-versus-predicted plot. Runtime depends on the dataset, CV scheme, and hardware.

## Outputs

Each script writes the pooled held-out predictions, an overall performance summary, and an observed-versus-predicted JPEG with marginal density plots to `output_dir`. All scripts also save fold assignments and print overall and per-fold performance to the console. The country and continent scripts save fold summaries. The continent scripts save the geographic mapping, and the biome scripts save the counts by retained biome code.

The performance CSV reports `R2`, `RMSE`, and `MAE` on the `log1p(NO)` scale. These metrics are calculated from pooled outer-fold predictions. The `R2` column is calculated as one minus the residual sum of squares divided by the total sum of squares around the pooled observed mean. `Correlation_R2` is the squared correlation between observed and predicted values.

## License and code availability

The code is released under the MIT License and is available in the [GAIA-BD model code repository](https://github.com/Choi794/GAIA-BD-model-code).

- **Typical installation time:** Approximately 5 minutes to install the required R packages on [OS], with R 4.2.2 already installed.
- **Demo run time:** Approximately 30 minutes to run the incidence Random CV demo with Abundance_covariate_new14.csv or Incidence_covariate_new14.csv on [CPU, RAM, OS].
