GAIA-BD random forest analyses
Eight R scripts model hexagon-level observation counts separately for incidence and tree-abundance data. Each dataset is evaluated under four nested cross-validation (CV) schemes. The response is log_NO = log1p(NO), the natural logarithm of one plus the observation count.

## Requirements
Use R 4.2.2. The accompanying manuscript reports the package versions used in the analyses. Install those versions when reproducing the reported results. The scripts directly use data.table, ranger, caret, ggplot2, and ggExtra. The two continent CV scripts additionally use countrycode.

To install the packages with the default versions available from your configured repository, run:

install.packages(c("data.table", "ranger", "caret", "ggplot2", "ggExtra", "countrycode"))

## Input data
- Incidence: Incidence_covariate_new14.csv
- Tree abundance: Abundance_covariate_new14.csv


Each CSV must contain the numeric observation count NO and the 43 numeric predictor columns listed in independent_vars in the scripts. Model fitting uses rows with complete, finite values for the response and predictors. Nonmissing counts must be finite and nonnegative.
- country is required for country and continent CV. Rows without a country label are excluded from these analyses.
- BM is required for biome CV. Missing or non-finite biome codes are excluded, as is BM = 0 under the supplied settings.
- hexID is retained in prediction outputs when available. Country, biome, and hexagon identifiers serve as grouping or output fields.

## Cross-validation design
- Random
  - Outer: Five random folds stratified by the response for performance evaluation.
  - Inner: Five random folds stratified by the response within each outer training set for hyperparameter tuning.

- Country
  - Outer: Five folds for performance evaluation, with all hexagons assigned to the same country kept together.
  - Inner: Five country-grouped folds within each outer training set for hyperparameter tuning.

- Continent
  - Outer: Six folds for performance evaluation, each holding out one continent group.
  - Inner: Five folds for hyperparameter tuning, each holding out one of the five continent groups in the outer training set.

- Biome
  - Outer: One fold per biome code retained after filtering, with each biome held out in turn for performance evaluation.
  - Inner: Five random folds stratified by the response within each outer training set for hyperparameter tuning.


The continent scripts use UN M49-based geographic groups and include explicit mappings for country and territory names. Kosovo is assigned to Europe as an analysis-specific exception.

Each outer training set is used to tune a 500-tree random forest with caret and ranger. The grid contains mtry = c(2, 4, 6, 8, 10), splitrule = "variance", and min.node.size = c(1, 3, 5). The configuration is selected by inner-CV RMSE, then refitted on the full outer training set and used to predict the outer held-out fold. The scripts use seed 88779.

## Run the analyses
1. Download the two input CSVs and place them in a local data directory.
2. In each script, set input_file to the appropriate CSV and output_dir to a writable directory. In both Random CV scripts, also update importance_dir in the variable-importance section. The supplied scripts use machine-specific paths. Use separate output directories for each dataset and scheme.
3. From the directory containing the scripts, run the following commands with Rscript. Use the actual script filenames if they differ from those shown here.

Rscript RF_Incidence_Random_CV_final.R
Rscript RF_Incidence_Country_CV_final.R
Rscript RF_Incidence_Continent_CV_final.R
Rscript RF_Incidence_Biome_CV_final.R

Rscript RF_Abundance_Random_CV_final.R
Rscript RF_Abundance_Country_CV_final.R
Rscript RF_abundance_Continent_CV_final.R
Rscript RF_Abundance_Biome_CV_final.R

For a single dataset and scheme, run its corresponding command. For example, run the incidence Random CV script with Incidence_covariate_new14.csv to generate its performance, prediction, tuning, and variable-importance outputs. Runtime depends on the dataset, CV scheme, and hardware.

## Outputs
Each script writes the pooled outer-fold predictions, inner-CV tuning results, an overall performance summary, and an observed-versus-predicted JPEG with marginal density plots to output_dir. The country and continent scripts also save fold assignments and summaries. The continent scripts save the geographic mapping, and the biome scripts save the counts by retained biome code.

The performance CSV reports R2, RMSE, and MAE on the log1p(NO) scale. These metrics are calculated from pooled outer-fold predictions. The R2 column is calculated as one minus the residual sum of squares divided by the total sum of squares around the pooled observed mean. Correlation_R2 is the squared correlation between observed and predicted values.

The two Random CV scripts also average impurity-based variable importance across the five fitted outer-fold models and save ranked CSV tables and bar plots in importance_dir. These scripts report variable importance as mean impurity importance and provide its percentage of total mean importance in the CSV.

## License and code availability
The code is released under the MIT License and is available in the GAIA-BD model code repository (https://github.com/Choi794/GAIA-BD-model-code)

- **Typical installation time:** Approximately 5 minutes to install the required R packages on [OS], with R 4.2.2 already installed.
- **Demo run time:** Approximately 1 hour to run the incidence Random CV demo with Abundance_covariate_new14.csv or Incidence_covariate_new14.csv on [CPU, RAM, OS].
