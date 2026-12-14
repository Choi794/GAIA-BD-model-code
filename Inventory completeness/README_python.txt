## Overview

This script estimates inventory completeness for each hexagonal grid cell from the rate at which new species are encountered in the final 10% of the observations.

For each hexagon, the script sums NumObs by species and retains species with positive counts. Let N be the total number of observations and m = floor(0.9 × N). The script represents each observation with an integer species ID and randomly shuffles these IDs 100 times using seed 88779. For each permutation, S90 is the number of distinct species among the first m observations, and S100 is the total number of species with positive counts. The terminal slope is calculated as (S100 − S90) / (N − m). The reported slope is the mean across the 100 permutations, and completeness is calculated as 1 − slope.

## System Requirements

Tested on:
- Windows 11
- Python 3.12

Required packages:
- pandas
- numpy

Non-standard hardware:
- None

## Installation

Install the required Python packages:

`pip install pandas numpy`
Installation takes approximately 5–10 minutes on a standard desktop computer.

## Input Data Requirements

Each input CSV must contain exactly one non-missing hexID and the following columns.

- hexID — Identifier of the hexagonal grid cell.
- species — Species name or identifier. Rows with missing species values are skipped.
- NumObs — Observation count. Values in retained rows must be finite, non-negative integers. Counts from multiple rows for the same species are summed.

Additional columns such as LAT, LON, and kingdom may be present. Hexagons with fewer than 10 observations after filtering are skipped, and no output file is generated for those hexagons.

## Demo

1. Put the three example CSV files and `file_list.txt` in the same folder.
2. Set `BASE_DIR` in `Inventory_completeness_final.py` to the full path of that folder. Replace the Windows path supplied in the script with your local path.
3. Enter the following filenames in `file_list.txt`, one per line:

   ```text
   hexID_all3749.csv
   hexID_all3750.csv
   hexID_all3751.csv
   ```

4. Open a terminal in the folder containing `Inventory_completeness_final.py` and run:

   ```bash
   python Inventory_completeness_final.py 0 3
   ```

By default, the script writes the following files to the `results_direct_final` subfolder of `BASE_DIR`:

```text
hexID_all3749_inventory_completeness.csv
hexID_all3750_inventory_completeness.csv
hexID_all3751_inventory_completeness.csv
```

Each output CSV contains one row with `hexID`, `slope`, `NumObs`, `NumSpecies`, and `completeness`.

## Method Description

For each hexagon, the script sums observation counts by species and retains species with positive counts. It represents each observation with an integer species ID. In each permutation, it counts the distinct species among the first `m = floor(0.9 × N)` observations, where `N` is the total observation count.

The terminal slope for each permutation is `(S100 − S90) / (N − m)`, where `S90` is the number of distinct species among the first `m` observations and `S100` is the total number of species with positive counts. The script averages the slopes across 100 permutations and calculates `completeness` as `1 − slope`. Higher completeness values indicate that fewer new species were encountered per additional observation in the final portion of the sample.

## Output

The script writes one CSV with one row per eligible input file. Output filenames follow the pattern `<input_filename_without_extension>_inventory_completeness.csv`.

- `hexID` — Hexagonal grid-cell identifier.
- `slope` — Mean terminal slope across permutations.
- `NumObs` — Total observation count after filtering.
- `NumSpecies` — Number of species with positive observation counts.
- `completeness` — Inventory completeness, calculated as `1 − slope`.

The script processes one hexagon at a time. Memory use increases with the number of observations in the hexagon being processed. The output CSVs can be combined into a single table for downstream analysis.
________________________________________

## Usage

Prepare one input CSV per hexagon. Place the CSV files and `file_list.txt` in the folder specified by `BASE_DIR`. List one CSV filename per line in `file_list.txt` in the order you want the files processed.

```bash
python Inventory_completeness_final.py START STOP
```

`START` is the zero-based index of the first file to process. `STOP` is the exclusive end index. Blank lines in `file_list.txt` are ignored. For example, `python Inventory_completeness_final.py 0 3` processes entries 0, 1, and 2.

Change `OUTPUT_DIR` in the script to write the results to a different folder. Hexagons with fewer than 10 observations after filtering are skipped, so the script produces no output CSV for those hexagons.

## Reproducibility

Use the same input CSV files and the same values of `NUM_PERMUTATIONS` and `SEED` to reproduce the completeness estimates. The script uses 100 permutations and initializes the random number generator with seed `88779` for each hexagon.

## License
This code is released under the MIT License.

## Code Availability
The code used to generate the results in this study is available at:
https://github.com/Choi794/GAIA-BD-model-code

- **Typical installation time:** Approximately 5 minutes to install the required Python packages on [OS], with Python 3.13.14 already installed.
- **Demo run time:** Approximately 10 minutes  to run the incidence Random CV demo with hexID_all3749_inventory_completeness.csv, hexID_all3750_inventory_completeness.csv or hexID_all3751_inventory_completeness.csv on [CPU, RAM, OS].
