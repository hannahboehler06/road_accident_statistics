# road_accident_statistics
UK STATS19 - Computational Statistics Project

## Data Source

The project uses the UK STATS19 road safety open dataset provided by the Department for Transport (DfT).

Source: https://www.gov.uk/government/statistical-data-sets/road-safety-open-data

Licence: Open Government Licence v3.0 (subject to confirmation in the source documentation).

The analysis focuses on collisions recorded in 2025.

### Raw Data

Download the following files and place them in `data/raw/`:

- `collisions.csv`
- `vehicles.csv`
- `casualties.csv`
- `data_guide.xlsx`

The raw datasets are not included in the GitHub repository due to their file size.

## Data Preprocessing

The preprocessing script `R/01_clean_flags.R` performs the following steps:

- Import and filter the three STATS19 datasets for 2025.
- Aggregate vehicle and casualty counts by collision identifier.
- Merge the datasets at collision level.
- Recode missing and unknown values.
- Convert categorical variables to factors.
- Create binary and ordinal severity targets.
- Convert date and time variables.
- Create plausibility flags.
- Perform a stratified 80/20 train-test split using seed 42.
- Group rare factor levels based on training data frequencies below 0.5%.

## Processed Data

The processed dataset contains 101,525 collisions and 22 variables.

| Dataset | Observations |
|---|---:|
| Training set | 81,218 |
| Test set | 20,307 |

The following files are generated in `data/processed/`:

- `train.rds`
- `test.rds`
- `rare_levels.rds`

Variable descriptions and data types are documented in `data_dictionary.csv`.

## Reproducing the Preprocessing

Open the RStudio project and run:

```r
source("R/01_clean_flags.R")
```

Missing values are retained for subsequent missingness analysis.

The test dataset must not be used for model selection or preprocessing decisions.

The original collision severity and alternative severity targets must not be used as predictors. Casualty-related variables require particular attention to potential data leakage.

## Reproducibility

The project uses `renv` to manage R package dependencies.

To restore the required package versions, run:

```r
renv::restore()
```

To execute the current preprocessing pipeline, run:

```r
source("run_all.R")
```

Further analysis scripts will be integrated into the pipeline as they become available.
