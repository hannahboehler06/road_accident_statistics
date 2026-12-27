# road_accident_statistics
UK STATS19 - Computational Statistics Project

## Data Source

The project uses the STATS19 road safety open dataset provided by the UK Department for Transport (DfT).

Source: https://www.gov.uk/government/statistical-data-sets/road-safety-open-data

Licence: UK Open Government Licence v3.0.
Licence URL: https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/.

Geographical coverage: Great Britain.

Raw data coverage: 1979–2025.

Analysis period: 2025.

Final 2025 data release: 30 July 2026.

Source verified: 24 December 2026.

Data downloaded: 23 December 2026.

## Raw Data

Download the complete datasets (1979–2025) and the official Open Dataset Data Guide from the source above.

Rename the downloaded files and place them in `data/raw/` as follows:

- `collisions.csv`
- `vehicles.csv`
- `casualties.csv`
- `data_guide.xlsx`

The raw datasets are excluded from the GitHub repository due to their file size.

Only collisions recorded in 2025 are included in the analysis.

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
- Aggregate additional vehicle features:
  mean driver age, minimum driver age,
  mean vehicle age and motorcycle involvement.

## Processed Data

The processed dataset contains 101,525 collisions and 26 variables.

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


## System Requirements

- R version 4.5.1 (development environment)
- RStudio (recommended)
- Approximately 4.3 GB of disk space for raw data,
  plus additional space for processed data and packages.
- Required R packages are documented in renv.lock.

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

## Modelling and Data Leakage

The binary and ordinal severity variables serve as alternative response variables.

The original collision severity, alternative response variable, casualty counts and casualty-related flags must not be used as predictors.

Collision identifiers, constant variables, redundant variables and quality control flags should be excluded from modelling.

Missing value treatment, feature selection and model tuning must be based exclusively on the training dataset.

## Data Freeze

The training and test datasets are fixed after the data freeze.

All team members must use the same stratified
80/20 train-test split with seed 42.

The test dataset is reserved exclusively for
final model evaluation.
