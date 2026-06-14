# Milan Housing Price Prediction
 
> **Note:** The report is written in **Italian**. This README provides a full description in English for accessibility.
 
## Overview
 
This project tackles the prediction of **residential property selling prices in Milan** using a range of supervised learning and data mining techniques. The analysis places particular emphasis on preprocessing, missing value imputation, and geographic feature engineering.
 
The work was developed as a final project for the *Data Mining* course and submitted as part of a private Kaggle competition (*Milan Housing - Data Mining, CLAMSES 25/26*) with 55 participants.
 
🥉 **Final ranking: 3rd place out of 55** — private leaderboard MAE: **70,746.9** (scored on ~62% of test data)
 
---
 
## Dataset
 
Each observation corresponds to a residential unit in Milan, described through 15 variables grouped into four categories:
 
- **Descriptive:** condition, square meters, number of rooms and bathrooms, floor, energy class, lift, parking, heating, and other features (balcony, exposure, window type, etc.)
- **Structural:** total floors in building, year of construction
- **Geographic:** neighborhood (`zone`, 149 distinct levels)
- **Economic:** condominium fees
The target variable is `selling_price` (in euros), modeled as `log(selling_price / square_meters)` to improve normality and reduce the influence of outliers.
 
Training set: 8,000 observations — Test set: 4,800 observations
 
---
 
## Preprocessing & Feature Engineering
 
Extensive data cleaning and feature engineering were performed, including:
 
- Imputation of missing values via contingency tables and linear regression models
- Outlier detection and conservative treatment
- Geocoding of neighborhoods via ArcGis and computation of distances from the Duomo and the nearest metro station
- Mapping of 149 zones to OMI macro-areas for spatial exploration
- Parsing of the unstructured `other_features` text field into binary variables (balcony, garden, cellar, alarm, terrace, pool, etc.)
- Construction of a `features_score` (weighted by linear model coefficients) and an `exposure_score` (manually assigned based on Milan housing preferences)
- Target encoding of the high-cardinality `zone` variable (149 levels)
- Ordinal encoding of energy efficiency classes
- Creation of `age` from year of construction, with historical period groupings for imputation
---
 
## Models
 
| Model | MAE Train | MAE Validation |
|---|---|---|
| Benchmark (median) | 168,635 | 178,576 |
| OLS (reduced, 6 predictors) | 154,860 | 163,983 |
| OLS (full, 179 predictors) | 79,900 | 84,226 |
| PCR (ncomp = 177) | 79,895 | 86,039 |
| Forward Stepwise | 79,885 | 84,212 |
| Backward Stepwise | 79,885 | 84,204 |
| Ridge (λ = 0.011) | 79,952 | 84,125 |
| Elastic Net (λ = 0.002) | 80,127 | 83,988 |
| LASSO (λ = 0.002) | 81,082 | 84,344 |
| LARS (S = 166) | 79,981 | 84,000 |
| GAM (reduced) | 105,793 | 110,093 |
| **GAM (full)** | **76,107** | **83,012** |
 
The full GAM model — combining smooth terms on continuous variables with linear terms for categorical predictors — achieved the best validation MAE and was selected for the official submission (retrained on all 8,000 observations): **MAE = 74,568**.
 
### Post-exam experiments (`extras/`)
 
After the official submission, tree-based ensemble methods were explored, pushing the private leaderboard MAE to **70,746.9**:
 
- Random Forest (`randomForest`, `ranger`)
- Gradient Boosting Machine (`gbm`)
- XGBoost with cross-validated hyperparameter tuning
- Ensemble averaging of the best tree-based models
These scripts are included in the `extras.R` file for reference and are not part of the official report.
 
---
 
## Tech Stack
 
- **Language:** R
- **Key packages:** `caret`, `mgcv`, `glmnet`, `lars`, `randomForest`, `ranger`, `gbm`, `xgboost`, `sf`, `ggplot2`
---
 
## Author
 
Beatrice Malvezzi
*Data Mining — A.Y. 2025/26, Università degli Studi di Milano-Bicocca*
 
