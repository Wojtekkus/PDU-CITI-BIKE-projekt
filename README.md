# PDU-CITI-BIKE-projekt
# Citi Bike analysis (Jersey City)

A university team project analysing public Citi Bike trip data from Jersey City in R. Each team member worked on a separate topic.

| Script | Topic |
|---|---|
| `scripts/Analiza_predykcyjna.R` | Daily demand prediction (Wojciech Kuś) |
| `scripts/profilowanie_uzytkownikow_Alicja.R` | User profiles and most popular routes (teammate) |
| `scripts/zapelnione_i_puste_stacje.R` | Stations with a surplus or shortage of bikes (teammate) |

## Demand prediction

**Question:** how well can the number of rentals per day be predicted from the weather and the calendar?

**Data**
- 243,371 trips from January, April and July 2023 (92 days), from [Citi Bike System Data](https://citibikenyc.com/system-data)
- Daily mean temperature and precipitation from the [Open-Meteo](https://open-meteo.com/) archive API

**Method:** linear regression (`lm`) with four predictors: mean temperature, rain (more than 1 mm per day), weekend, and number of days since the start of the data.

**Results**

| Measure | Value |
|---|---|
| Average rentals per day | 2,645 |
| Mean absolute error, 5-fold cross-validation | 331 |
| Mean absolute error when always predicting the mean | 755 |
| R² on the training data | 0.76 |

**Limitations**
- The data covers only three months of one year.
- Cross-validation used randomly chosen days from the same three months, so it does not show how the model would perform in a month it has not seen.

## How to run

1. Install R and the `dplyr` package.
2. Download the `JC-202301`, `JC-202304` and `JC-202307` trip data files from Citi Bike System Data and put the CSV files in a folder named `dane`.
3. Run `scripts/Analiza_predykcyjna.R` with the folder containing `dane` as the working directory. Weather data is downloaded automatically.
