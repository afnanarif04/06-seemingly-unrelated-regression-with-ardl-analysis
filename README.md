# SUR-ARDL Estimation

Replication code for a seemingly unrelated regression extension of the
autoregressive distributed lag (ARDL) bounds testing framework, applied to the
income-emissions relationship in a panel of economies. The repository contains
the full estimation pipeline used to produce the reported tables and figures,
together with a short standalone example for quick replication.

## What the code does

The system estimator stacks the ARDL error-correction equations of a group of
economies into a seemingly unrelated regression system and estimates it jointly
by feasible generalised least squares. A fully modified variant adds a
bias correction for residual serial correlation and regressor endogeneity. The
estimator is valid whether the regressors are stationary or integrated of order
one, and it delivers efficiency gains over single-equation estimation when the
equation disturbances are correlated across units.

## Repository contents

### Full replication pipeline

Run the scripts in numerical order. Each script prints the name of the next.

| Script | Purpose | Output |
|--------|---------|--------|
| `00_estimator_functions.R` | Estimator library, sourced by later scripts | none (functions only) |
| `01_data_preparation.R` | Build the analysis panel, log transforms, group assignment | `panel.rds` |
| `02_pretests_unit_root.R` | ADF and KPSS unit root tests | two CSV files |
| `03_pretests_cd_homogeneity_bounds.R` | Cross-sectional dependence, slope homogeneity, bounds F | three CSV files |
| `04_sur_ardl.R` | Main SUR-ARDL and fully modified estimation | two CSV files |
| `05_baselines.R` | Single-equation OLS-ARDL baseline | one CSV file |
| `06_robustness.R` | Policy-regime regrouping and cubic specification | two CSV files |
| `07_all_results_excel.R` | Consolidate every result into one workbook | `ALL_RESULTS.xlsx` |
| `08_figures.R` | Publication figures | three PNG files |

### Short standalone example

For a fast check of the method without running the full pipeline:

| Script | Purpose | Output |
|--------|---------|--------|
| `simple_01_simulation.R` | Small simulation showing the efficiency gain of the system estimator over single-equation estimation | `simple_simulation_results.csv` |
| `simple_02_estimation.R` | Apply the estimator to the Excel data for one group | `simple_estimation_results.csv` |
| `simple_03_figure.R` | Plot the fitted curve for that group | `simple_ekc_figure.png` |

The simulation script uses base R only. The estimation and figure scripts use
`readxl` to read the data and base graphics to plot.

## Data

The prepared panel is in `ekc_panel_data.xlsx`, with two sheets: `panel_data`
(the analysis variables) and `data_dictionary` (variable definitions, units,
sources, and download links). The panel can be rebuilt from the original public
sources listed below.

| Variable | Description | Source | Series | Download |
|----------|-------------|--------|--------|----------|
| `co2_pcap` | CO2 emissions per capita (tonnes) | Our World in Data, Global Carbon Budget | `co2_per_capita` | https://ourworldindata.org/grapher/co-emissions-per-capita?tab=table |
| `gdp_pcap` | GDP per capita, constant 2015 US$ | World Bank World Development Indicators | `NY.GDP.PCAP.KD` | https://databank.worldbank.org/source/world-development-indicators |
| `re_share` | Renewable energy share in final energy consumption (%) | World Bank World Development Indicators | `EG.FEC.RNEW.ZS` | https://databank.worldbank.org/source/world-development-indicators |

The group assignments (`re_group`, `eu_group`, `cubic_panel`) are constructed
from the renewable share and the policy timeline as described in the manuscript
and are included directly in the prepared workbook.

## Requirements

- R version 4.0 or later
- Packages: `tidyverse`, `readxl`, `urca`, `plm`, `openxlsx`, `sandwich`

Each script installs any missing packages automatically on first run.

## How to run

1. Open the project folder in your R environment.
2. Run `01_data_preparation.R` through `08_figures.R` in order.
3. All inputs and outputs stay in this single folder.

To try the short example instead, run `simple_01_simulation.R`,
`simple_02_estimation.R`, and `simple_03_figure.R`.

## License

Released under the MIT License. See `LICENSE`.
