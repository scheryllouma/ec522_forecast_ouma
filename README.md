# Forecasting Pacific Northwest Hydropower Generation

EC 522 Forecasting Project, University of Oregon, Fall 2026. Scheryll Ouma.

This project forecasts monthly conventional hydroelectric generation in Oregon and
Washington (GWh) 1, 3 and 6 months ahead, using a basin-wide snowpack index built
from 181 SNOTEL stations, an El Niño index and natural gas prices as predictors.
The report is `report_ouma.pdf`.

## How to reproduce the results

1. Clone this repository and open `ec522_forecast_ouma.Rproj` in RStudio.
2. Install the R packages (once):
   install.packages(c("readr", "dplyr", "tidyr", "stringr", "lubridate", "ggplot2",
                      "scales", "fpp3", "forecast", "knitr", "kableExtra"))
3. Run `R/00_run_all.R`. It runs scripts 01 to 09 in order. The cross-validation
   (script 07) fits about 740 models and can take 20 to 40 minutes.
4. Open `report_ouma.qmd` and click Render. This needs Quarto and a LaTeX
   installation. If LaTeX is missing, run `quarto install tinytex` in the Terminal.

All code reads from the files in `data/raw`. Nothing is downloaded from the web.

## Repository structure

- `data/raw/`: original downloads, unchanged
- `data/clean/`: cleaned data created by the scripts
- `R/`: numbered scripts, run in order
- `output/`: figures, tables and saved forecasts used in the report
- `report_ouma.qmd` and `report_ouma.pdf`: the final report

## Data sources (downloaded December 2026)

- Hydroelectric generation: EIA Electricity Data Browser, net generation,
  conventional hydroelectric, all sectors, monthly, Oregon and Washington
  (`eia_hydro_or_wa.csv`).
- Snowpack: NRCS Report Generator. The station list with HUC codes
  (`nrcs_snotel_stations.csv`) and start-of-month snow water equivalent for all
  active SNOTEL stations in Oregon, Washington, Idaho and Montana
  (`nrcs_swe_or.csv`, `nrcs_swe_wa.csv`, `nrcs_swe_id.csv`, `nrcs_swe_mt.csv`).
- El Niño: NOAA Climate Prediction Center, monthly ERSSTv6 Niño 3.4 index
  (`cpc_nino34.txt`).
- Natural gas: Henry Hub spot price, FRED series MHHNGSP (`fred_mhhngsp.csv`).