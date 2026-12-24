# Characterizing Peak-Hour Demand Reduction: Wealth Transfers versus Avoided Utility Costs

Code for *Characterizing Peak Hour Demand Reduction: Wealth Transfers versus Avoided Utility Costs* (Smith, Jenn, Kissock; UC Davis Energy and Efficiency Institute).

## Requirements
- R 4.3 or later with data.table, dplyr, tidyr, purrr, readr, readxl, lubridate, stringr, ggplot2, scales, glue, furrr, future, zoo, timeDate, segmented, patchwork, httr.
- Python with `openpyxl` and `pywin32`.

## Layout
```
config.R                 all settings, thresholds, file locations and method options
config_local_TEMPLATE.R  copy to config_local.R for device-specific paths
run_all.R                runs the stages in order
R/                       necessary functions
scripts/01-12            the stages
python/acc_excel.py      writes inputs into the ACC, recalculates it, loops the climate zones
```

## Inputs (`RAW` in config.R, relative to `DATA_DIR`)
| Key | File | Source |
|---|---|---|
| `lmp_2019_2020`, `lmp_2021_2023`, `lmp_2023on` | DAM LMPs by node (energy, congestion, loss, GHG) | CAISO OASIS, PRC_LMP (DAM) |
| `netload` | hourly system gross load (`use_MW`), wind + solar generation (`rens_MW`) and net load (`net` = `use_MW` − `rens_MW`) | gross load: CAISO OASIS; wind and solar: EIA-930 hourly operating data |
| `tac_load` | actual hourly load by TAC area | CAISO OASIS, SLD_FCST (ACTUAL) |
| `emergencies` | `event_type`, `start_datetime`, `end_datetime` of alerts and EEAs | CAISO notices |
| `moer_zips` | marginal emissions per IOU | WattTime SGIP signal |
| `weather_dir` | daily dry bulb temperature, one folder per station | NOAA Local Climatological Data |
| `cat_prices` | quarterly auction settlement prices | CARB |
| `ra_price_dir` | `<year>_systemRA_prices.csv`, monthly system RA prices | CPUC Resource Adequacy reports |
| `as_data` | ancillary services cost as share of energy cost by year | CAISO DMM annual reports |
| `acc_original`, `acc_template` | 2024 ACC electric model (PG&E) and the workbook used for ex-post inputs | CPUC Avoided Cost Calculator, original version here: https://www.cpuc.ca.gov/dercosteffectiveness, modified version available here: https://doi.org/10.5281/zenodo.25577719 |
| `bids_dam_dir`, `bids_cb_dir` | daily DAM public bids and convergence bids | CAISO OASIS public bids |
| `dam_schedules_existing` | DAM load, generation, import, export schedules | CAISO OASIS, ENE_SLRS |

## Running
1. Copy `config_local_TEMPLATE.R` to `config_local.R` and set `DATA_DIR`, `OUTPUT_DIR` and `PYTHON_EXE`.
2. Open the project at the repository root and run `source("run_all.R")`, or source any single script in `scripts/`. Each stage saves its results under `OUTPUT_DIR`, and later stages read them from there.

| Stage | Output |
|---|---|
| 02_peak_hours | hour index, SMEC, peak hours by definition, overlaps, hours above the net load thresholds |
| 03_acc_inputs | every input block written to the ACC |
| 04_acc_workbooks | one recalculated workbook per scenario |
| 05_acc_run_czs | hourly avoided cost components for 22 utility / climate zone runs |
| 06_avoided_cost | peak hour avoided cost by IOU, definition and scenario |
| 07_wt_hours | wealth transfer hours with SMEC and DAM schedules |
| 08_bid_curves | supply and demand curves and bid statistics |
| 09_slopes | segments, slopes, wealth transfer, window width sensitivity |
| 10_wt_summary | hourly table, demand-side shares, reduction needed to leave segment 3 |
| 11_numbers | `tables/numbers_cited.csv`: numbers quoted in the paper, including the net load / price breakpoint; `tables/table2_wt_ac_ratio.csv`: main ratio cited |
| 12_plots | every figure |

## Figures (`OUTPUT_DIR/figures`, all made in `scripts/12_plots.R`)
Each figure is saved twice under the manuscript's numbering: a PNG (for the Word file) and a vector PDF with embedded fonts (for the journal).

| Paper | File (.png and .pdf) |
|---|---|
| Figure 1 | Figure_1 (diagram) |
| Figure 2 | Figure_2 |
| Figure 3 | Figure_3 |
| Figure 4 | Figure_4 |
| Figure 5a, 5b | Figure_5 |
| Figure 6a, 6b | Figure_6 |
| Figure 7 | Figure_7 |
| Figure 8 | Figure_8 |
| Figure 9 | Figure_9 |
| Figure 10a–c | Figure_10 |
| Figure 11a, 11b | Figure_11 |
| Figure B.1a, B.1b | Figure_B1 |
| Figure B.2 | Figure_B2 |
| Figure B.3 | Figure_B3 |
| Figure B.4 | Figure_B4 |
| Figure B.5a, B.5b | Figure_B5 |
| Figure B.6 | Figure_B6 |
| Figure B.7 | Figure_B7 |
| Figure B.8a, B.8b | Figure_B8 |
| Figure B.9a, B.9b | Figure_B9 |
| Figure B.10 | Figure_B10 |

Figures B.1–B.2 plot real bids from the DAM public bid file of one hour (`APPX1_HOUR` in config.R); every plotted point is listed with its file, hour, scheduling coordinator and resource ID in `tables/appfig01_02_bid_sources.csv`. With `MAKE_HOURLY_DIAGNOSTIC_PLOTS <- TRUE`, the code also saves one segment plot per wealth transfer hour in `figures/hourly_slope_diagnostics`; those plots were used to inspect every breakpoint.
