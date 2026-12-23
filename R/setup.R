# ---- Packages ----
suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(readxl)
  library(lubridate)
  library(stringr)
  library(ggplot2)
  library(scales)
  library(glue)
  library(furrr)
})

# ---- Configuration ----
source("config.R")

# ---- Helper functions ----
for (helper_file in c("R/utils.R", "R/checks.R", "R/caiso_oasis.R", "R/peak_hours.R", "R/acc_inputs.R",
                      "R/acc_excel.R", "R/avoided_cost.R", "R/bid_curves.R", "R/slopes.R")) {
  source(helper_file)
}
rm(helper_file)
