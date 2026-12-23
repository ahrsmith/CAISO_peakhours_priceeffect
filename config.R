# ---- Locations ----
DATA_DIR   <- "data"
OUTPUT_DIR <- "outputs"

RAW <- list(
  lmp_2023on             = "oasis/LMPs23on.csv",
  lmp_2021_2023          = "oasis/LMPs21to23.csv",
  lmp_2019_2020          = "oasis/LMPs19to20.csv",
  netload                = "oasis/netload19on.csv",
  tac_load               = "oasis/usage19on.csv",
  emergencies            = "caiso/caiso_emergencies.csv",
  moer_zips              = c(PGE  = "sgip/SGIP_CAISO_PGE.zip",
                             SCE  = "sgip/SGIP_CAISO_SCE.zip",
                             SDGE = "sgip/SGIP_CAISO_SDGE.zip"),
  weather_dir            = "noaa",
  cat_prices             = "carb/nc-allowance_prices.csv",
  ra_price_dir           = "cpuc",
  as_data                = "dmm/AS_data_plusproj.xlsx",
  acc_original           = "acc/2024 ACC Electric Model_PGE.xlsx",
  acc_template           = "acc/2024 ACC Electric Model_NewTemplate.xlsx",
  bids_dam_dir           = "oasis/bids/DAM",
  bids_cb_dir            = "oasis/bids/CB",
  lmp_zip_dir            = "oasis/lmp_zips",
  dam_schedules_existing = "oasis/peak_hr_scheds.csv"
)

DIRS <- list(
  peak        = "intermediate/peak_hours",
  acc_inputs  = "intermediate/acc_inputs",
  acc_books   = "intermediate/acc_workbooks",
  acc_results = "intermediate/acc_results",
  ac          = "intermediate/avoided_cost",
  wt          = "intermediate/wealth_transfer",
  tables      = "tables",
  figures     = "figures",
  hour_plots  = "figures/hourly_slope_diagnostics"
)

# ---- Study period ----
YEARS_AC <- 2019:2025
YEARS_WT <- 2022:2025
N_PEAK   <- 50
TZ_LOCAL <- "America/Los_Angeles"

MISSING_LOAD_HOURS <- data.frame(OPR_DT = as.Date("2024-08-31"), OPR_HR = 11L)

# ---- Peak hour definitions ----
PEAK_DEFINITIONS     <- c("gross_load", "net_load", "price", "emergency")
REFERENCE_DEFINITION <- "net_load"
DEFINITION_LABELS <- c(gross_load = "Gross Load", net_load = "Net Load", price = "Price",
                       emergency = "Emergency", acc_value = "Top ACC Value")
EMERGENCY_EVENT_LABELS <- c("Alert" = "EEA1", "Stage 2" = "EEA2", "Stage 3" = "EEA3")

BREAKPOINT_TOP_N         <- 1000
BREAKPOINT_EXCLUDE_YEAR  <- 2022
BREAKPOINT_EXCLUDE_MONTH <- 12
DURATION_PLOT_HOURS      <- 100
NET_LOAD_THRESHOLDS      <- c(35000, 37500)

# ---- Avoided cost (ACC) settings ----
IOUS     <- c("PGE", "SCE", "SDGE")
IOU_ACC  <- c(PGE = "PG&E", SCE = "SCE", SDGE = "SDG&E")
DLAP_NODES <- c(PGE = "DLAP_PGAE-APND", SCE = "DLAP_SCE-APND", SDGE = "DLAP_SDGE-APND")
TAC_AREAS  <- c(PGE = "PGE-TAC", SCE = "SCE-TAC", SDGE = "SDGE-TAC")

CZ_MAP <- data.frame(
  CZ      = c("CZ1", "CZ2", "CZ3A", "CZ3B", "CZ4", "CZ5", "CZ6", "CZ7", "CZ8", "CZ9",
              "CZ10", "CZ11", "CZ12", "CZ13", "CZ14", "CZ15", "CZ16"),
  `PG&E`  = c(1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0, 1, 1, 1, 0, 0, 1),
  SCE     = c(0, 0, 0, 0, 0, 0, 1, 0, 1, 1, 1, 0, 0, 1, 1, 1, 1),
  `SDG&E` = c(0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 1, 0, 0, 0, 1, 1, 0),
  check.names = FALSE
)

GEN_THRESHOLD <- c(base = 500, gen250 = 250, gen750 = 750)
ACC_SCENARIOS <- names(GEN_THRESHOLD)
RA_FILE_YEARS <- 2019:2023
RA_MPB        <- c(`2024` = 19.39, `2025` = 15.51)

TRANS_THRESHOLD <- 250

DIST_ZONES <- c("CZ1-PGE", "CZ2-PGE", "CZ3A-PGE", "CZ3B-PGE", "CZ4-PGE", "CZ5-PGE", "CZ6-SCE",
                "CZ7-SDGE", "CZ8-SCE", "CZ9-SCE", "CZ10-SDGE", "CZ10-SCE", "CZ11-PGE", "CZ12-PGE",
                "CZ13-PGE", "CZ13-SCE", "CZ14-SCE", "CZ14-SDGE", "CZ15-SCE", "CZ15-SDGE",
                "CZ16-SCE", "CZ16-PGE")
WEATHER_STATION <- c(
  "CZ1-PGE" = "eureka", "CZ2-PGE" = "santa rosa", "CZ3A-PGE" = "oakland", "CZ3B-PGE" = "oakland",
  "CZ4-PGE" = "san jose", "CZ5-PGE" = "santa maria", "CZ6-SCE" = "torrance",
  "CZ7-SDGE" = "lindbergh", "CZ8-SCE" = "fullerton", "CZ9-SCE" = "burbank",
  "CZ10-SDGE" = "riverside", "CZ10-SCE" = "riverside", "CZ11-PGE" = "red bluff",
  "CZ12-PGE" = "sac", "CZ13-PGE" = "sac", "CZ13-SCE" = "sac", "CZ14-SCE" = "palmdale",
  "CZ14-SDGE" = "palmdale", "CZ15-SCE" = "palmsprings", "CZ15-SDGE" = "palmsprings",
  "CZ16-SCE" = "blue canyon", "CZ16-PGE" = "blue canyon"
)
TMY_SOURCE_YEAR <- c(2004, 2008, 2014, 2011, 2017, 2013, 2011, 2008, 2006, 2012, 2005, 2004)
SUMMER_MONTHS   <- 6:9
WINTER_MONTHS   <- c(12, 1, 2, 3)

LMP_GAP_FILL <- data.frame(source = c("2025-01-01", "2025-01-02", "2025-01-03"),
                           target = c("2025-04-03", "2025-04-04", "2025-04-05"))

ACC_INPUT_CELLS <- list(
  energy_PGE  = list(sheet = "Energy", col = 3,  row = 6),
  energy_SCE  = list(sheet = "Energy", col = 35, row = 6),
  energy_SDGE = list(sheet = "Energy", col = 67, row = 6),
  gen_price   = list(sheet = "Generation Capacity", col = 3, row = 4),
  gen_weights = list(sheet = "Generation Capacity", col = 3, row = 11),
  trans       = list(sheet = "Transmission", col = 24, row = 17),
  dist_first  = list(sheet = "Distribution", col = 24, row = 25),
  dist_step   = 23,
  cat_price   = list(sheet = "Emissions", col = 19, row = 4),
  moer_PGE    = list(sheet = "Emissions", col = 3,  row = 48),
  moer_SCE    = list(sheet = "Emissions", col = 36, row = 48),
  moer_SDGE   = list(sheet = "Emissions", col = 69, row = 48),
  as_share    = list(sheet = "AS Procurement", col = 3, row = 3),
  losses      = list(sheet = "Losses", col = 13, row = 7)
)

ACC_ORIGINAL_RANGES <- list(
  dist_pcaf = list(sheet = "Distribution", range = "W24:AS8784"),
  losses    = list(sheet = "Losses", range = "L6:O8766")
)

ACC_RUN <- list(
  dropdown_sheet = "Dropdowns", utility_cell = "Z4", cz_cell = "AB4",
  output_sheet = "Detailed Output", top_row = 9, bottom_row = 8769, left_col = 35, right_col = 388,
  block_first_col = 35, block_stride = 33, block_width = 7,
  ghg_check_sheet = "Emissions", ghg_check_range = "S15:Y16"
)
EXPECTED_GHG_MULTIPLIERS <- NULL
PYTHON_EXE <- "python"
ACC_COMPONENTS <- c("cap_and_trade", "ghg_adder", "energy", "generation", "transmission",
                    "distribution", "ancillary_svcs", "losses", "methane_leakage", "air_quality_adder")
COMPONENT_LABELS <- c(energy = "Energy", generation = "Generation", transmission = "Transmission",
                      distribution = "Distribution", cap_and_trade = "Cap & Trade",
                      ghg_adder = "GHG Adder", ancillary_svcs = "Ancillary Services",
                      losses = "Losses", methane_leakage = "Methane Leakage",
                      air_quality_adder = "Air Quality Adder")
PLANNING_COMPONENTS <- c("generation", "transmission", "distribution")
TD0_COMPONENTS      <- c("transmission", "distribution")

# ---- Downloads (scripts/01) ----
DOWNLOAD <- list(lmp_zips = FALSE, tac_load = FALSE, dam_schedules = TRUE)
LMP_ZIP_RANGE <- c("2023-01-01", "2025-12-31")

# ---- Wealth transfer settings ----
BID_FLOOR   <- -150
BAND_WIDTH  <- 75
BAND_STEP   <- 5
SEARCH_HI   <- 300
TOP_TRIM    <- 1
SLOPE_PROBS <- c(0.15, 0.85)
WIDTH_SWEEP  <- c(25, 50, 75, 100, 125, 150)
WIDTH_REF    <- 75
WIDTH_SAMPLE <- 50
SEED         <- 1001
PARALLEL_WORKERS <- NULL
WT_TEST_HOURS_PER_YEAR <- NULL

FIG2_HOUR  <- list(OPR_DT = "2023-08-17", OPR_HR = 21)
FIG3_ROW   <- 189
APPX1_HOUR      <- list(OPR_DT = "2023-08-17", OPR_HR = 21)
APPX1_IMPORT_ID <- 246186
APPX1_EXPORT_ID <- 117971
APPX2_MSG_ID <- 304325
APPX2_MSG_SC <- 139213
APPX_SHOW_SOURCE <- FALSE

# ---- Figures ----
FIG_DPI <- 300
FIG_BG  <- "white"
MAKE_HOURLY_DIAGNOSTIC_PLOTS <- TRUE

# ---- Method options ----
OPTIONS <- list(
  ra_2023_annual         = "file",
  fig8_range_definitions = c("gross_load", "net_load", "price", "emergency", "acc_value")
)

# ---- Local overrides ----
if (file.exists("config_local.R")) source("config_local.R")
