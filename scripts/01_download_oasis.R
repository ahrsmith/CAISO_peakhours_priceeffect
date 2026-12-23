source("R/setup.R")

# ---- DAM LMPs from OASIS zip files (LMPs23on.csv) ----
if (isTRUE(DOWNLOAD$lmp_zips)) {
  log_step("Reading OASIS LMP zip files ", LMP_ZIP_RANGE[1], " to ", LMP_ZIP_RANGE[2])
  z <- zipped_caiso_dam_lmp(LMP_ZIP_RANGE[1], LMP_ZIP_RANGE[2])
  if (length(z$missing)) warning(length(z$missing), " days have no LMP zip, e.g. ", z$missing[1], call. = FALSE)
  fwrite(z$data, raw_path("lmp_2023on"))
}

# ---- Actual hourly load by TAC area (usage19on.csv) ----
if (isTRUE(DOWNLOAD$tac_load)) {
  log_step("Downloading actual TAC area load")
  tac <- get_caiso_ACT_use(paste0(min(YEARS_AC), "-01-01"), paste0(max(YEARS_AC), "-12-31"))
  fwrite(tac, raw_path("tac_load"))
}
