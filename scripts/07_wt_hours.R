source("R/setup.R")

# ---- Peak hours as clock hours ----
peak_hours <- fread(out_file("peak", "peak_hours.csv"))
hour_table <- fread(out_file("peak", "hour_table.csv"))
wt <- peak_hours[Definition == REFERENCE_DEFINITION, .(Year, hr_yr, Rank)]
setorder(wt, Year, Rank)
wt[, row_num := .I]
wt <- wt_clock_hours(wt, hour_table)

# ---- Net load and clearing price of each hour ----
nl <- read_netload()
wt <- merge(wt, nl[, .(OPR_DT, OPR_HR, use_MW, rens_MW, net)], by = c("OPR_DT", "OPR_HR"), all.x = TRUE)
smec <- fread(out_file("peak", "smec_hourly.csv"))
wt <- merge(wt, smec[, .(OPR_DT, OPR_HR, clearing_price = smec)], by = c("OPR_DT", "OPR_HR"), all.x = TRUE)
setorder(wt, row_num)
check_wt_hours_match_ranking(wt, hour_table)

# ---- DAM schedules (ENE_SLRS) ----
sched_file <- out_file("wt", "dam_schedules.csv")
sched <- if (file.exists(sched_file)) fread(sched_file) else if (file.exists(raw_path("dam_schedules_existing"))) {
  fread(raw_path("dam_schedules_existing"))
} else data.table(OPR_DT = as.IDate(character()), OPR_HR = integer())
sched[, OPR_DT := as.IDate(OPR_DT)]
needed <- unique(wt[Year %in% YEARS_WT, .(OPR_DT, OPR_HR)])
missing <- needed[!sched, on = c("OPR_DT", "OPR_HR")]
if (nrow(missing) > 0) {
  stop_if_not(isTRUE(DOWNLOAD$dam_schedules), nrow(missing),
              " wealth transfer hours have no DAM schedule; set DOWNLOAD$dam_schedules <- TRUE")
  log_step("Downloading DAM schedules for ", nrow(missing), " hours")
  new <- as.data.table(get_caiso_dam_schedule(missing))
  new[, OPR_DT := as.IDate(OPR_DT)]
  sched <- unique(rbind(sched, new, fill = TRUE), by = c("OPR_DT", "OPR_HR"))
}
fwrite(sched, sched_file)
wt <- merge(wt, sched, by = c("OPR_DT", "OPR_HR"), all.x = TRUE)
setorder(wt, row_num)
check_no_missing(wt[Year %in% YEARS_WT], c("clearing_price", "net", "Load", "Import", "Export"), "Wealth transfer hours")
fwrite(wt, out_file("wt", "wt_hours.csv"))
