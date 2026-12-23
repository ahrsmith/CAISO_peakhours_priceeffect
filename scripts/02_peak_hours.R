source("R/setup.R")

# ---- Hour index ----
hour_table <- build_hour_table(read_netload())
fwrite(hour_table, out_file("peak", "hour_table.csv"))

# ---- System marginal energy price ----
full_lmps <- lmps_with_gap_fill(read_lmps_combined())
smec <- smec_hourly(full_lmps)
fwrite(smec, out_file("peak", "smec_hourly.csv"))

# ---- Rankings and peak hour definitions ----
ranking <- build_ranking_table(hour_table, smec)
emergency <- index_emergency_hours(emergency_event_hours(read_emergency_events()), hour_table)
peak_hours <- peak_hour_table(ranking, emergency)
fwrite(ranking, out_file("peak", "ranking_table.csv"))
fwrite(emergency, out_file("peak", "emergency_hours.csv"))
fwrite(peak_hours, out_file("peak", "peak_hours.csv"))
fwrite(emergency_counts(emergency), out_file("tables", "emergency_hours_by_type.csv"))
print(peak_hours[, .N, by = .(Definition, Year)][order(Definition, Year)])

# ---- Overlap between definitions (Figure 6) ----
fwrite(overlap_summary(peak_hours), out_file("peak", "overlap_summary.csv"))

# ---- Hours above the net load thresholds (Section 3.1) ----
fwrite(hours_above_thresholds(ranking), out_file("tables", "hours_above_net_load_thresholds.csv"))
log_step("Peak hours done")
