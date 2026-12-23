source("R/setup.R")

# ---- Inputs ----
peak_hours <- fread(out_file("peak", "peak_hours.csv"))
acc <- setNames(lapply(ACC_SCENARIOS, load_acc_results), ACC_SCENARIOS)

# ---- Figure 8 and Appendix Figure 6 tables ----
f8 <- fig8_tables(acc, peak_hours)
fwrite(f8$bars, out_file("ac", "ac_components_reference_by_iou.csv"))
fwrite(f8$by_definition, out_file("ac", "ac_components_all_definitions_by_iou.csv"))
fwrite(f8$definition_totals, out_file("ac", "ac_totals_by_definition.csv"))
fwrite(f8$ranges, out_file("ac", "ac_definition_ranges.csv"))
fwrite(f8$points, out_file("ac", "ac_scenario_totals.csv"))

# ---- Statewide hourly avoided cost in the reference peak hours (Figure 9) ----
fwrite(statewide_peak_hour_ac(acc$base, peak_hours), out_file("ac", "statewide_ac_reference_hours.csv"))
log_step("Avoided cost tables written to ", out_dir("ac"))
