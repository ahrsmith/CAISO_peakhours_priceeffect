source("R/setup.R")

# ---- Energy: DLAP LMPs ----
full_lmps <- lmps_with_gap_fill(read_lmps_combined())
for (iou in IOUS) fwrite(energy_wide_for_node(full_lmps, DLAP_NODES[[iou]]), acc_input_file(paste0("energy_", iou)))

# ---- Generation capacity: RA price and net load PCAFs ----
ra <- read_ra_prices()
ra_summary <- ra_annual_summary(ra)
fwrite(ra_summary, out_file("tables", "ra_annual_prices.csv"))
fwrite(ra_price_row(ra_summary), acc_input_file("gen_price"))
hour_table <- build_hour_table(read_netload())
for (s in ACC_SCENARIOS) {
  fwrite(gen_pcaf(hour_table, GEN_THRESHOLD[[s]]), acc_input_file(paste0("gen_weights_", s)))
}

# ---- Transmission capacity: gross TAC load PCAFs ----
fwrite(trans_block(read_tac_loads()), acc_input_file("trans"))

# ---- Distribution capacity: temperature-remapped PCAFs ----
temps <- build_temperature_tables()
fwrite(temps$missing, out_file("tables", "weather_missing_days.csv"))
alloc_2018 <- read_acc_dist_pcaf_2018()
for (y in YEARS_AC) fwrite(dist_pcaf_for_year(y, temps, alloc_2018), acc_input_file(paste0("dist_", y)))

# ---- Emissions: cap-and-trade price and marginal emissions ----
fwrite(read_cat_prices(), acc_input_file("cat_price"))
for (iou in IOUS) fwrite(moer_wide(read_moer_zip(raw_path("moer_zips")[[iou]])), acc_input_file(paste0("moer_", iou)))

# ---- Ancillary services and losses ----
fwrite(read_as_share(), acc_input_file("as_share"))
fwrite(loss_block(read_acc_losses_2018()), acc_input_file("losses"))
log_step("ACC inputs written to ", out_dir("acc_inputs"))
