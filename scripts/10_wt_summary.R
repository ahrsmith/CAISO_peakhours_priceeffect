source("R/setup.R")

# ---- Inputs ----
rows <- fread(out_file("wt", "metrics.csv"))
est <- fread(out_file("wt", "estimate.csv"))
seg_wide <- fread(out_file("wt", "segment_summary.csv"))

# ---- One row per hour ----
combined <- seg_wide %>%
  left_join(est %>% dplyr::select(row_num, segment, avg_slope, min_slope, max_slope, match_type,
                                  full_estimate, full_lower_bound, full_upper_bound), by = "row_num") %>%
  left_join(rows, by = "row_num")
fwrite(combined, out_file("wt", "combined_data.csv"))

# ---- Demand-side shares and exit from segment 3 ----
fwrite(demand_shares(rows), out_file("wt", "demand_shares.csv"))
fwrite(scarcity_table(seg_wide, rows), out_file("wt", "scarcity.csv"))
