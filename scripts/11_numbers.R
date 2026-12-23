source("R/setup.R")

# ---- Helpers ----
numbers <- list()
add <- function(id, description, value, units = "") {
  numbers[[length(numbers) + 1]] <<- data.table(id = id, description = description,
                                                value = as.character(value), units = units)
}
have <- function(...) all(file.exists(c(...)))
fmt <- function(x, digits = 0) format(round(x, digits), big.mark = ",", nsmall = digits, scientific = FALSE)
two_sig <- function(x) sub("\\.$", "", formatC(signif(x, 2), digits = 2, format = "fg", flag = "#"))

# ---- Section 3.1: peak hours ----
if (have(out_file("peak", "peak_hours.csv"), out_file("peak", "overlap_summary.csv"), out_file("peak", "ranking_table.csv"))) {
  ph <- fread(out_file("peak", "peak_hours.csv"))
  ov <- fread(out_file("peak", "overlap_summary.csv"))
  bp <- fit_price_breakpoint(fread(out_file("peak", "ranking_table.csv")))
  th <- fread(out_file("tables", "hours_above_net_load_thresholds.csv"))
  add("bp_psi", "Net load / price breakpoint (top 1,000 net load hours, Dec 2022 excluded)", fmt(bp$psi), "MW")
  add("bp_se", "Breakpoint standard error", fmt(bp$psi_se), "MW")
  for (y in c(2019, 2020, 2022)) {
    add(paste0("hours_35000_", y), paste("Hours with net load >= 35,000 MW in", y),
        th[Year == y & threshold_MW == 35000, hours_at_or_above], "hours")
    add(paste0("hours_37500_", y), paste("Hours with net load >= 37,500 MW in", y),
        th[Year == y & threshold_MW == 37500, hours_at_or_above], "hours")
  }
  add("emergency_hours_2022", "Emergency hours in 2022", ph[Definition == "emergency" & Year == 2022, .N], "hours")
  add("emergency_net_overlap_2022", "2022 emergency hours that are top-50 net load hours",
      ov[Year == 2022 & Metric1 == "emergency" & Metric2 == "net_load", Overlap], "hours")
  lo <- overlap_extremes(ov, "lowest")[Metric1 == "net_load" & Metric2 == "price"]
  add("lowest_net_price_overlap", "Lowest net load vs price overlap (year)",
      paste0(lo$Overlap, " (", lo$Year, ")"), "hours")
}

# ---- Section 3.2 / 4.1: wealth transfer ----
if (have(out_file("wt", "combined_data.csv"))) {
  cd <- fread(out_file("wt", "combined_data.csv"))
  wt_year <- cd[, .(mean_wt = mean(full_estimate, na.rm = TRUE), max_wt = max(full_estimate, na.rm = TRUE),
                    hours = .N, seg3 = sum(segment == 3L, na.rm = TRUE)), by = Year][order(Year)]
  for (y in wt_year$Year) {
    add(paste0("wt_mean_", y), paste("Mean WT, top-50 net load hours,", y), fmt(wt_year[Year == y, mean_wt]), "$/MWh")
    add(paste0("wt_annual_", y), paste("Annual WT of 1 MW over the 50 hours,", y), fmt(wt_year[Year == y, mean_wt] * N_PEAK), "$")
    add(paste0("seg3_hours_", y), paste("Hours clearing on segment 3,", y), wt_year[Year == y, seg3], "hours")
  }
  add("wt_ratio_2022_2025", "Mean WT 2022 / mean WT 2025",
      fmt(wt_year[Year == 2022, mean_wt] / wt_year[Year == 2025, mean_wt], 1), "ratio")
  add("wt_max_2022", "Highest hourly WT in 2022", fmt(wt_year[Year == 2022, max_wt]), "$/MWh")
  add("eb_dem_clear_max", "Largest cleared elastic demand", fmt(max(cd$eb_dem_clear, na.rm = TRUE)), "MW")
  add("eb_dem_bid_max", "Largest bid elastic demand", fmt(max(cd$eb_dem, na.rm = TRUE)), "MW")
  add("lambda_negative", "Hours with lambda < 0", sum(cd$lambda_cal_raw < 0, na.rm = TRUE), "hours")
}

if (have(out_file("wt", "scarcity.csv"))) {
  sc <- fread(out_file("wt", "scarcity.csv"))
  scarce <- sc[scarce == TRUE]
  add("exit_seg3_max", "Largest reduction needed to leave segment 3", fmt(max(scarce$mw_to_exit)), "MW")
  add("exit_seg3_under3gw", "Scarce hours needing < 3 GW to leave segment 3",
      paste0(sum(scarce$mw_to_exit < 3000), " of ", nrow(scarce)), "hours")
  add("exit_seg3_under300", "Scarce hours needing < 300 MW to leave segment 3", sum(scarce$mw_to_exit < 300), "hours")
}

if (have(out_file("wt", "master_t.csv"))) {
  mt <- fread(out_file("wt", "master_t.csv"))[row_num == FIG3_ROW]
  if (nrow(mt) == 2) {
    s3 <- mt[segment == 3]
    s2 <- mt[segment == 2]
    dist_to_2 <- s3$sch_load + s3$sch_exp + s3$clr_VB - s3$bp
    add("fig3_dist_to_seg2", "Figure 3 hour: reduction that reaches segment 2", fmt(dist_to_2), "MW")
    add("fig3_wt_first", "Figure 3 hour: WT of that first reduction (distance x slope3 x breakpoint)",
        fmt(dist_to_2 * s3$avg_slope * s3$bp / 1e6, 1), "$ million")
    add("fig3_wt_next", "Figure 3 hour: WT of the same reduction again on segment 2",
        fmt(dist_to_2 * s2$avg_slope * (s3$bp - dist_to_2) / 1e6, 1), "$ million")
  }
}

if (have(out_file("wt", "width_sweep.csv"))) {
  sw <- fread(out_file("wt", "width_sweep.csv"))[!is.na(bp)]
  sw[, d_bp := bp - bp[width == WIDTH_REF][1], by = row]
  med <- sw[!is.na(d_bp), .(median_shift = median(d_bp)), by = width]
  add("width_shift_25", "Median breakpoint shift at a $25 window vs $75", fmt(med[width == 25, median_shift]), "MW")
  add("width_shift_100", "Median breakpoint shift at a $100 window vs $75", fmt(med[width == 100, median_shift]), "MW")
  for (w in setdiff(med$width, c(25, 75, 100))) {
    add(paste0("width_shift_", w), paste0("Median breakpoint shift at a $", w, " window vs $75"), fmt(med[width == w, median_shift]), "MW")
  }
}

# ---- Section 3.3 / 4.1: avoided cost ----
if (have(out_file("ac", "ac_components_reference_by_iou.csv"))) {
  bars <- fread(out_file("ac", "ac_components_reference_by_iou.csv"))
  tot <- bars[, .(Total = sum(PeakVal)), by = .(IOU, Year)]
  for (y in YEARS_AC) {
    add(paste0("ac_by_iou_", y), paste("Mean AC of the top-50 net load hours by IOU,", y),
        paste(paste0(tot[Year == y, IOU], " ", fmt(tot[Year == y, Total])), collapse = "; "), "$/MWh")
  }
  planning <- bars[, .(share = sum(PeakVal[component %in% PLANNING_COMPONENTS]) / sum(PeakVal)), by = .(IOU, Year)]
  for (y in c(2024, 2025)) {
    add(paste0("planning_share_", y), paste("Planning-timeframe share of AC (gen + trans + dist),", y),
        paste(paste0(planning[Year == y, IOU], " ", fmt(100 * planning[Year == y, share], 1), "%"), collapse = "; "), "%")
  }
}

if (have(out_file("ac", "statewide_ac_reference_hours.csv"))) {
  sw_ac <- fread(out_file("ac", "statewide_ac_reference_hours.csv"))
  ac_year <- sw_ac[, .(mean_ac = mean(AC), top = max(AC), ratio = max(AC) / sort(AC, decreasing = TRUE)[min(N_PEAK, .N)]), by = Year]
  for (y in YEARS_WT) {
    add(paste0("ac_top_hour_", y), paste("Statewide AC of the highest-value peak hour,", y), fmt(ac_year[Year == y, top]), "$/MWh")
    add(paste0("ac_top_to_50th_", y), paste("Statewide AC, highest / 50th peak hour,", y), fmt(ac_year[Year == y, ratio], 1), "ratio")
  }
}

# ---- Table 2: average WT/AC ratio by year ----
if (have(out_file("wt", "combined_data.csv"), out_file("ac", "statewide_ac_reference_hours.csv"))) {
  by_year <- merge(wt_year[, .(Year, mean_wt)], ac_year[, .(Year, mean_ac)], by = "Year")
  table2 <- as.data.table(as.list(c("WT/AC Ratio", two_sig(by_year$mean_wt / by_year$mean_ac))))
  setnames(table2, c("", by_year$Year))
  fwrite(table2, out_file("tables", "table2_wt_ac_ratio.csv"))
  cat("\nTable 2. Average WT/AC ratio by analysis year.\n")
  print(table2, row.names = FALSE)
}

# ---- Save ----
out <- rbindlist(numbers)
fwrite(out, out_file("tables", "numbers_cited.csv"))
print(out[, .(id, value, units)], nrows = 200)
