source("R/setup.R")

# ---- Hours and parallel plan ----
wt <- fread(out_file("wt", "wt_hours.csv"))
wt[, `:=`(start_time = with_tz(start_time, TZ_LOCAL), end_time = with_tz(end_time, TZ_LOCAL))]
rows <- wt[Year %in% YEARS_WT]
check_bid_files(unique(rows$OPR_DT))
fig2_row <- fig2_row_num(rows)
if (!is.null(WT_TEST_HOURS_PER_YEAR)) rows <- rows[Rank <= WT_TEST_HOURS_PER_YEAR | row_num %in% c(fig2_row, FIG3_ROW)]
if (identical(PARALLEL_WORKERS, 1)) plan(sequential) else if (is.null(PARALLEL_WORKERS)) plan(multisession) else plan(multisession, workers = PARALLEL_WORKERS)

# ---- Curves, one bid file per day ----
results <- list()
for (d in as.character(sort(unique(rows$OPR_DT)))) {
  day_bids <- read_dam_bid_day(d)
  day_cb <- read_cb_day(d)
  for (i in which(rows$OPR_DT == as.IDate(d))) {
    h <- rows[i]
    log_step("row ", h$row_num, "  ", format(h$start_time, "%Y-%m-%d %H:%M"))
    results[[paste0("row_", h$row_num)]] <- build_hour(h, day_bids, day_cb, edge_cases = h$row_num == fig2_row)
  }
}
plan(sequential)
results <- results[paste0("row_", sort(rows$row_num))]

# ---- Save ----
saveRDS(lapply(results, `[[`, "curves"), out_file("wt", "curves.rds"))
metrics <- merge(rows, rbindlist(lapply(results, `[[`, "metrics")), by = "row_num")
fwrite(metrics, out_file("wt", "metrics.csv"))
fwrite(rbindlist(lapply(results, `[[`, "example_bids"), fill = TRUE), out_file("wt", "example_intertie_bids.csv"))
fwrite(data.table(fig2_row = fig2_row), out_file("wt", "fig2_row.csv"))
log_step("Curves for ", length(results), " hours saved")
