source("R/setup.R")

# ---- Inputs ----
rows <- fread(out_file("wt", "metrics.csv"))
curves <- readRDS(out_file("wt", "curves.rds"))
supply <- function(rn) curves[[paste0("row_", rn)]][[CURVE_NAMES[["sup_cal"]]]]

# ---- Segments and slopes per hour ----
master_t <- rbindlist(lapply(seq_len(nrow(rows)), function(i) {
  r <- rows[i]
  est <- estimate_hour_slopes(supply(r$row_num))
  if (!est$complete) {
    message("row ", r$row_num, ": breakpoint left one segment empty; skipped")
    return(NULL)
  }
  cbind(data.table(row_num = r$row_num, opr_dt = r$OPR_DT, opr_hr = r$OPR_HR, metered_load = r$use_MW,
                   sch_load = r$Load, sch_exp = r$Export, clr_VB = r$vb_dem_clear, price = r$clearing_price,
                   floor_price = est$floor_price, bp = est$bp, bp_se = est$bp_se, bp_method = est$bp_method),
        as.data.table(est$seg_sum))
}))
fwrite(master_t, out_file("wt", "master_t.csv"))
print(master_t[segment == 2L, .N, by = bp_method])

# ---- Wealth transfer estimates ----
fwrite(wealth_transfer_estimates(master_t), out_file("wt", "estimate.csv"))
fwrite(segment_summary_wide(master_t), out_file("wt", "segment_summary.csv"))

# ---- Modal window width sweep (Appendix Figure 3) ----
set.seed(SEED)
sample_rows <- sample(names(curves), min(WIDTH_SAMPLE, length(curves)))
sweep <- rbindlist(lapply(sample_rows, function(rn) as.data.table(sweep_breakpoint(curves[[rn]][[CURVE_NAMES[["sup_cal"]]]]))[, row := rn]))
fwrite(sweep, out_file("wt", "width_sweep.csv"))
