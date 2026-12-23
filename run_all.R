if (!file.exists("config.R")) stop("Run this from the folder that holds config.R (open peakhours.Rproj first).", call. = FALSE)
# ---- Stages ----
STAGES <- c(
  "01_download_oasis" = FALSE,
  "02_peak_hours"     = TRUE,
  "03_acc_inputs"     = TRUE,
  "04_acc_workbooks"  = TRUE,
  "05_acc_run_czs"    = TRUE,
  "06_avoided_cost"   = TRUE,
  "07_wt_hours"       = TRUE,
  "08_bid_curves"     = TRUE,
  "09_slopes"         = TRUE,
  "10_wt_summary"     = TRUE,
  "11_numbers"        = TRUE,
  "12_plots"          = TRUE
)

# ---- Run ----
for (stage in names(STAGES)[STAGES]) {
  message("\n==== ", stage, " ====")
  t0 <- Sys.time()
  source(file.path("scripts", paste0(stage, ".R")), local = new.env())
  message("==== ", stage, " finished in ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
}
