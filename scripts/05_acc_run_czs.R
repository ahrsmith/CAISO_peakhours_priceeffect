source("R/setup.R")

# ---- Climate zone loop ----
for (s in ACC_SCENARIOS) run_acc_czs(s)

# ---- GHG adder multipliers (Emissions sheet) ----
ghg <- check_ghg_multipliers()
fwrite(data.table(Year = names(ghg), multiplier = unname(ghg)), out_file("tables", "acc_ghg_multipliers.csv"))
