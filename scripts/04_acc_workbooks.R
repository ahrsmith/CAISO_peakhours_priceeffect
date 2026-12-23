source("R/setup.R")

# ---- One workbook per scenario (base = 500 h, gen250, gen750) ----
for (s in ACC_SCENARIOS) build_acc_workbook(s)
