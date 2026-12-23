# ---- Hour index ----
check_hour_table <- function(x) {
  n <- x[, .N, by = Year]
  bad <- n[N != 8760]
  stop_if_not(nrow(bad) == 0,
              "Hour table must have 8760 rows per year; found: ",
              paste(bad$Year, bad$N, sep = "=", collapse = ", "))
  dup <- x[, .N, by = .(OPR_DT, OPR_HR)][N > 1]
  if (nrow(dup)) warning(nrow(dup), " duplicated OPR_DT/OPR_HR rows in the net load file", call. = FALSE)
  invisible(TRUE)
}

check_8760 <- function(v, label) {
  stop_if_not(length(v) == 8760, label, " has ", length(v), " hours (expected 8760)")
  invisible(TRUE)
}

# ---- Raw inputs ----
check_lmp_table <- function(lmps) {
  stop_if_not(!anyNA(lmps$OPR_DT), "LMP table has unparsed OPR_DT values (check the LMPs21to23.csv layout)")
  stop_if_not(all(lmps$OPR_HR %in% 1:25), "LMP table has OPR_HR values outside 1-25 ",
              "(the LMPs21to23.csv columns may be in a different order than LMPs23on.csv)")
  stop_if_not(all(c("NODE_ID", "total") %in% names(lmps)), "LMP table is missing NODE_ID or total")
  nodes <- lmps[NODE_ID %in% DLAP_NODES, .N, by = .(NODE_ID, OPR_DT)][!N %in% 23:25]
  if (nrow(nodes)) warning(nrow(nodes), " DLAP node-days do not have 23-25 hours, e.g. ",
                           nodes$NODE_ID[1], " ", nodes$OPR_DT[1], " (", nodes$N[1], " rows)", call. = FALSE)
  invisible(TRUE)
}

check_acc_timestamps <- function(ts, label) {
  stop_if_not(length(ts) == 8760, label, ": expected 8760 timestamps in the ACC sheet, found ", length(ts))
  first <- format(ts[1], "%Y-%m-%d %H:%M")
  if (first != "2018-01-01 00:00") {
    warning(label, ": the first ACC timestamp is ", first, ", not 2018-01-01 00:00. ",
            "The hours are being mapped as hour-beginning; check the hour convention of the ACC sheets.", call. = FALSE)
  }
  invisible(TRUE)
}

# ---- Allocation factors ----
check_weights_sum_to_one <- function(w, label, tol = 1e-6) {
  cols <- setdiff(names(w), c("hr_yr", "hour_of_year", "DATE", "Hour"))
  sums <- vapply(cols, function(cl) sum(w[[cl]], na.rm = TRUE), numeric(1))
  off  <- sums[abs(sums - 1) > tol]
  stop_if_not(length(off) == 0, label, " columns do not sum to 1: ",
              paste(names(off), round(off, 6), sep = "=", collapse = ", "))
  stop_if_not(all(unlist(w[, ..cols]) >= 0, na.rm = TRUE), label, " has negative weights")
  invisible(TRUE)
}

# ---- ACC extraction ----
check_acc_block <- function(mat, run_name) {
  stop_if_not(ncol(mat) == length(ACC_COMPONENTS) * length(YEARS_AC),
              run_name, ": ACC output block has ", ncol(mat), " columns after dropping labels; expected ",
              length(ACC_COMPONENTS) * length(YEARS_AC), ". The Detailed Output layout changed.")
  stop_if_not(nrow(mat) == 8760, run_name, ": ACC output block has ", nrow(mat), " rows; expected 8760")
  invisible(TRUE)
}

check_acc_run_status <- function(scenario) {
  s <- fread(file.path(acc_scenario_dir(scenario), "run_status.csv"))
  bad <- s[layouts_agree != "yes"]
  stop_if_not(nrow(bad) == 0, scenario, ": the Detailed Output block positions (ACC_RUN$block_*) disagree with ",
              "the rule that drops label columns (containing '$') in ", nrow(bad), " runs (e.g. ", bad$run_name[1],
              ", ", bad$label_rule_rows[1], " rows x ", bad$label_rule_cols[1], " cols). Open the workbook and check the layout.")
  invisible(TRUE)
}

check_ghg_multipliers <- function(scenarios = ACC_SCENARIOS) {
  g <- lapply(scenarios, read_ghg_multipliers)
  for (k in seq_along(g)[-1]) {
    stop_if_not(isTRUE(all.equal(g[[1]], g[[k]])), "Emissions!", ACC_RUN$ghg_check_range,
                " differs between the ", scenarios[1], " and ", scenarios[k], " workbooks")
  }
  if (!is.null(EXPECTED_GHG_MULTIPLIERS)) {
    stop_if_not(isTRUE(all.equal(unname(g[[1]]), unname(EXPECTED_GHG_MULTIPLIERS), tolerance = 1e-6)),
                "Emissions!", ACC_RUN$ghg_check_range, " does not match EXPECTED_GHG_MULTIPLIERS: ",
                paste(round(g[[1]], 4), collapse = ", "))
  }
  invisible(g[[1]])
}

# ---- Peak hours ----
check_ranking_inputs <- function(rk) {
  miss <- rk[, .(net = sum(is.na(net)), gross = sum(is.na(gross)), price = sum(is.na(price)))]
  if (any(unlist(miss) > 0)) {
    warning("Missing values in the ranking table (NA sorts first and would take rank 1): ",
            paste(names(miss), unlist(miss), sep = "=", collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

check_peak_hours <- function(ph) {
  ranked <- ph[Definition != "emergency", .N, by = .(Definition, Year)]
  bad <- ranked[N != N_PEAK]
  stop_if_not(nrow(bad) == 0, "Rank-based definitions must have ", N_PEAK, " hours per year")
  stop_if_not(all(c("OPR_DT", "OPR_HR") %in% names(ph)), "peak_hours is missing OPR_DT / OPR_HR")
  invisible(TRUE)
}

check_wt_hours_match_ranking <- function(wt_hours, hour_table) {
  chk <- merge(wt_hours[, .(row_num, Year, hr_yr, net_joined = net)],
               hour_table[, .(Year, hr_yr, net_ranked = net)],
               by = c("Year", "hr_yr"), all.x = TRUE)
  chk[, mismatch := is.na(net_joined) | abs(net_joined - net_ranked) > 1e-6]
  bad <- chk[mismatch == TRUE, .N, by = Year]
  if (nrow(bad)) {
    warning("Wealth transfer hours do not match the ranked net-load hours in: ",
            paste(bad$Year, bad$N, sep = " (", collapse = " hours), "), " hours). ",
            "Check that wt_hours.csv was made from the current hour_table.csv (rerun stages 02 and 07).", call. = FALSE)
  }
  invisible(chk)
}

check_no_missing <- function(dt, cols, label) {
  miss <- dt[, lapply(.SD, function(z) sum(is.na(z))), .SDcols = cols]
  stop_if_not(all(unlist(miss) == 0), label, " has missing values in: ",
              paste(names(miss)[unlist(miss) > 0], collapse = ", "))
  invisible(TRUE)
}

check_bid_files <- function(dates) {
  f <- vapply(dates, function(d) bid_file_path(d), character(1))
  missing <- unique(f[!file.exists(f)])
  stop_if_not(length(missing) == 0, length(missing), " DAM bid files are missing, e.g. ",
              paste(head(basename(missing), 5), collapse = ", "))
  invisible(TRUE)
}
