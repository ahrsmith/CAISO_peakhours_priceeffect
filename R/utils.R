# ---- Paths ----
raw_path <- function(key) {
  p <- RAW[[key]]
  if (is.null(p)) stop("RAW$", key, " is not set in config.R or config_local.R", call. = FALSE)
  is_abs <- grepl("^(/|[A-Za-z]:)", p)
  p[!is_abs] <- file.path(DATA_DIR, p[!is_abs])
  p
}

out_dir <- function(key) {
  sub <- DIRS[[key]]
  if (is.null(sub)) stop("DIRS$", key, " is not set in config.R", call. = FALSE)
  p <- file.path(OUTPUT_DIR, sub)
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
  p
}

out_file <- function(key, name) file.path(out_dir(key), name)

# ---- Logging ----
log_step <- function(...) message(format(Sys.time(), "%H:%M:%S"), " | ", ...)

stop_if_not <- function(cond, ...) {
  if (!isTRUE(cond)) stop(..., call. = FALSE)
  invisible(TRUE)
}

# ---- Calendar helpers ----
drop_feb29 <- function(dt, col = "OPR_DT") {
  d <- as.IDate(dt[[col]])
  dt[!(month(d) == 2L & mday(d) == 29L)]
}

# ---- Net load and the hour index ----
read_netload <- function() {
  nl <- fread(raw_path("netload"))
  nl[, OPR_DT := as.IDate(OPR_DT)]
  nl[, OPR_HR := as.integer(OPR_HR)]
  nl[]
}

add_missing_load_hours <- function(nl, value_cols, fill_value) {
  miss <- as.data.table(MISSING_LOAD_HOURS)
  miss[, OPR_DT := as.IDate(OPR_DT)]
  miss[, OPR_HR := as.integer(OPR_HR)]
  for (v in value_cols) miss[, (v) := as.numeric(fill_value)]
  rbind(nl, miss, fill = TRUE)
}

build_hour_table <- function(nl = read_netload()) {
  x <- copy(nl)
  x[, Year := year(OPR_DT)]
  x <- add_missing_load_hours(x, c("use_MW", "rens_MW", "net"), 0)
  x[is.na(Year), Year := year(OPR_DT)]
  x <- drop_feb29(x)
  x <- x[Year %in% YEARS_AC]
  setorder(x, OPR_DT, OPR_HR)
  x[, hr_yr := seq_len(.N), by = Year]
  check_hour_table(x)
  x[]
}

wide_by_year <- function(hour_table, value_col) {
  w <- dcast(hour_table, hr_yr ~ Year, value.var = value_col)
  setcolorder(w, c("hr_yr", as.character(YEARS_AC)))
  w[]
}

# ---- Converting hour-of-year to clock time ----
hours_from_lookup <- function(opr_dt, opr_hr) {
  start <- ymd_h(paste(as.Date(opr_dt), opr_hr - 1), tz = TZ_LOCAL)
  data.table(start_time = start,
             end_time   = start + dhours(1),
             OPR_DT     = as.IDate(opr_dt),
             OPR_HR     = as.integer(opr_hr))
}

# ---- Small numeric helpers ----
weighted_quantile <- function(x, w, probs) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  x <- x[ok]
  w <- w[ok]
  if (length(x) == 0) return(rep(NA_real_, length(probs)))
  o  <- order(x)
  x  <- x[o]
  w  <- w[o]
  cw <- cumsum(w) / sum(w)
  approx(cw, x, xout = probs, rule = 2, ties = "ordered")$y
}

wt_clock_hours <- function(wt, hour_table) {
  m <- merge(wt[, .(row_num, Year, hr_yr)], hour_table[, .(Year, hr_yr, OPR_DT, OPR_HR)],
             by = c("Year", "hr_yr"), all.x = TRUE)
  setorder(m, row_num)
  stop_if_not(!anyNA(m$OPR_DT), "Some peak hours have no OPR_DT / OPR_HR in the hour index")
  cbind(wt, hours_from_lookup(m$OPR_DT, m$OPR_HR))
}
