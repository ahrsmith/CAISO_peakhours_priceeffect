# ---- Ranking table ----
smec_by_position <- function(smec) {
  s <- copy(smec)
  setorder(s, OPR_DT, OPR_HR)
  s[, hr_yr := seq_len(.N), by = Year]
  n <- s[, .N, by = Year][N != 8760]
  stop_if_not(nrow(n) == 0, "SMEC does not have 8760 hours in: ", paste(n$Year, n$N, sep = "=", collapse = ", "))
  s[, .(Year, hr_yr, price = smec)]
}

build_ranking_table <- function(hour_table, smec) {
  rk <- merge(hour_table[, .(Year, hr_yr, OPR_DT, OPR_HR, net, gross = use_MW)],
              smec_by_position(smec), by = c("Year", "hr_yr"))
  rk[is.na(net), net := 0]
  check_ranking_inputs(rk)
  setorder(rk, hr_yr, Year)
  setorder(rk, Year, -price)
  rk[, price_rank := seq_len(.N), by = Year]
  setorder(rk, Year, -net)
  rk[, net_rank := seq_len(.N), by = Year]
  setorder(rk, Year, -gross)
  rk[, gross_rank := seq_len(.N), by = Year]
  setorder(rk, Year, hr_yr)
  rk[]
}

# ---- Emergency events (CAISO EEA / Flex Alert hours) ----
read_emergency_events <- function() {
  e <- fread(raw_path("emergencies"))
  e[, start := parse_date_time(start_datetime, orders = "mdy HM", tz = TZ_LOCAL)]
  e[, end := parse_date_time(end_datetime, orders = "mdy HM", tz = TZ_LOCAL)]
  if (anyNA(e$start) || anyNA(e$end)) warning("Some emergency timestamps failed to parse", call. = FALSE)
  e[]
}

emergency_event_hours <- function(events) {
  events[, {
    h_start <- floor_date(start, "hour")
    h_end <- floor_date(end - seconds(1), "hour")
    if (h_end < h_start) h_end <- h_start
    .(hour_dt = seq(h_start, h_end, by = "hour"))
  }, by = .(event_type, start, end)]
}

index_emergency_hours <- function(event_hours, hour_table) {
  x <- copy(event_hours)
  x[, Year := year(hour_dt)]
  x[, `:=`(OPR_DT = as.IDate(format(hour_dt, "%Y-%m-%d")), OPR_HR = as.integer(hour(hour_dt) + 1L))]
  x <- merge(x, hour_table[, .(OPR_DT, OPR_HR, hr_yr)], by = c("OPR_DT", "OPR_HR"), all.x = TRUE)
  dropped <- x[is.na(hr_yr) & Year %in% YEARS_AC, .N]
  if (dropped > 0) message(dropped, " emergency hours have no match in the hour index (e.g. Feb 29) and are dropped")
  x <- x[!is.na(hr_yr)]
  x[Year %in% YEARS_AC]
}

emergency_counts <- function(indexed) {
  cnt <- indexed[, .N, by = .(Year, event_type)]
  cnt[, event_type := fifelse(event_type %in% names(EMERGENCY_EVENT_LABELS),
                              EMERGENCY_EVENT_LABELS[event_type], event_type)]
  out <- dcast(cnt, Year ~ event_type, value.var = "N", fill = 0)
  out <- merge(data.table(Year = YEARS_AC), out, by = "Year", all.x = TRUE)
  setnafill(out, fill = 0, cols = setdiff(names(out), "Year"))
  out[]
}

# ---- Peak hour table ----
peak_hour_table <- function(rk, emergency_indexed) {
  ranked <- rbindlist(list(
    rk[gross_rank <= N_PEAK, .(Year, hr_yr, Definition = "gross_load", Rank = gross_rank)],
    rk[net_rank <= N_PEAK, .(Year, hr_yr, Definition = "net_load", Rank = net_rank)],
    rk[price_rank <= N_PEAK, .(Year, hr_yr, Definition = "price", Rank = price_rank)]
  ))
  emg <- unique(emergency_indexed[, .(Year, hr_yr)])
  emg[, `:=`(Definition = "emergency", Rank = NA_integer_)]
  ph <- rbind(ranked, emg, use.names = TRUE)
  ph <- ph[Year %in% YEARS_AC]
  setorder(ph, Definition, Year, Rank, hr_yr, na.last = TRUE)
  ph[, ord := .I]
  ph <- merge(ph, rk[, .(Year, hr_yr, OPR_DT, OPR_HR, net, gross, price)], by = c("Year", "hr_yr"), all.x = TRUE)
  setorder(ph, ord)
  ph[, ord := NULL]
  check_peak_hours(ph)
  ph[]
}

definition_hours <- function(ph, definition, year, n = N_PEAK) {
  d <- ph[Definition == definition & Year == year]
  if (definition == "emergency") {
    setorder(d, hr_yr)
    return(d$hr_yr)
  }
  setorder(d, Rank)
  head(d$hr_yr, n)
}

# ---- Overlap between definitions (Figure 6) ----
overlap_summary <- function(ph) {
  metrics <- c("emergency", "gross_load", "net_load", "price")
  pairs <- expand.grid(m1 = metrics, m2 = metrics, stringsAsFactors = FALSE)
  pairs <- pairs[pairs$m1 != pairs$m2, ]
  years <- unique(ph$Year)
  rbindlist(lapply(years, function(yr) {
    y <- ph[Year == yr]
    rbindlist(lapply(seq_len(nrow(pairs)), function(i) {
      data.table(Year = yr, Metric1 = pairs$m1[i], Metric2 = pairs$m2[i],
                 Overlap = length(intersect(y[Definition == pairs$m1[i], hr_yr], y[Definition == pairs$m2[i], hr_yr])))
    }))
  }))
}

overlap_extremes <- function(ov, which = c("greatest", "lowest")) {
  which <- match.arg(which)
  pick <- if (which == "greatest") which.max else which.min
  ov[, .SD[pick(Overlap)], by = .(Metric1, Metric2)]
}

# ---- Net load vs price breakpoint (Section 3.1) ----
breakpoint_sample <- function(rk) {
  x <- rk[net_rank <= BREAKPOINT_TOP_N]
  x[!(Year == BREAKPOINT_EXCLUDE_YEAR & month(OPR_DT) == BREAKPOINT_EXCLUDE_MONTH)]
}

fit_price_breakpoint <- function(rk) {
  d <- breakpoint_sample(rk)
  lin <- lm(price ~ net, data = d)
  set.seed(SEED)
  sg <- segmented::segmented(lin, seg.Z = ~net)
  data.table(psi = sg$psi[1, "Est."], psi_se = sg$psi[1, ncol(sg$psi)], n_hours = nrow(d))
}

hours_above_thresholds <- function(rk) {
  rbindlist(lapply(NET_LOAD_THRESHOLDS, function(th) rk[, .(threshold_MW = th, hours_at_or_above = sum(net >= th)), by = Year]))
}
