# ---- Energy: DLAP LMPs ----
read_lmps_combined <- function() {
  lmp1 <- fread(raw_path("lmp_2023on"))
  lmp2_raw <- withCallingHandlers(fread(raw_path("lmp_2021_2023")), warning = function(w) {
    if (grepl("column names but the data has", conditionMessage(w))) invokeRestart("muffleWarning")
  })
  lmp2 <- as.data.table(data.table::transpose(lmp2_raw))
  lmp3 <- fread(raw_path("lmp_2019_2020"))

  lmp2[, GHG_col := 0]
  last4 <- tail(names(lmp2), 4)
  lmp2[, (last4) := lapply(.SD, as.numeric), .SDcols = last4]
  lmp2[, row_sum := rowSums(.SD, na.rm = TRUE), .SDcols = last4]
  stop_if_not(ncol(lmp2) == ncol(lmp1),
              "LMPs21to23.csv has ", ncol(lmp2), " columns after transposing; expected ", ncol(lmp1))
  setnames(lmp2, names(lmp1))

  set(lmp1, j = 3:4, value = NULL)
  set(lmp2, j = 3:4, value = NULL)
  set(lmp3, j = 3:4, value = NULL)

  numeric_cols <- names(lmp2)[-c(1, 3)]
  lmp2[, (numeric_cols) := lapply(.SD, as.numeric), .SDcols = numeric_cols]
  lmp1[, (numeric_cols) := lapply(.SD, as.numeric), .SDcols = numeric_cols]
  lmp2[, OPR_DT := as.IDate(as.character(OPR_DT), format = "%Y-%m-%d")]
  lmp1[, OPR_DT := as.IDate(OPR_DT)]
  lmp3[, OPR_DT := as.IDate(OPR_DT)]

  out <- rbind(lmp1, lmp2, lmp3, fill = TRUE)
  check_lmp_table(out)
  out[]
}

##No DLAP LMPs were available for 3–5 April 2025; these 72 hours were set to $0/MWh. None is a peak hour under any definition. 
lmps_with_gap_fill <- function(lmps) {
  price_cols <- names(lmps)[-(1:3)]
  fills <- lapply(seq_len(nrow(LMP_GAP_FILL)), function(i) {
    f <- lmps[OPR_DT == as.IDate(LMP_GAP_FILL$source[i])]
    stop_if_not(nrow(f) > 0, "LMP gap-fill source day ", LMP_GAP_FILL$source[i], " is not in the LMP files")
    f[, (price_cols) := 0]
    f[, OPR_DT := as.IDate(LMP_GAP_FILL$target[i])]
    f
  })
  full <- rbind(lmps, rbindlist(fills))
  full[, Year := year(OPR_DT)]
  full <- full[Year %in% YEARS_AC]
  full <- drop_feb29(full)
  setorder(full, OPR_DT, OPR_HR)
  full[]
}

energy_wide_for_node <- function(full, node) {
  cols <- lapply(YEARS_AC, function(y) {
    v <- full[NODE_ID == node & Year == y, total]
    check_8760(v, paste0("LMP ", node, " ", y))
    v
  })
  names(cols) <- as.character(YEARS_AC)
  as.data.table(cols)
}

smec_hourly <- function(full) {
  energy_col <- grep("^Energy", names(full), value = TRUE)[1]
  smec <- unique(full[, .(OPR_DT, OPR_HR, Year, smec = get(energy_col))], by = c("OPR_DT", "OPR_HR"))
  setorder(smec, OPR_DT, OPR_HR)
  smec[]
}

# ---- Emissions: marginal emissions (WattTime SGIP signal) ----
read_moer_zip <- function(zip_path) {
  keep_years <- (min(YEARS_AC) - 1):(max(YEARS_AC) + 1)
  files <- unzip(zip_path, list = TRUE)$Name
  tmp_dir <- file.path(tempdir(), "moer")
  hourly <- rbindlist(lapply(files, function(f) {
    tmp <- unzip(zip_path, files = f, exdir = tmp_dir)
    dt <- fread(tmp, colClasses = list(character = "timestamp"))
    unlink(tmp)
    setnames(dt, "MOER version 2.0", "moer")
    stop_if_not(all(grepl("(\\+00:00|Z)$", dt$timestamp)), basename(f), " has timestamps that are not UTC (+00:00); ",
                "read_moer_zip() assumes UTC")
    dt[, hr_timestamp := floor_date(as.POSIXct(timestamp, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"), "hour")]
    stop_if_not(!anyNA(dt$hr_timestamp), basename(f), " has timestamps that could not be read")
    dt[, moer := as.numeric(moer)]
    dt[, .(avg_moer = mean(moer, na.rm = TRUE)), by = hr_timestamp][year(hr_timestamp) %in% keep_years]
  }))
  setorder(hourly, hr_timestamp)
  hourly <- unique(hourly, by = "hr_timestamp")
  moer_utc_to_pst(hourly)
}

moer_utc_to_pst <- function(hourly) {
  x <- copy(hourly)
  x[, hr_timestamp := with_tz(hr_timestamp, "Etc/GMT+8")]
  grid <- data.table(hr_timestamp = seq(as.POSIXct(paste0(min(YEARS_AC), "-01-01 00:00"), tz = "Etc/GMT+8"),
                                        as.POSIXct(paste0(max(YEARS_AC), "-12-31 23:00"), tz = "Etc/GMT+8"),
                                        by = "hour"))
  x <- x[grid, on = "hr_timestamp"]
  n_missing <- x[is.na(avg_moer), .N]
  for (k in seq_len(7)) {
    if (!anyNA(x$avg_moer)) break
    x[, prev := shift(avg_moer, 24L)]
    x[is.na(avg_moer), avg_moer := prev]
    x[, prev := NULL]
  }
  if (n_missing > 0) {
    message(n_missing, " MOER hours had no reading in Pacific Standard Time and took the same hour of an earlier day")
  }
  x[]
}

moer_wide <- function(hourly) {
  x <- copy(hourly)
  x[, `:=`(Year = year(hr_timestamp), MDH = format(hr_timestamp, "%m-%d %H"))]
  x <- x[format(hr_timestamp, "%m-%d") != "02-29"]
  w <- dcast(x, MDH ~ Year, value.var = "avg_moer")
  setorder(w, MDH)
  stop_if_not(nrow(w) == 8760, "MOER table has ", nrow(w), " hours (expected 8760)")
  miss <- w[, lapply(.SD, function(z) sum(is.na(z))), .SDcols = -"MDH"]
  if (any(unlist(miss) > 0)) {
    warning("MOER hours missing by year: ", paste(names(miss), unlist(miss), sep = "=", collapse = ", "),
            call. = FALSE)
  }
  w[]
}

# ---- Emissions: cap-and-trade allowance price (CARB) ----
read_cat_prices <- function() {
  cat_raw <- fread(raw_path("cat_prices"))
  cat_raw[, year := substr(`Quarter Year`, nchar(`Quarter Year`) - 3, nchar(`Quarter Year`))]
  cat_raw[, price := as.numeric(gsub("[\\$,]", "", `Current Auction Settlement Price`))]
  annual <- cat_raw[, .(average = mean(price, na.rm = TRUE)), by = year]
  out <- dcast(annual, . ~ year, value.var = "average")[, as.character(YEARS_AC), with = FALSE]
  check_no_missing(out, names(out), "Cap-and-trade price")
  out[]
}

# ---- Generation capacity: RA prices ----
read_ra_prices <- function() {
  out <- lapply(RA_FILE_YEARS, function(yr) {
    dt <- fread(file.path(raw_path("ra_price_dir"), paste0(yr, "_systemRA_prices.csv")))
    num_cols <- names(dt)[-1]
    dt[, (num_cols) := lapply(.SD, function(z) if (is.numeric(z)) z else suppressWarnings(parse_number(z))), .SDcols = num_cols]
    dt[, Month := trimws(as.character(Month))]
    compute_annual <- yr < 2023 || OPTIONS$ra_2023_annual == "computed"
    if (compute_annual) {
      w <- dt$`Percentage of Total Capacity in Data Set`[1:12] / 100
      set(dt, i = 13L, j = "Weighted Average Price ($/kW-month)",
          value = sum(dt$`Weighted Average Price ($/kW-month)`[1:12] * w, na.rm = TRUE))
      set(dt, i = 13L, j = "85th Percentile ($/kW-month)",
          value = sum(dt$`85th Percentile ($/kW-month)`[1:12] * w, na.rm = TRUE))
      set(dt, i = 13L, j = "Month", value = "Annual Weighted")
    }
    dt
  })
  names(out) <- as.character(RA_FILE_YEARS)
  out
}

ra_annual_summary <- function(ra) {
  from_reports <- rbindlist(lapply(names(ra), function(yr) {
    data.table(Year = as.integer(yr),
               Annual_Wtd_Avg_Price = ra[[yr]]$`Weighted Average Price ($/kW-month)`[13] * 12,
               Annual_P85_Price     = ra[[yr]]$`85th Percentile ($/kW-month)`[13] * 12)
  }))
  from_mpb <- data.table(Year = as.integer(names(RA_MPB)), Annual_Wtd_Avg_Price = unname(RA_MPB) * 12,
                         Annual_P85_Price = NA_real_)
  out <- rbind(from_reports, from_mpb)
  stop_if_not(setequal(out$Year, YEARS_AC), "RA price years do not cover YEARS_AC")
  setorder(out, Year)
  out[]
}

ra_price_row <- function(summary) {
  out <- as.data.table(as.list(setNames(summary$Annual_Wtd_Avg_Price, summary$Year)))
  out[, as.character(YEARS_AC), with = FALSE]
}

# ---- Peak capacity allocation factors (Equation 2) ----
exceedance_weights <- function(load, n_threshold) {
  t_q <- sort(load, decreasing = TRUE)[n_threshold]
  exceed <- pmax(0, load - t_q)
  exceed / sum(exceed, na.rm = TRUE)
}

gen_pcaf <- function(hour_table_sorted, n_threshold) {
  x <- copy(hour_table_sorted)
  setorder(x, Year, OPR_DT, OPR_HR)
  x[, hr := seq_len(.N), by = Year]
  x[, weight := {
    t_q <- sort(net, decreasing = TRUE)[n_threshold]
    e <- pmax(0, net - t_q)
    e[is.na(e)] <- 0
    e / sum(e)
  }, by = Year]
  w <- dcast(x, hr ~ Year, value.var = "weight", fill = 0)
  setnames(w, "hr", "hour_of_year")
  check_weights_sum_to_one(w, paste0("Generation PCAF (N = ", n_threshold, ")"))
  w[]
}

read_tac_loads <- function() {
  tac <- fread(raw_path("tac_load"))
  tac[, OPR_DT := as.IDate(OPR_DT)]
  tac[, OPR_HR := as.integer(OPR_HR)]
  tac <- drop_feb29(tac)
  miss <- CJ(TAC_AREA_NAME = unique(tac$TAC_AREA_NAME), k = seq_len(nrow(MISSING_LOAD_HOURS)))
  miss[, `:=`(OPR_DT = as.IDate(MISSING_LOAD_HOURS$OPR_DT[k]), OPR_HR = as.integer(MISSING_LOAD_HOURS$OPR_HR[k]),
              MW = NA_real_)]
  miss[, k := NULL]
  tac <- rbind(tac, miss, fill = TRUE)
  setorder(tac, TAC_AREA_NAME, OPR_DT, OPR_HR)
  tac[, Year := year(OPR_DT)]
  tac[Year %in% YEARS_AC]
}

trans_pcaf <- function(tac, tac_area) {
  x <- tac[TAC_AREA_NAME == tac_area]
  n <- x[, .N, by = Year][N != 8760]
  stop_if_not(nrow(n) == 0, tac_area, " load does not have 8760 hours in: ",
              paste(n$Year, n$N, sep = "=", collapse = ", "))
  x[, hour_of_year := seq_len(.N), by = Year]
  x[, weight := exceedance_weights(MW, TRANS_THRESHOLD), by = Year]
  w <- dcast(x, hour_of_year ~ Year, value.var = "weight", fill = 0)
  check_weights_sum_to_one(w, paste0("Transmission PCAF ", tac_area))
  w[]
}

trans_block <- function(tac) {
  blocks <- lapply(TAC_AREAS, function(a) trans_pcaf(tac, a)[, -1])
  do.call(cbind, unname(blocks))
}

# ---- Distribution capacity: temperature-remapped PCAFs ----
read_station_daily <- function(station) {
  files <- list.files(file.path(raw_path("weather_dir"), station), pattern = "\\.csv$", full.names = TRUE)
  stop_if_not(length(files) > 0, "No weather files for station '", station, "'")
  daily <- rbindlist(lapply(files, function(f) {
    dt <- fread(f, select = c("DATE", "REPORT_TYPE", "DailyAverageDryBulbTemperature", "HourlyDryBulbTemperature"),
                colClasses = c(DailyAverageDryBulbTemperature = "character", HourlyDryBulbTemperature = "character"))
    dt[, DATE_ONLY := as.IDate(DATE)]
    dt[, DailyNum := suppressWarnings(as.numeric(DailyAverageDryBulbTemperature))]
    dt[, HourlyNum := suppressWarnings(as.numeric(HourlyDryBulbTemperature))]
    dt[, {
      sod <- DailyNum[REPORT_TYPE == "SOD" & !is.na(DailyNum)]
      .(Temp = if (length(sod) > 0) sod[1] else mean(HourlyNum, na.rm = TRUE))
    }, by = .(DATE = DATE_ONLY)]
  }))
  dup <- daily[, .N, by = DATE][N > 1]
  stop_if_not(nrow(dup) == 0, "Station '", station, "' has ", nrow(dup),
              " dates that appear in more than one file (e.g. ", dup$DATE[1], ")")
  daily[]
}

season_of <- function(m) {
  fifelse(m %in% SUMMER_MONTHS, "Summer", fifelse(m %in% WINTER_MONTHS, "Winter", "Spring_Fall"))
}

day_type_holidays <- function(dates) {
  hol <- as.IDate(timeDate::holidayNYSE(year = unique(year(dates))))
  fifelse(wday(dates) %in% c(1, 7) | as.IDate(dates) %in% hol, "Weekend/Holiday", "Weekday")
}

build_temperature_tables <- function() {
  stations <- unique(WEATHER_STATION)
  station_daily <- setNames(lapply(stations, read_station_daily), stations)

  target <- data.table(DATE = seq(as.IDate(paste0(min(YEARS_AC), "-01-01")),
                                  as.IDate(paste0(max(YEARS_AC), "-12-31")), by = "day"))
  source <- data.table(DATE = do.call(c, lapply(1:12, function(m) {
    start <- as.IDate(sprintf("%d-%02d-01", TMY_SOURCE_YEAR[m], m))
    seq(start, as.IDate(ceiling_date(start, "month") - days(1)), by = "day")
  })))
  for (z in DIST_ZONES) {
    d <- station_daily[[WEATHER_STATION[[z]]]]
    target[d, on = "DATE", (z) := i.Temp]
    source[d, on = "DATE", (z) := i.Temp]
  }
  target <- drop_feb29(target, "DATE")
  source <- drop_feb29(source, "DATE")
  source[, DATE := as.IDate(sprintf("2018-%02d-%02d", month(DATE), mday(DATE)))]
  setorder(source, DATE)

  raw_long <- melt(target, id.vars = "DATE", variable.name = "CZ", value.name = "Temp")
  raw_long[, `:=`(Year = year(DATE), Season = season_of(month(DATE)))]
  missing_raw <- raw_long[, .(days = .N, missing_raw = sum(is.na(Temp))), by = .(CZ, Year, Season)]

  target[, (DIST_ZONES) := lapply(.SD, function(x) zoo::na.approx(x, na.rm = FALSE)), .SDcols = DIST_ZONES]
  source[, (DIST_ZONES) := lapply(.SD, function(x) {
    x <- zoo::na.locf(x, na.rm = FALSE, fromLast = TRUE)
    x <- zoo::na.locf(x, na.rm = FALSE)
    zoo::na.approx(x, na.rm = FALSE)
  }), .SDcols = DIST_ZONES]

  after_long <- melt(target, id.vars = "DATE", variable.name = "CZ", value.name = "Temp")
  after_long[, `:=`(Year = year(DATE), Season = season_of(month(DATE)))]
  missing_after <- after_long[, .(missing_after_interp = sum(is.na(Temp))), by = .(CZ, Year, Season)]
  missing <- merge(missing_raw, missing_after, by = c("CZ", "Year", "Season"))
  missing[, pct_missing_raw := 100 * missing_raw / days]

  list(target = target, source = source, missing = missing[])
}

read_acc_dist_pcaf_2018 <- function() {
  r <- ACC_ORIGINAL_RANGES$dist_pcaf
  a <- as.data.table(read_excel(raw_path("acc_original"), sheet = r$sheet, range = r$range))
  ts_col <- names(a)[1]
  a[, ts := round_date(get(ts_col), "hour")]
  check_acc_timestamps(a$ts, "Distribution PCAFs")
  cz_cols <- grep("CZ", names(a), value = TRUE)
  stop_if_not(length(cz_cols) == length(DIST_ZONES),
              "Found ", length(cz_cols), " CZ columns in the ACC Distribution sheet; expected ", length(DIST_ZONES))
  out <- a[, c(list(Month = month(ts), Day = mday(ts), Hour = hour(ts)), .SD), .SDcols = cz_cols]
  setnames(out, cz_cols, DIST_ZONES)
  out[]
}

dist_pcaf_for_year <- function(target_year, temps, alloc_2018) {
  rank_days <- function(wide) {
    long <- melt(wide, id.vars = "DATE", variable.name = "CZ", value.name = "Temp")
    long[, `:=`(Season = season_of(month(DATE)), Year = year(DATE), DayType = day_type_holidays(DATE))]
    long[, TempRank := frank(-Temp, ties.method = "first"), by = .(Year, CZ, DayType, Season)]
    long[]
  }
  target_long <- rank_days(temps$target)
  source_long <- rank_days(temps$source)

  alloc_long <- melt(alloc_2018, id.vars = c("Month", "Day", "Hour"), variable.name = "CZ", value.name = "AllocFactor")
  alloc_long[, DATE := as.IDate(sprintf("2018-%02d-%02d", Month, Day))]
  source_ranked <- merge(alloc_long, source_long[, .(DATE, CZ, DayType, Season, TempRank)], by = c("DATE", "CZ"))

  tw <- target_long[Year == target_year, .(DATE, CZ, DayType, Season, TempRank)]
  mapped <- merge(tw[, .(Hour = 0:23), by = .(DATE, CZ, DayType, Season, TempRank)],
                  source_ranked[, .(CZ, DayType, Season, TempRank, Hour, AllocFactor)],
                  by = c("CZ", "DayType", "Season", "TempRank", "Hour"), all.x = TRUE)
  mapped[, AllocFactor := as.numeric(as.character(AllocFactor))]
  setorder(mapped, CZ, DayType, Season, Hour, TempRank)
  mapped[, AllocFactor := nafill(AllocFactor, type = "locf"), by = .(CZ, DayType, Season, Hour)]

  wide <- dcast(mapped, DATE + Hour ~ CZ, value.var = "AllocFactor")
  setcolorder(wide, c("DATE", "Hour", DIST_ZONES))
  wide[, (DIST_ZONES) := lapply(.SD, function(x) {
    s <- sum(x, na.rm = TRUE)
    if (s == 0) x else x / s
  }), .SDcols = DIST_ZONES]
  stop_if_not(nrow(wide) == 8760, "Distribution PCAF ", target_year, " has ", nrow(wide), " rows")
  wide[]
}

# ---- Losses: 2018 ACC loss factors mapped to each year by day type ----
read_acc_losses_2018 <- function() {
  r <- ACC_ORIGINAL_RANGES$losses
  l <- as.data.table(read_excel(raw_path("acc_original"), sheet = r$sheet, range = r$range))
  ts_col <- names(l)[1]
  l[, ts := ceiling_date(get(ts_col), unit = "hour")]
  check_acc_timestamps(l$ts, "Losses")
  l[, `:=`(date_2018 = as.Date(ts), Hour = hour(ts))]
  l[, day_type := fifelse(format(date_2018, "%u") %in% c("6", "7"), "Weekend", "Weekday")]
  l[]
}

closest_same_day_type <- function(target_date, ref) {
  t_type <- if (format(target_date, "%u") %in% c("6", "7")) "Weekend" else "Weekday"
  match_date <- as.Date(paste0("2018-", format(target_date, "%m-%d")))
  ref_type <- ref[date_2018 == match_date, day_type][1]
  if (!is.na(ref_type) && ref_type == t_type) return(match_date)
  eligible <- unique(ref[day_type == t_type, date_2018])
  eligible[which.min(abs(eligible - match_date))]
}

loss_profile_for_year <- function(target_year, loss_2018) {
  days <- seq(as.Date(paste0(target_year, "-01-01")), as.Date(paste0(target_year, "-12-31")), by = "day")
  days <- days[format(days, "%m-%d") != "02-29"]
  day_map <- data.table(target_date = days)
  day_map[, match_date_2018 := as.Date(vapply(as.list(target_date), closest_same_day_type, numeric(1), ref = loss_2018),
                                       origin = "1970-01-01")]
  hourly <- day_map[rep(seq_len(.N), each = 24)]
  hourly[, Hour := rep(0:23, times = length(days))]
  out <- merge(hourly, loss_2018, by.x = c("match_date_2018", "Hour"), by.y = c("date_2018", "Hour"), all.x = TRUE)
  setorder(out, target_date, Hour)
  stop_if_not(nrow(out) == 8760, "Loss profile ", target_year, " has ", nrow(out), " rows")
  out[, .(`PG&E`, SCE, `SDG&E`)]
}

loss_block <- function(loss_2018) {
  per_year <- setNames(lapply(YEARS_AC, loss_profile_for_year, loss_2018 = loss_2018), YEARS_AC)
  by_iou <- lapply(unname(IOU_ACC), function(iou) {
    b <- as.data.table(lapply(per_year, function(y) y[[iou]]))
    setnames(b, paste0("Year_", YEARS_AC))
    b
  })
  do.call(cbind, by_iou)
}

# ---- Ancillary services share of energy cost (DMM) ----
read_as_share <- function() {
  as_raw <- read_excel(raw_path("as_data"))
  out <- as.data.table(t(as_raw[, -1]))
  setnames(out, as.character(as_raw$year))
  out[, as.character(YEARS_AC), with = FALSE]
}
