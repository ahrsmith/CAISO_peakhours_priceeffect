# ---- Aggregating climate zone runs ----
aggregate_runs <- function(acc, runs) {
  runs <- runs[runs %in% names(acc)]
  stop_if_not(length(runs) > 0, "No ACC runs to aggregate")
  out <- lapply(ACC_COMPONENTS, function(comp) {
    mats <- lapply(runs, function(r) as.matrix(acc[[r]][[comp]]))
    as.data.table(Reduce(`+`, mats) / length(mats))
  })
  setNames(out, ACC_COMPONENTS)
}

iou_zone_data <- function(acc) setNames(lapply(IOUS, function(i) aggregate_runs(acc, runs_for_iou(i))), IOUS)

zero_components <- function(acc, components = TD0_COMPONENTS) {
  out <- lapply(acc, function(run) {
    for (comp in components) run[[comp]] <- run[[comp]][, lapply(.SD, function(z) rep(0, length(z)))]
    run
  })
  out
}

# ---- Hour sets ----
hourly_total <- function(zone_data, year) {
  Reduce(`+`, lapply(zone_data, function(d) {
    v <- d[[as.character(year)]]
    v[is.na(v)] <- 0
    v
  }))
}

hour_set <- function(ph, definition, year, zone_data = NULL, n = N_PEAK) {
  if (definition == "acc_value") return(order(hourly_total(zone_data, year), decreasing = TRUE)[seq_len(n)])
  definition_hours(ph, definition, year, n)
}

# ---- Peak hour averages ----
peak_component_means <- function(zone_data, ph, definition) {
  rbindlist(lapply(YEARS_AC, function(yr) {
    idx <- hour_set(ph, definition, yr, zone_data)
    if (length(idx) == 0) return(NULL)
    rbindlist(lapply(ACC_COMPONENTS, function(comp) {
      data.table(Year = yr, component = comp,
                 PeakVal = sum(zone_data[[comp]][[as.character(yr)]][idx], na.rm = TRUE) / length(idx))
    }))
  }))
}

all_definition_means <- function(zone_data, ph, definitions = c(PEAK_DEFINITIONS, "acc_value")) {
  rbindlist(lapply(definitions, function(d) {
    r <- peak_component_means(zone_data, ph, d)
    if (nrow(r)) r[, Definition := d]
    r
  }))
}

# ---- Figure 8 and Appendix Figure 6 tables ----
fig8_tables <- function(acc_by_scenario, ph) {
  base_iou <- iou_zone_data(acc_by_scenario$base)
  scen_iou <- list(TD0 = iou_zone_data(zero_components(acc_by_scenario$base)),
                   Gen250 = iou_zone_data(acc_by_scenario$gen250),
                   Gen750 = iou_zone_data(acc_by_scenario$gen750))

  bars <- rbindlist(lapply(IOUS, function(i) peak_component_means(base_iou[[i]], ph, REFERENCE_DEFINITION)[, IOU := i]))
  by_definition <- rbindlist(lapply(IOUS, function(i) all_definition_means(base_iou[[i]], ph)[, IOU := i]))
  totals <- by_definition[, .(Total = sum(PeakVal)), by = .(IOU, Year, Definition)]
  ranges <- totals[Definition %in% OPTIONS$fig8_range_definitions,
                   .(MinVal = min(Total), MaxVal = max(Total)), by = .(IOU, Year)]
  points <- rbindlist(lapply(names(scen_iou), function(s) {
    rbindlist(lapply(IOUS, function(i) {
      peak_component_means(scen_iou[[s]][[i]], ph, REFERENCE_DEFINITION)[, .(TotalVal = sum(PeakVal)), by = Year][
        , `:=`(IOU = i, Scenario = s)]
    }))
  }))
  list(bars = bars, by_definition = by_definition, definition_totals = totals, ranges = ranges, points = points)
}

# ---- Statewide hourly avoided cost for the peak hours (Figure 9) ----
statewide_peak_hour_ac <- function(acc, ph) {
  totals <- rbindlist(lapply(names(acc), function(run) {
    m <- Reduce(`+`, lapply(acc[[run]], as.matrix))
    d <- as.data.table(m)
    d[, hr_yr := seq_len(.N)]
    d <- melt(d, id.vars = "hr_yr", variable.name = "Year", value.name = "total")
    d[, `:=`(Year = as.integer(as.character(Year)), run = run)]
    d
  }))
  peaks <- ph[Definition == REFERENCE_DEFINITION, .(Year, hr_yr, Rank)]
  merged <- merge(totals, peaks, by = c("Year", "hr_yr"))
  merged[, .(AC = mean(total)), by = .(Year, hr_yr, Rank)]
}
