# ---- Economic part of the supply curve ----
active_steps <- function(curve) {
  curve %>%
    filter(PRICE > BID_FLOOR + 0.5, PRICE < max(PRICE) - TOP_TRIM) %>%
    transmute(x = Cumulative_MW_End, y = PRICE, w = bid_MW) %>%
    arrange(x)
}

# ---- Start of segment 2: lower edge of the densest price window ----
modal_floor <- function(y, w, width = BAND_WIDTH, step = BAND_STEP, search_lo = NULL, search_hi = SEARCH_HI) {
  if (is.null(search_lo)) search_lo <- min(y)
  hi_edge <- max(search_lo, search_hi - width)
  edges <- seq(search_lo, hi_edge, by = step)
  mw_in <- vapply(edges, function(f) sum(w[y >= f & y < f + width]), numeric(1))
  edges[which.max(mw_in)]
}

# ---- Segment 2/3 breakpoint ----
grid_breakpoint <- function(seg_data) {
  hinge_sse <- function(p) {
    X <- cbind(1, seg_data$x, pmax(0, seg_data$x - p))
    sw <- sqrt(seg_data$w)
    sum((.lm.fit(sw * X, sw * seg_data$y)$residuals)^2)
  }
  pg <- seq(quantile(seg_data$x, .15), quantile(seg_data$x, .85), length.out = 50)
  pg[which.min(vapply(pg, hinge_sse, numeric(1)))]
}

fit_breakpoint <- function(seg_data) {
  psi0 <- grid_breakpoint(seg_data)
  out <- list(bp = psi0, bp_se = NA_real_, bp_method = "grid")
  try({
    lin <- lm(y ~ x, data = seg_data, weights = w)
    sg <- segmented::segmented(lin, seg.Z = ~x, psi = psi0)
    out <- list(bp = as.numeric(sg$psi[, "Est."]), bp_se = as.numeric(sg$psi[, ncol(sg$psi)]), bp_method = "segmented")
  }, silent = TRUE)
  out
}

# ---- Segment summaries off the raw steps ----
summarise_segments <- function(seg_data, bp) {
  seg_data %>%
    mutate(segment = if_else(x <= bp, 2L, 3L)) %>%
    group_by(segment) %>%
    arrange(x, .by_group = TRUE) %>%
    mutate(dx = x - lag(x), dslope = (y - lag(y)) / dx) %>%
    summarise(start_MW = if (first(segment) == 2L) first(x) else bp,
              end_MW = if (first(segment) == 2L) bp else last(x),
              start_price = first(y),
              end_price = last(y),
              avg_slope = (last(y) - first(y)) / (last(x) - first(x)),
              min_slope = weighted_quantile(dslope, dx, SLOPE_PROBS[1]),
              max_slope = weighted_quantile(dslope, dx, SLOPE_PROBS[2]),
              .groups = "drop") %>%
    mutate(min_slope = coalesce(min_slope, avg_slope), max_slope = coalesce(max_slope, avg_slope))
}

estimate_hour_slopes <- function(curve) {
  active <- active_steps(curve)
  floor_price <- modal_floor(active$y, active$w)
  seg_data <- active %>% filter(y >= floor_price)
  bp <- fit_breakpoint(seg_data)
  seg_sum <- summarise_segments(seg_data, bp$bp)
  list(floor_price = floor_price, bp = bp$bp, bp_se = bp$bp_se, bp_method = bp$bp_method,
       seg_sum = seg_sum, complete = all(c(2L, 3L) %in% seg_sum$segment))
}

# ---- Segment the clearing price falls on ----
choose_segment <- function(master_t) {
  master_t %>%
    group_by(row_num) %>%
    mutate(sp2 = start_price[segment == 2][1], ep2 = end_price[segment == 2][1],
           sp3 = start_price[segment == 3][1], ep3 = end_price[segment == 3][1],
           chosen_seg = case_when(price >= sp2 & price <= ep2 ~ 2L,
                                  price >= sp3 & price <= ep3 ~ 3L,
                                  price < sp2 ~ 2L,
                                  price > ep3 ~ 3L,
                                  TRUE ~ 2L),
           match_type = case_when((price >= sp2 & price <= ep2) | (price >= sp3 & price <= ep3) ~ "contained",
                                  price > ep2 & price < sp3 ~ "gap_to_seg2",
                                  price < sp2 ~ "below_to_seg2",
                                  price > ep3 ~ "above_to_seg3",
                                  TRUE ~ "other")) %>%
    filter(segment == chosen_seg) %>%
    ungroup() %>%
    dplyr::select(-sp2, -ep2, -sp3, -ep3, -chosen_seg)
}

# ---- Wealth transfer (Equation 1): slope x (cleared DAM demand - 1 MW) ----
wealth_transfer_estimates <- function(master_t) {
  choose_segment(master_t %>% mutate(DAM_clr = clr_VB + sch_exp + sch_load)) %>%
    mutate(full_estimate = avg_slope * (DAM_clr - 1),
           full_lower_bound = min_slope * (DAM_clr - 1),
           full_upper_bound = max_slope * (DAM_clr - 1))
}

segment_summary_wide <- function(master_t) {
  master_t %>%
    rename(seg_slope = avg_slope) %>%
    pivot_wider(names_from = segment,
                values_from = c(start_MW, end_MW, start_price, end_price, seg_slope),
                names_glue = "{.value}_{segment}") %>%
    dplyr::select(-opr_hr, -metered_load, -sch_load, -sch_exp, -clr_VB, -price, -min_slope, -max_slope) %>%
    group_by(row_num) %>%
    summarise(across(everything(), ~ suppressWarnings(max(.x, na.rm = TRUE))), .groups = "drop")
}

# ---- Modal window width sensitivity (Appendix Figure 3) ----
sweep_breakpoint <- function(curve, widths = WIDTH_SWEEP) {
  active <- active_steps(curve)
  map_dfr(widths, function(wd) {
    fp <- modal_floor(active$y, active$w, width = wd)
    sd <- active %>% filter(y >= fp)
    lin <- lm(y ~ x, data = sd, weights = w)
    bp <- tryCatch(as.numeric(segmented::segmented(lin, seg.Z = ~x, psi = median(sd$x))$psi[, "Est."]),
                   error = function(e) NA_real_)
    tibble(width = wd, floor = fp, bp = bp)
  })
}

# ---- Demand reduction needed to leave segment 3 (Figure 11b) ----
scarcity_table <- function(seg_wide, wt_rows) {
  seg_wide %>%
    left_join(wt_rows %>% transmute(row_num, Load, Export, vb_dem_clear, net, Year, OPR_HR, price = clearing_price),
              by = "row_num") %>%
    mutate(DAM_clr = Load + Export + vb_dem_clear,
           seg2_len = end_MW_3 - start_MW_2,
           mw_to_exit = pmax(0, DAM_clr - bp),
           scarce = DAM_clr > bp)
}

# ---- Who is on the demand side (Figure 11a, Appendix Figure 10) ----
demand_shares <- function(wt_rows) {
  wt_rows %>%
    transmute(row_num, Year, OPR_HR, net,
              load_mw = Load - gen_dem_clear,
              gen_load_mw = gen_dem_clear,
              export_mw = Export,
              virtual_mw = vb_dem_clear) %>%
    mutate(total_mw = load_mw + gen_load_mw + export_mw + virtual_mw,
           consumer_share = 100 * load_mw / total_mw,
           gen_load_share = 100 * gen_load_mw / total_mw,
           export_share = 100 * export_mw / total_mw,
           virtual_share = 100 * virtual_mw / total_mw)
}
