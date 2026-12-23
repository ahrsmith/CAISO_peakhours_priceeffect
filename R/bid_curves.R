# ---- Bid files ----
bid_file_path <- function(d) {
  s <- format(as.Date(d), "%Y%m%d")
  file.path(raw_path("bids_dam_dir"), paste0(s, "_", s, "_PUB_BID_DAM_v3.csv"))
}

cb_file_path <- function(d) {
  s <- format(as.Date(d), "%Y%m%d")
  file.path(raw_path("bids_cb_dir"), paste0(s, "_", s, "_PB_CB_PUBLIC_BIDS_N_v2.csv"))
}

read_dam_bid_day <- function(d) {
  readr::read_csv(bid_file_path(d), show_col_types = FALSE) %>%
    mutate(across(c(STARTTIME, STOPTIME, TIMEINTERVALSTART, TIMEINTERVALEND,
                    SCH_BID_TIMEINTERVALSTART, SCH_BID_TIMEINTERVALSTOP), ~ force_tz(.x, TZ_LOCAL))) %>%
    filter(MARKETPRODUCTTYPE == "EN") %>%
    dplyr::select(where(~ !all(is.na(.))))
}

read_cb_day <- function(d) {
  f <- cb_file_path(d)
  if (!file.exists(f)) {
    message("No virtual bid file for ", d)
    return(NULL)
  }
  readr::read_csv(f, show_col_types = FALSE) %>%
    mutate(across(c(STARTTIME, STOPTIME, BID_INT_START_TIME, BID_INT_STOP_TIME), ~ force_tz(.x, TZ_LOCAL)))
}

dam_bids_for_hour <- function(day_bids, start_time, end_time) {
  day_bids %>%
    filter(STARTTIME <= start_time, STOPTIME >= end_time) %>%
    filter((is.na(TIMEINTERVALSTART) | TIMEINTERVALSTART <= start_time) &
             (is.na(TIMEINTERVALEND) | TIMEINTERVALEND >= end_time) &
             (is.na(SCH_BID_TIMEINTERVALSTART) | SCH_BID_TIMEINTERVALSTART <= start_time) &
             (is.na(SCH_BID_TIMEINTERVALSTOP) | SCH_BID_TIMEINTERVALSTOP >= end_time))
}

cb_bids_for_hour <- function(day_cb, start_time, end_time) {
  if (is.null(day_cb)) return(NULL)
  day_cb %>% filter(BID_INT_START_TIME <= start_time & BID_INT_STOP_TIME >= end_time)
}

# ---- Helpers ----
vol_where <- function(curve, pred) {
  if (nrow(curve) == 0) return(0)
  sum(curve$bid_MW[pred(curve)], na.rm = TRUE)
}

get_cleared_summary <- function(curve, clearing_price, side = "supply") {
  if (nrow(curve) == 0) return(list(total = 0, by_type = tibble(TYPE = character(), cleared_MW = numeric())))
  cleared <- if (side == "supply") filter(curve, PRICE <= clearing_price) else filter(curve, PRICE >= clearing_price)
  list(total = sum(cleared$bid_MW, na.rm = TRUE),
       by_type = cleared %>% group_by(TYPE) %>% summarise(cleared_MW = sum(bid_MW, na.rm = TRUE), .groups = "drop"))
}

cleared_of <- function(by_type, type) {
  v <- by_type$cleared_MW[by_type$TYPE == type]
  if (length(v) == 0) 0 else sum(v)
}

map_bids <- function(x, f, ...) furrr::future_map(x, f, ..., .options = furrr::furrr_options(seed = TRUE))

# ---- Intertie direction ----
classify_intertie_directions <- function(filt_bids) {
  ie <- filt_bids %>% filter(RESOURCE_TYPE == "INTERTIE")
  if (nrow(ie) == 0) return(tibble(RESOURCEBID_SEQ = integer(), direction = character()))
  classified <- ie %>%
    filter(!is.na(SCH_BID_XAXISDATA)) %>%
    arrange(RESOURCEBID_SEQ, SCH_BID_XAXISDATA) %>%
    group_by(RESOURCEBID_SEQ) %>%
    summarise(n_pts = n(),
              pos_steps = sum(diff(SCH_BID_Y1AXISDATA) > 0, na.rm = TRUE),
              neg_steps = sum(diff(SCH_BID_Y1AXISDATA) < 0, na.rm = TRUE),
              .groups = "drop") %>%
    mutate(direction = case_when(n_pts < 2 ~ "AMBIGUOUS_EB",
                                 neg_steps == 0 & pos_steps > 0 ~ "IMPORT",
                                 pos_steps == 0 & neg_steps > 0 ~ "EXPORT",
                                 TRUE ~ "AMBIGUOUS_EB")) %>%
    dplyr::select(RESOURCEBID_SEQ, direction)
  ss_only <- setdiff(unique(ie$RESOURCEBID_SEQ), classified$RESOURCEBID_SEQ)
  bind_rows(classified, tibble(RESOURCEBID_SEQ = ss_only, direction = "AMBIGUOUS_SB"))
}

ambiguous_intertie_volumes <- function(filt_bids, ie_dir) {
  ie <- filt_bids %>% filter(RESOURCE_TYPE == "INTERTIE") %>% left_join(ie_dir, by = "RESOURCEBID_SEQ")
  list(eb = ie %>% filter(direction == "AMBIGUOUS_EB") %>% group_by(RESOURCEBID_SEQ) %>%
         slice_max(SCH_BID_XAXISDATA, n = 1, with_ties = FALSE) %>% pull(SCH_BID_XAXISDATA) %>% sum(),
       sb = ie %>% filter(direction == "AMBIGUOUS_SB") %>% pull(SELFSCHEDMW) %>% sum(na.rm = TRUE))
}

# ---- Supply side: one resource ----
process_bids <- function(bids, envelope = "lower") {
  self_sch_sum <- sum(bids$SELFSCHEDMW, na.rm = TRUE)
  eb <- bids %>%
    filter(!is.na(SCH_BID_Y1AXISDATA), SCH_BID_XAXISDATA >= 0) %>%
    transmute(MW_start = SCH_BID_XAXISDATA, MW_end = lead(SCH_BID_XAXISDATA),
              PRICE = SCH_BID_Y1AXISDATA, TYPE = "EB") %>%
    filter(!is.na(MW_end), MW_end > MW_start) %>%
    mutate(is_break = MW_start < lag(MW_end, default = 0) | PRICE < lag(PRICE, default = -Inf),
           Config_ID = paste0("Config_", cumsum(is_break) + 1)) %>%
    dplyr::select(-is_break)
  sb_row <- tibble(MW_start = 0, MW_end = self_sch_sum, PRICE = BID_FLOOR, TYPE = "SB", Config_ID = "All Config")
  all_segments <- bind_rows(sb_row, eb)
  n_configs <- n_distinct(eb$Config_ID)

  if (n_configs > 1 && envelope == "lower") {
    with_bml <- all_segments %>%
      group_by(Config_ID) %>%
      group_modify(function(df, key) {
        if (key$Config_ID == "All Config" || df$MW_start[1] <= self_sch_sum) return(df)
        bind_rows(tibble(MW_start = self_sch_sum, MW_end = df$MW_start[1], PRICE = df$PRICE[1], TYPE = "BML"), df)
      }) %>%
      ungroup()
    critical <- sort(unique(c(with_bml$MW_start, with_bml$MW_end)))
    consolidated <- tibble(MW_start = head(critical, -1), MW_end = tail(critical, -1),
                           midpoint = (MW_start + MW_end) / 2) %>%
      inner_join(with_bml, join_by(midpoint >= MW_start, midpoint < MW_end), suffix = c("", ".orig")) %>%
      group_by(MW_start, MW_end) %>%
      slice_min(PRICE, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      arrange(MW_start) %>%
      mutate(new_segment = PRICE != lag(PRICE, default = -999) | TYPE != lag(TYPE, default = ""),
             segment_id = cumsum(new_segment)) %>%
      group_by(segment_id, PRICE, TYPE) %>%
      summarise(MW_start = min(MW_start), MW_end = max(MW_end), .groups = "drop") %>%
      dplyr::select(MW_start, MW_end, PRICE, TYPE) %>%
      mutate(MSG = "Yes")
  } else if (n_configs > 1 && envelope == "alternate") {
    reach <- eb %>% group_by(Config_ID) %>% summarise(reach = max(MW_end), .groups = "drop")
    chosen_cfg <- reach$Config_ID[which.min(reach$reach)]
    chosen_eb <- eb %>% filter(Config_ID == chosen_cfg)
    consolidated <- bind_rows(sb_row, chosen_eb)
    if (chosen_eb$MW_start[1] > self_sch_sum) {
      consolidated <- bind_rows(
        consolidated %>% filter(TYPE == "SB"),
        tibble(MW_start = self_sch_sum, MW_end = chosen_eb$MW_start[1], PRICE = chosen_eb$PRICE[1],
               TYPE = "BML", Config_ID = chosen_cfg),
        consolidated %>% filter(TYPE == "EB"))
    }
    consolidated <- consolidated %>% dplyr::select(-Config_ID) %>% mutate(MSG = "Yes")
  } else {
    if (nrow(eb) > 0) {
      first_start <- eb$MW_start[1]
      if (first_start > self_sch_sum) {
        all_segments <- bind_rows(tibble(MW_start = self_sch_sum, MW_end = first_start, PRICE = eb$PRICE[1],
                                         TYPE = "BML", Config_ID = "Config_1"), all_segments)
      } else if (first_start < self_sch_sum) {
        all_segments <- all_segments %>% filter(TYPE == "SB" | (TYPE == "EB" & MW_start >= self_sch_sum))
        if (nrow(all_segments) > 1 && all_segments$MW_start[2] > self_sch_sum) {
          all_segments <- bind_rows(tibble(MW_start = self_sch_sum, MW_end = all_segments$MW_start[2],
                                           PRICE = all_segments$PRICE[2], TYPE = "BML", Config_ID = "Config_1"),
                                    all_segments)
        }
      }
    }
    consolidated <- all_segments %>% mutate(MSG = "No") %>% dplyr::select(-Config_ID)
  }

  consolidated %>%
    arrange(desc(TYPE == "SB")) %>%
    mutate(bid_MW = MW_end - MW_start,
           res_type = unique(bids$RESOURCE_TYPE),
           max_bid_cap = max(self_sch_sum, bids$SCH_BID_XAXISDATA, na.rm = TRUE),
           tot_bid_MW = sum(MW_end - MW_start))
}

process_virtual_bids <- function(bids) {
  bids %>%
    filter(!is.na(SCHEDULED_BID_Y), SCHEDULED_BID_X >= 0) %>%
    mutate(MW_start = SCHEDULED_BID_X, MW_end = lead(SCHEDULED_BID_X), PRICE = SCHEDULED_BID_Y, TYPE = "VB") %>%
    filter(!is.na(MW_end), MW_end > MW_start) %>%
    transmute(MW_start, MW_end, PRICE, TYPE, MSG = "No", bid_MW = MW_end - MW_start, res_type = "VIRTUAL",
              max_bid_cap = max(bids$SCHEDULED_BID_X, na.rm = TRUE)) %>%
    mutate(tot_bid_MW = sum(bid_MW))
}

# ---- Supply curve ----
build_supply_curve <- function(filt_bids, ie_dir, cb_hour, envelope, intertie_mode,
                               actual_import, clearing_price, label = "") {
  imports <- ie_dir$RESOURCEBID_SEQ[ie_dir$direction == "IMPORT"]
  ambig <- ie_dir$RESOURCEBID_SEQ[ie_dir$direction %in% c("AMBIGUOUS_EB", "AMBIGUOUS_SB")]
  keep <- switch(intertie_mode, ambig_import = c(imports, ambig), ambig_export = imports, calibrated = imports)
  bid_data <- filt_bids %>%
    filter(RESOURCE_TYPE != "LOAD") %>%
    filter(RESOURCE_TYPE != "INTERTIE" | RESOURCEBID_SEQ %in% keep)

  if (nrow(bid_data) == 0) {
    return(tibble(RESOURCEBID_SEQ = character(), MW_start = numeric(), MW_end = numeric(), PRICE = numeric(),
                  TYPE = character(), MSG = character(), bid_MW = numeric(), res_type = character(),
                  max_bid_cap = numeric(), tot_bid_MW = numeric(), direction = character(),
                  Cumulative_MW_Start = numeric(), Cumulative_MW_End = numeric()))
  }

  physical <- map_bids(split(bid_data, bid_data$RESOURCEBID_SEQ), process_bids, envelope = envelope) %>%
    map_dfr(~ dplyr::select(.x, MW_start, MW_end, PRICE, TYPE, MSG, bid_MW, res_type, max_bid_cap, tot_bid_MW),
            .id = "RESOURCEBID_SEQ") %>%
    mutate(RESOURCEBID_SEQ = suppressWarnings(as.integer(RESOURCEBID_SEQ))) %>%
    left_join(ie_dir, by = "RESOURCEBID_SEQ") %>%
    mutate(direction = ifelse(res_type == "INTERTIE", direction, NA_character_)) %>%
    filter(MW_start != MW_end) %>%
    mutate(RESOURCEBID_SEQ = as.character(RESOURCEBID_SEQ))

  v_sup <- if (is.null(cb_hour)) NULL else cb_hour %>% filter(SUPPLY_DEMAND_FLAG == "Supply")
  full_curve <- if (!is.null(v_sup) && nrow(v_sup) > 0) {
    virtual <- map_dfr(split(v_sup, interaction(v_sup$PSEUDO_SC_ID, v_sup$PSEUDO_NODE_ID, drop = TRUE)),
                       process_virtual_bids, .id = "RESOURCEBID_SEQ") %>%
      mutate(direction = NA_character_, RESOURCEBID_SEQ = as.character(RESOURCEBID_SEQ))
    bind_rows(physical, virtual)
  } else physical

  if (intertie_mode == "calibrated") {
    cleared_imports <- full_curve %>%
      filter(!is.na(direction), direction == "IMPORT", PRICE <= clearing_price) %>%
      pull(bid_MW) %>% sum(na.rm = TRUE)
    topup <- actual_import - cleared_imports
    if (topup > 0) {
      full_curve <- bind_rows(full_curve, tibble(RESOURCEBID_SEQ = "SB_TOPUP", MW_start = 0, MW_end = topup,
                                                 PRICE = BID_FLOOR, TYPE = "SB_TOPUP", MSG = "No", bid_MW = topup,
                                                 res_type = "INTERTIE", max_bid_cap = NA_real_, tot_bid_MW = topup,
                                                 direction = "IMPORT"))
    } else if (topup < 0) {
      message(sprintf("  [FLAG] %s (supply %s): cleared imports %.1f > scheduled %.1f by %.1f MW.",
                      label, envelope, cleared_imports, actual_import, -topup))
    }
  }

  full_curve %>%
    filter(bid_MW > 0) %>%
    arrange(PRICE) %>%
    mutate(Cumulative_MW_End = cumsum(bid_MW), Cumulative_MW_Start = lag(Cumulative_MW_End, default = 0))
}

# ---- Calibrated supply curve (lambda between the two MSG envelopes) ----
build_calibrated_curve <- function(dam_lower, dam_alt, clearing_price, target_mw) {
  empty <- tibble(PRICE = numeric(), bid_MW = numeric(), TYPE = character(), MSG = character(),
                  lambda = numeric(), lambda_raw = numeric(), cleared_at_smec = numeric(),
                  Cumulative_MW_Start = numeric(), Cumulative_MW_End = numeric())
  if (nrow(dam_lower) == 0 || nrow(dam_alt) == 0) return(empty)

  cum_at <- function(cv, p) sum(cv$bid_MW[cv$PRICE <= p], na.rm = TRUE)
  A <- cum_at(dam_alt, clearing_price)
  L <- cum_at(dam_lower, clearing_price)
  lam_raw <- if (abs(L - A) < 1e-9) 0 else (target_mw - A) / (L - A)

  prices <- sort(unique(c(dam_lower$PRICE, dam_alt$PRICE)))
  cum_lo <- vapply(prices, function(p) cum_at(dam_lower, p), numeric(1))
  cum_alt <- vapply(prices, function(p) cum_at(dam_alt, p), numeric(1))
  cum_blend <- if (lam_raw >= 0 && lam_raw <= 1) {
    (1 - lam_raw) * cum_alt + lam_raw * cum_lo
  } else if (lam_raw < 0) {
    pmax(cum_alt + (target_mw - A), 0)
  } else {
    pmax(cum_lo + (target_mw - L), 0)
  }

  out <- tibble(PRICE = prices, Cumulative_MW_End = cum_blend) %>%
    arrange(PRICE) %>%
    mutate(Cumulative_MW_End = cummax(Cumulative_MW_End),
           Cumulative_MW_Start = lag(Cumulative_MW_End, default = 0),
           bid_MW = Cumulative_MW_End - Cumulative_MW_Start,
           TYPE = "BLEND", MSG = "Mix", lambda = lam_raw, lambda_raw = lam_raw) %>%
    filter(bid_MW > 1e-9)
  out$cleared_at_smec <- sum(out$bid_MW[out$PRICE <= clearing_price], na.rm = TRUE)
  out %>% dplyr::select(PRICE, bid_MW, TYPE, MSG, lambda, lambda_raw, cleared_at_smec,
                        Cumulative_MW_Start, Cumulative_MW_End)
}

# ---- Demand side ----
process_demand_bids <- function(bids, bid_cap) {
  ss_dem <- sum(bids$SELFSCHEDMW, na.rm = TRUE)
  ss_row <- if (ss_dem > 0) tibble(MW_start = 0, MW_end = ss_dem, PRICE = bid_cap, TYPE = "SD") else tibble()
  gen_dem <- bids %>%
    filter(!is.na(SCH_BID_Y1AXISDATA), SCH_BID_XAXISDATA < 0) %>%
    mutate(MW_pos = SCH_BID_XAXISDATA * -1) %>%
    arrange(MW_pos) %>%
    transmute(MW_start = lag(MW_pos, default = 0), MW_end = MW_pos, PRICE = SCH_BID_Y1AXISDATA, TYPE = "GD")
  elast_dem <- bids %>%
    filter(!is.na(SCH_BID_Y1AXISDATA), SCH_BID_XAXISDATA >= 0) %>%
    arrange(SCH_BID_XAXISDATA) %>%
    transmute(MW_start = SCH_BID_XAXISDATA, MW_end = lead(SCH_BID_XAXISDATA), PRICE = SCH_BID_Y1AXISDATA, TYPE = "ED") %>%
    filter(!is.na(MW_end))
  bind_rows(ss_row, gen_dem, elast_dem) %>% filter(MW_start != MW_end)
}

process_virt_demand_bids <- function(bids) {
  bids %>%
    arrange(SCHEDULED_BID_X) %>%
    transmute(MW_start = SCHEDULED_BID_X, MW_end = lead(SCHEDULED_BID_X), PRICE = SCHEDULED_BID_Y, TYPE = "VD") %>%
    filter(!is.na(MW_end), MW_end > MW_start)
}

build_demand_curve <- function(filt_bids, ie_dir, cb_hour, intertie_mode, bid_cap,
                               actual_export, clearing_price, label = "") {
  exports <- ie_dir$RESOURCEBID_SEQ[ie_dir$direction == "EXPORT"]
  ambig <- ie_dir$RESOURCEBID_SEQ[ie_dir$direction %in% c("AMBIGUOUS_EB", "AMBIGUOUS_SB")]
  keep <- switch(intertie_mode, ambig_import = exports, ambig_export = c(exports, ambig), calibrated = exports)
  bid_data <- filt_bids %>%
    filter(RESOURCE_TYPE == "LOAD" | SCH_BID_XAXISDATA < 0 | (RESOURCE_TYPE == "INTERTIE" & RESOURCEBID_SEQ %in% keep))
  bid_meta <- bid_data %>% dplyr::select(RESOURCEBID_SEQ, RESOURCE_TYPE) %>% distinct() %>% rename(res_type = RESOURCE_TYPE)

  physical <- if (nrow(bid_data) == 0) tibble() else {
    map_bids(split(bid_data, bid_data$RESOURCEBID_SEQ), process_demand_bids, bid_cap = bid_cap) %>%
      map_dfr(~ dplyr::select(.x, MW_start, MW_end, PRICE, TYPE), .id = "RESOURCEBID_SEQ") %>%
      mutate(RESOURCEBID_SEQ = suppressWarnings(as.integer(RESOURCEBID_SEQ))) %>%
      left_join(bid_meta, by = "RESOURCEBID_SEQ") %>%
      left_join(ie_dir, by = "RESOURCEBID_SEQ") %>%
      mutate(direction = ifelse(res_type == "INTERTIE", direction, NA_character_),
             RESOURCEBID_SEQ = as.character(RESOURCEBID_SEQ))
  }

  v_dem <- if (is.null(cb_hour)) NULL else cb_hour %>% filter(SUPPLY_DEMAND_FLAG == "Demand")
  virtual <- if (!is.null(v_dem) && nrow(v_dem) > 0) {
    map_dfr(v_dem %>% group_split(PSEUDO_NODE_ID, PSEUDO_SC_ID), process_virt_demand_bids) %>%
      dplyr::select(MW_start, MW_end, PRICE, TYPE) %>%
      mutate(res_type = "VIRTUAL", direction = NA_character_, RESOURCEBID_SEQ = NA_character_)
  } else tibble()

  full_curve <- bind_rows(physical, virtual)
  if (nrow(full_curve) == 0) {
    return(tibble(RESOURCEBID_SEQ = character(), MW_start = numeric(), MW_end = numeric(), PRICE = numeric(),
                  TYPE = character(), res_type = character(), direction = character(), bid_MW = numeric(),
                  Cumulative_MW_Start = numeric(), Cumulative_MW_End = numeric()))
  }
  full_curve <- full_curve %>% mutate(bid_MW = MW_end - MW_start) %>% filter(bid_MW > 0)

  if (intertie_mode == "calibrated") {
    cleared_exports <- full_curve %>%
      filter(!is.na(direction), direction == "EXPORT", PRICE >= clearing_price) %>%
      pull(bid_MW) %>% sum(na.rm = TRUE)
    topup <- actual_export - cleared_exports
    if (topup > 0) {
      full_curve <- bind_rows(full_curve, tibble(RESOURCEBID_SEQ = "SD_TOPUP", MW_start = 0, MW_end = topup,
                                                 PRICE = bid_cap, TYPE = "SD_TOPUP", bid_MW = topup,
                                                 res_type = "INTERTIE", direction = "EXPORT"))
    } else if (topup < 0) {
      message(sprintf("  [FLAG] %s (demand): cleared exports %.1f > scheduled %.1f by %.1f MW.",
                      label, cleared_exports, actual_export, -topup))
    }
  }

  full_curve %>%
    arrange(-PRICE) %>%
    mutate(Cumulative_MW_End = cumsum(bid_MW), Cumulative_MW_Start = lag(Cumulative_MW_End, default = 0))
}

# ---- One hour: curves and bid statistics ----
CURVE_NAMES <- c(sup_lower = "Supply Intertie Calibrated Max (MSGs lower)",
                 sup_alt   = "Supply Intertie Calibrated Min (MSGs alt)",
                 dem_cal   = "Demand Calibrated",
                 sup_cal   = "Supply Intertie & MSGs Calibrated",
                 sup_max   = "Supply Max (ambig imports, MSGs lower)",
                 sup_min   = "Supply Min (ambig exports, MSGs alt)",
                 dem_max   = "Demand Max (ambig exports)",
                 dem_min   = "Demand Min (ambig imports)")

build_hour <- function(h, day_bids, day_cb, edge_cases = FALSE) {
  label <- paste0("row_", h$row_num)
  filt_bids <- dam_bids_for_hour(day_bids, h$start_time, h$end_time)
  cb_hour <- cb_bids_for_hour(day_cb, h$start_time, h$end_time)
  price <- h$clearing_price
  bid_cap <- suppressWarnings(max(filt_bids$SCH_BID_Y1AXISDATA, max(cb_hour$SCHEDULED_BID_Y, na.rm = TRUE), na.rm = TRUE))
  ie_dir <- classify_intertie_directions(filt_bids)
  ambig <- ambiguous_intertie_volumes(filt_bids, ie_dir)

  sup_lower <- build_supply_curve(filt_bids, ie_dir, cb_hour, "lower", "calibrated", h$Import, price, label)
  sup_alt <- build_supply_curve(filt_bids, ie_dir, cb_hour, "alternate", "calibrated", h$Import, price, label)
  dem_cal <- build_demand_curve(filt_bids, ie_dir, cb_hour, "calibrated", bid_cap, h$Export, price, label)
  dem_cl <- get_cleared_summary(dem_cal, price, "demand")
  target_mw <- h$Load + h$Export + cleared_of(dem_cl$by_type, "VD")
  sup_cal <- build_calibrated_curve(sup_lower, sup_alt, price, target_mw)

  curves <- list(sup_lower, sup_alt, dem_cal, sup_cal)
  names(curves) <- CURVE_NAMES[c("sup_lower", "sup_alt", "dem_cal", "sup_cal")]
  if (edge_cases) {
    curves[[CURVE_NAMES[["sup_max"]]]] <- build_supply_curve(filt_bids, ie_dir, cb_hour, "lower", "ambig_import", h$Import, price, label)
    curves[[CURVE_NAMES[["sup_min"]]]] <- build_supply_curve(filt_bids, ie_dir, cb_hour, "alternate", "ambig_export", h$Import, price, label)
    curves[[CURVE_NAMES[["dem_max"]]]] <- build_demand_curve(filt_bids, ie_dir, cb_hour, "ambig_export", bid_cap, h$Export, price, label)
    curves[[CURVE_NAMES[["dem_min"]]]] <- build_demand_curve(filt_bids, ie_dir, cb_hour, "ambig_import", bid_cap, h$Export, price, label)
  }

  sup_cl <- get_cleared_summary(sup_cal, price, "supply")
  lam <- if (nrow(sup_cal)) sup_cal$lambda[1] else 0
  lo_cl <- get_cleared_summary(sup_lower, price, "supply")
  alt_cl <- get_cleared_summary(sup_alt, price, "supply")
  blend_clear <- function(t) (1 - lam) * cleared_of(alt_cl$by_type, t) + lam * cleared_of(lo_cl$by_type, t)
  blend_offered <- function(t) (1 - lam) * vol_where(sup_alt, function(d) d$TYPE == t) + lam * vol_where(sup_lower, function(d) d$TYPE == t)
  gen_bids <- filt_bids %>% filter(RESOURCE_TYPE == "GENERATOR")
  load_bids <- filt_bids %>% filter(RESOURCE_TYPE == "LOAD")

  metrics <- tibble(
    row_num = h$row_num,
    tot_dem_clear = dem_cl$total,
    sb_dem_clear = cleared_of(dem_cl$by_type, "SD"),
    gen_dem_clear = cleared_of(dem_cl$by_type, "GD"),
    eb_dem_clear = cleared_of(dem_cl$by_type, "ED"),
    vb_dem_clear = cleared_of(dem_cl$by_type, "VD"),
    tu_dem_clear = cleared_of(dem_cl$by_type, "SD_TOPUP"),
    tot_dem = sum(dem_cal$bid_MW, na.rm = TRUE),
    sb_dem = vol_where(dem_cal, function(d) d$TYPE == "SD"),
    gen_dem = vol_where(dem_cal, function(d) d$TYPE == "GD"),
    eb_dem = vol_where(dem_cal, function(d) d$TYPE == "ED"),
    vb_dem = vol_where(dem_cal, function(d) d$TYPE == "VD"),
    tu_dem = vol_where(dem_cal, function(d) d$TYPE == "SD_TOPUP"),
    tot_sup_clear = sup_cl$total,
    sb_sup_clear = blend_clear("SB"),
    eb_sup_clear = blend_clear("EB") + blend_clear("BML"),
    vb_sup_clear = blend_clear("VB"),
    tu_sup_clear = blend_clear("SB_TOPUP"),
    tot_sup = sum(sup_cal$bid_MW, na.rm = TRUE),
    sb_sup = blend_offered("SB"),
    eb_sup = blend_offered("EB") + blend_offered("BML"),
    vb_sup = blend_offered("VB"),
    tu_sup = blend_offered("SB_TOPUP"),
    n_phys_SCs_load = n_distinct(load_bids$SCHEDULINGCOORDINATOR_SEQ),
    n_phys_resources_load = n_distinct(load_bids$RESOURCEBID_SEQ),
    n_phys_SCs_gen = n_distinct(gen_bids$SCHEDULINGCOORDINATOR_SEQ),
    n_phys_resources_gen = n_distinct(gen_bids$RESOURCEBID_SEQ),
    vol_ambig_eb = ambig$eb,
    vol_ambig_sb = ambig$sb,
    lambda_cal = if (nrow(sup_cal)) sup_cal$lambda[1] else NA_real_,
    lambda_cal_raw = if (nrow(sup_cal)) sup_cal$lambda_raw[1] else NA_real_,
    target_mw = target_mw,
    bid_cap = bid_cap
  )

  example_bids <- filt_bids %>%
    filter(RESOURCEBID_SEQ %in% c(APPX1_IMPORT_ID, APPX1_EXPORT_ID)) %>%
    mutate(row_num = h$row_num)

  list(curves = curves, metrics = metrics, example_bids = example_bids)
}

# ---- Example hours for the method figures ----
fig2_row_num <- function(wt_rows) {
  if (!is.null(FIG2_HOUR)) {
    r <- wt_rows[OPR_DT == as.IDate(FIG2_HOUR$OPR_DT) & OPR_HR == FIG2_HOUR$OPR_HR, row_num]
    stop_if_not(length(r) == 1, "FIG2_HOUR (", FIG2_HOUR$OPR_DT, " HR ", FIG2_HOUR$OPR_HR,
                ") is not one of the wealth transfer hours; pick another hour or set FIG2_HOUR <- NULL")
    return(r)
  }
  target <- quantile(wt_rows$net, 0.5)
  wt_rows$row_num[which.min(abs(wt_rows$net - target))]
}
