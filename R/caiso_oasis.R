# ---- Helpers ----
oasis_window <- function(d) {
  dt <- as.POSIXlt(paste(d, "12:00:00"), tz = TZ_LOCAL, format = "%Y-%m-%d %H:%M:%S")
  offset <- if (dt$isdst == 1) "T07:00-0000" else "T08:00-0000"
  list(start = paste0(format(dt, "%Y%m%d"), offset),
       end   = paste0(format(dt + as.difftime(1, units = "days"), "%Y%m%d"), offset))
}

oasis_download <- function(url, work_dir) {
  response <- httr::GET(url)
  if (httr::status_code(response) != 200) return(character(0))
  dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)
  unlink(list.files(work_dir, full.names = TRUE))
  zip_file <- file.path(work_dir, "oasis.zip")
  writeBin(httr::content(response, "raw"), zip_file)
  unzip(zip_file, exdir = work_dir)
  unlink(zip_file)
  list.files(work_dir, pattern = "\\.csv$", full.names = TRUE)
}

# ---- DAM system load and resource schedules (ENE_SLRS) ----
get_caiso_dam_schedule <- function(df_input) {
  work_dir <- file.path(tempdir(), "oasis_slrs")
  all_data <- list()
  unique_dates <- unique(as.Date(df_input$OPR_DT))
  for (i in seq_along(unique_dates)) {
    d <- unique_dates[i]
    target_hours <- df_input$OPR_HR[as.Date(df_input$OPR_DT) == d]
    w <- oasis_window(d)
    url <- paste0("https://oasis.caiso.com/oasisapi/SingleZip?resultformat=6&queryname=ENE_SLRS&version=1",
                  "&market_run_id=DAM&tac_zone_name=ALL&schedule=ALL",
                  "&startdatetime=", w$start, "&enddatetime=", w$end)
    csv_file <- oasis_download(url, work_dir)
    if (length(csv_file) == 0) {
      warning("ENE_SLRS request failed for ", d, call. = FALSE)
    } else {
      all_data[[i]] <- fread(csv_file[1]) %>%
        filter(TAC_ZONE_NAME == "Caiso_Totals") %>%
        mutate(OPR_DT = as.Date(OPR_DT), OPR_HR = as.integer(OPR_HR)) %>%
        filter(OPR_HR %in% target_hours) %>%
        dplyr::select(OPR_DT, OPR_HR, SCHEDULE, MW) %>%
        pivot_wider(names_from = SCHEDULE, values_from = MW)
      message("Loaded DAM schedules for ", d)
    }
    Sys.sleep(6)
  }
  bind_rows(all_data)
}

# ---- DAM LMPs from the OASIS API (PRC_LMP) ----
get_caiso_dam_lmp <- function(start_date, end_date) {
  work_dir <- file.path(tempdir(), "oasis_lmp")
  all_data <- NULL
  for (d in as.character(seq(as.Date(start_date), as.Date(end_date), by = "day"))) {
    w <- oasis_window(d)
    url <- paste0("https://oasis.caiso.com/oasisapi/SingleZip?resultformat=6&queryname=PRC_LMP&version=1",
                  "&startdatetime=", w$start, "&enddatetime=", w$end, "&market_run_id=DAM&grp_type=ALL")
    csv_files <- oasis_download(url, work_dir)
    if (length(csv_files) == 0) {
      warning("PRC_LMP request failed for ", d, call. = FALSE)
      next
    }
    read_component <- function(tag, col_name) {
      readr::read_csv(csv_files[grepl(tag, csv_files)], show_col_types = FALSE) %>%
        filter(str_detect(NODE_ID, "SLAP|DLAP")) %>%
        distinct(OPR_DT, OPR_HR, NODE_ID, .keep_all = TRUE) %>%
        dplyr::select(INTERVALSTARTTIME_GMT, INTERVALENDTIME_GMT, OPR_DT, OPR_HR, NODE_ID, MW) %>%
        rename(!!col_name := MW)
    }
    keys <- c("OPR_DT", "OPR_HR", "INTERVALSTARTTIME_GMT", "INTERVALENDTIME_GMT", "NODE_ID")
    daily <- read_component("MCE", "Energy Clearing Price ($/MW)") %>%
      left_join(read_component("MCC", "Congestion Price ($/MW)"), by = keys) %>%
      left_join(read_component("MCL", "Loss Price ($/MW)"), by = keys)
    all_data <- bind_rows(all_data, daily)
    message("Loaded DAM LMPs for ", d)
    Sys.sleep(6)
  }
  all_data
}

# ---- DAM LMPs from downloaded OASIS zip files ----
zipped_caiso_dam_lmp <- function(start_date, end_date, zip_dir = raw_path("lmp_zip_dir")) {
  dates_list <- seq(as.Date(start_date), as.Date(end_date), by = "day")
  all_data_list <- list()
  missing_dates <- as.Date(character())
  tmp_dir <- file.path(tempdir(), "lmp_zips")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  read_and_clean <- function(file_path, col_name) {
    dt <- fread(file_path, select = c("INTERVALSTARTTIME_GMT", "INTERVALENDTIME_GMT",
                                      "OPR_DT", "OPR_HR", "NODE_ID", "MW"))
    dt <- dt[str_detect(NODE_ID, "SLAP|DLAP")]
    dt <- unique(dt, by = c("OPR_DT", "OPR_HR", "NODE_ID"))
    setnames(dt, "MW", col_name)
    dt
  }
  keys <- c("OPR_DT", "OPR_HR", "INTERVALSTARTTIME_GMT", "INTERVALENDTIME_GMT", "NODE_ID")
  for (i in seq_along(dates_list)) {
    d <- dates_list[i]
    date_fmt <- format(d, "%Y%m%d")
    zip_file <- file.path(zip_dir, paste0(date_fmt, "_", date_fmt, "_DAM_LMP_GRP_N_N_v12_csv.zip"))
    if (!file.exists(zip_file)) {
      missing_dates <- c(missing_dates, d)
      next
    }
    unlink(list.files(tmp_dir, full.names = TRUE))
    unzip(zip_file, exdir = tmp_dir)
    csv_files <- list.files(tmp_dir, pattern = "\\.csv$", full.names = TRUE)
    if (length(csv_files) == 0) {
      missing_dates <- c(missing_dates, d)
      next
    }
    daily <- tryCatch({
      ener <- read_and_clean(csv_files[grepl("MCE", csv_files)], "Energy Clearing Price ($/MW)")
      cong <- read_and_clean(csv_files[grepl("MCC", csv_files)], "Congestion Price ($/MW)")
      loss <- read_and_clean(csv_files[grepl("MCL", csv_files)], "Loss Price ($/MW)")
      ghg_path <- csv_files[grepl("GHG", csv_files)]
      if (length(ghg_path) > 0) {
        ghg <- read_and_clean(ghg_path, "GHG Price ($/MW)")
      } else {
        ghg <- ener[, .(OPR_DT, OPR_HR, INTERVALSTARTTIME_GMT, INTERVALENDTIME_GMT, NODE_ID)]
        ghg[, `GHG Price ($/MW)` := 0]
      }
      out <- merge(ener, cong, by = keys)
      out <- merge(out, loss, by = keys)
      out <- merge(out, ghg, by = keys, all.x = TRUE)
      out[, total := `Energy Clearing Price ($/MW)` + `Congestion Price ($/MW)` +
            `Loss Price ($/MW)` + `GHG Price ($/MW)`]
      out
    }, error = function(e) NULL)
    if (is.null(daily)) missing_dates <- c(missing_dates, d) else all_data_list[[i]] <- daily
  }
  list(data = as.data.frame(rbindlist(all_data_list)), missing = missing_dates)
}

# ---- Actual hourly load by TAC area (SLD_FCST, ACTUAL) ----
get_caiso_ACT_use <- function(start_date, end_date) {
  dates <- seq(as.Date(start_date), as.Date(end_date), by = "day")
  all_data <- tibble()
  for (yr in unique(year(dates))) {
    year_dates <- dates[year(dates) == yr]
    for (i in seq(1, length(year_dates), by = 30)) {
      batch_start <- year_dates[i]
      batch_end   <- year_dates[min(i + 29, length(year_dates))]
      url <- paste0("https://oasis.caiso.com/oasisapi/SingleZip?resultformat=6&queryname=SLD_FCST",
                    "&version=1&market_run_id=ACTUAL",
                    "&startdatetime=", format(batch_start, "%Y%m%d"), "T07:00-0000",
                    "&enddatetime=", format(batch_end + days(1), "%Y%m%d"), "T07:00-0000")
      csv_files <- oasis_download(url, file.path(tempdir(), paste0("sld_", i)))
      for (csv in csv_files) {
        all_data <- bind_rows(all_data, read_csv(csv, show_col_types = FALSE) %>%
                                filter(str_detect(TAC_AREA_NAME, "SCE-TAC|PGE-TAC|SDGE-TAC|ISO-TAC")))
      }
      if (length(csv_files) == 0) warning("SLD_FCST request failed for ", batch_start, call. = FALSE)
      Sys.sleep(6)
    }
  }
  all_data
}
