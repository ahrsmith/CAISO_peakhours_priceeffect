# ---- Python bridge ----
run_python <- function(args) {
  script <- normalizePath(file.path("python", "acc_excel.py"), mustWork = TRUE)
  status <- system2(PYTHON_EXE, c(shQuote(script), args), stdout = "", stderr = "")
  stop_if_not(identical(as.integer(status), 0L), "python/acc_excel.py ", args[1], " failed (exit status ", status, ")")
  invisible(TRUE)
}

# ---- Utility / climate zone runs ----
cz_runs <- function() {
  runs <- rbindlist(lapply(seq_along(IOU_ACC), function(u) {
    util <- unname(IOU_ACC[u])
    active <- CZ_MAP$CZ[CZ_MAP[[util]] == 1]
    data.table(Utility = util, IOU = names(IOU_ACC)[u], CZ = active,
               utility_num = u, cz_num = match(active, CZ_MAP$CZ))
  }))
  runs[, run_name := paste0(Utility, "_", CZ)]
  runs[]
}

runs_for_iou <- function(iou) cz_runs()[IOU == iou, run_name]

# ---- Input manifest ----
acc_input_file <- function(name) out_file("acc_inputs", paste0(name, ".csv"))

acc_manifest <- function(scenario) {
  cell <- function(key) ACC_INPUT_CELLS[[key]]
  row <- function(name, key, file, skip) {
    data.table(name = name, sheet = cell(key)$sheet, col = cell(key)$col, row = cell(key)$row,
               file = normalizePath(file, mustWork = TRUE), skip_cols = skip)
  }
  m <- list()
  for (iou in IOUS) m[[length(m) + 1]] <- row(paste0("energy_", iou), paste0("energy_", iou), acc_input_file(paste0("energy_", iou)), 0)
  m[[length(m) + 1]] <- row("gen_price", "gen_price", acc_input_file("gen_price"), 0)
  m[[length(m) + 1]] <- row("gen_weights", "gen_weights", acc_input_file(paste0("gen_weights_", scenario)), 1)
  m[[length(m) + 1]] <- row("trans", "trans", acc_input_file("trans"), 0)
  for (k in seq_along(YEARS_AC)) {
    d <- row(paste0("dist_", YEARS_AC[k]), "dist_first", acc_input_file(paste0("dist_", YEARS_AC[k])), 2)
    d[, col := ACC_INPUT_CELLS$dist_first$col + (k - 1) * ACC_INPUT_CELLS$dist_step]
    m[[length(m) + 1]] <- d
  }
  m[[length(m) + 1]] <- row("cat_price", "cat_price", acc_input_file("cat_price"), 0)
  for (iou in IOUS) m[[length(m) + 1]] <- row(paste0("moer_", iou), paste0("moer_", iou), acc_input_file(paste0("moer_", iou)), 1)
  m[[length(m) + 1]] <- row("as_share", "as_share", acc_input_file("as_share"), 0)
  m[[length(m) + 1]] <- row("losses", "losses", acc_input_file("losses"), 0)
  rbindlist(m)
}

# ---- Scenario workbooks ----
acc_workbook_path <- function(scenario) out_file("acc_books", paste0("ACC_", scenario, ".xlsx"))

build_acc_workbook <- function(scenario) {
  manifest <- out_file("acc_books", paste0("manifest_", scenario, ".csv"))
  fwrite(acc_manifest(scenario), manifest)
  book <- acc_workbook_path(scenario)
  log_step("Writing inputs into the ACC template: ", scenario)
  run_python(c("write", "--template", shQuote(normalizePath(raw_path("acc_template"), mustWork = TRUE)),
               "--out", shQuote(book), "--manifest", shQuote(manifest)))
  log_step("Recalculating in Excel: ", scenario)
  run_python(c("recalc", "--workbook", shQuote(normalizePath(book, mustWork = TRUE))))
  invisible(book)
}

# ---- Looping the climate zones ----
acc_scenario_dir <- function(scenario) {
  d <- file.path(out_dir("acc_results"), scenario)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

run_acc_czs <- function(scenario) {
  runs_csv <- out_file("acc_results", paste0("runs_", scenario, ".csv"))
  fwrite(cz_runs(), runs_csv)
  r <- ACC_RUN
  run_python(c("run", "--workbook", shQuote(normalizePath(acc_workbook_path(scenario), mustWork = TRUE)),
               "--runs", shQuote(runs_csv), "--out-dir", shQuote(acc_scenario_dir(scenario)),
               "--components", paste(ACC_COMPONENTS, collapse = ","),
               "--years", paste(YEARS_AC, collapse = ","),
               "--dropdown-sheet", shQuote(r$dropdown_sheet), "--utility-cell", r$utility_cell,
               "--cz-cell", r$cz_cell, "--output-sheet", shQuote(r$output_sheet),
               "--top-row", r$top_row, "--bottom-row", r$bottom_row,
               "--left-col", r$left_col, "--right-col", r$right_col,
               "--block-first-col", r$block_first_col, "--block-stride", r$block_stride,
               "--block-width", r$block_width,
               "--ghg-sheet", shQuote(r$ghg_check_sheet), "--ghg-range", r$ghg_check_range))
  check_acc_run_status(scenario)
  results <- read_acc_scenario(scenario)
  saveRDS(results, acc_results_rds(scenario))
  invisible(results)
}

# ---- Reading results back ----
acc_results_rds <- function(scenario) out_file("acc_results", paste0("acc_results_", scenario, ".rds"))

read_acc_run <- function(path) {
  m <- fread(path)
  check_acc_block(as.matrix(m), basename(path))
  out <- lapply(ACC_COMPONENTS, function(comp) {
    d <- m[, paste0(comp, "_", YEARS_AC), with = FALSE]
    setnames(d, as.character(YEARS_AC))
    d
  })
  setNames(out, ACC_COMPONENTS)
}

read_acc_scenario <- function(scenario) {
  runs <- cz_runs()$run_name
  out <- lapply(runs, function(rn) read_acc_run(file.path(acc_scenario_dir(scenario), paste0(rn, ".csv"))))
  setNames(out, runs)
}

load_acc_results <- function(scenario) {
  f <- acc_results_rds(scenario)
  stop_if_not(file.exists(f), "ACC results for '", scenario, "' not found; run scripts/05_acc_run_czs.R")
  readRDS(f)
}

read_ghg_multipliers <- function(scenario) {
  g <- fread(file.path(acc_scenario_dir(scenario), "ghg_multipliers.csv"), header = FALSE)
  setNames(as.numeric(unlist(g[2])), as.character(unlist(g[1])))
}
