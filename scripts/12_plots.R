source("R/setup.R")
library(patchwork)

# ---- Shared settings ----
have <- function(...) all(file.exists(c(...)))
save_fig <- function(p, name, width, height, dir = out_dir("figures"), dpi = FIG_DPI, pdf = TRUE) {
  ggsave(file.path(dir, name), p, width = width, height = height, dpi = dpi, bg = FIG_BG)
  if (pdf) {
    ggsave(file.path(dir, sub(".png", ".pdf", name, fixed = TRUE)), p,
           width = width, height = height, device = cairo_pdf, bg = FIG_BG)
  }
  log_step("saved ", name, if (pdf) " and PDF" else "")
}

YEAR_COLORS <- c("2019" = "#000000", "2020" = "#E69F00", "2021" = "#56B4E9", "2022" = "#009E73",
                 "2023" = "#0072B2", "2024" = "#D55E00", "2025" = "#CC79A7")
ACC_COLORS <- c("Energy" = "#1f77b4", "Generation" = "#ff7f0e", "Transmission" = "#2ca02c",
                "Distribution" = "#CC79A7", "Cap & Trade" = "#9467bd", "GHG Adder" = "#8c564b",
                "Ancillary Services" = "#e377c2", "Losses" = "#7f7f7f", "Methane Leakage" = "#bcbd22",
                "Air Quality Adder" = "#17becf")
SHAPE_VALS <- c(3, 17, 15, 16, 4, 8, 0, 1)

component_factor <- function(x) factor(COMPONENT_LABELS[x], levels = unname(COMPONENT_LABELS))

# ---- Scatter helpers (wealth transfer hours) ----
axis_style <- function(var, values) {
  is_time <- grepl("hr|hour|year", tolower(var))
  lbl <- if (max(abs(values), na.rm = TRUE) >= 1000 && !is_time) label_comma() else
    if (is_time) label_number(accuracy = 1, big.mark = "") else waiver()
  brk <- if (is_time) function(x) unique(floor(pretty(x))) else waiver()
  list(labels = lbl, breaks = brk)
}

plot_reg <- function(data, xvar, yvar, xname, yname) {
  ax <- axis_style(xvar, data[[xvar]])
  ay <- axis_style(yvar, data[[yvar]])
  ggplot(data, aes(x = .data[[xvar]], y = .data[[yvar]])) +
    geom_point(color = "#2c3e50", alpha = 0.8, size = 1) +
    scale_x_continuous(labels = ax$labels, breaks = ax$breaks) +
    scale_y_continuous(labels = ay$labels, breaks = ay$breaks) +
    theme_minimal(base_size = 14) +
    labs(x = xname, y = yname) +
    theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(color = "grey85"))
}

plot_reg_color_shape <- function(data, xvar, yvar, xname, yname) {
  ax <- axis_style(xvar, data[[xvar]])
  ay <- axis_style(yvar, data[[yvar]])
  d <- copy(as.data.table(data))
  d[, `:=`(Year_f = factor(Year), Hour_f = factor(OPR_HR, levels = sort(unique(OPR_HR))))]
  ggplot(d, aes(x = .data[[xvar]], y = .data[[yvar]], color = Hour_f, shape = Year_f)) +
    geom_point(alpha = 0.8, size = 2) +
    scale_x_continuous(labels = ax$labels, breaks = ax$breaks) +
    scale_y_continuous(labels = ay$labels, breaks = ay$breaks) +
    scale_color_viridis_d(name = "Operating hour", option = "plasma", end = 0.9, direction = -1) +
    scale_shape_manual(name = "Year", values = SHAPE_VALS[seq_len(nlevels(d$Year_f))]) +
    theme_minimal(base_size = 14) +
    labs(x = xname, y = yname) +
    theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(color = "grey85")) +
    guides(color = guide_legend(order = 1, override.aes = list(shape = 16, size = 2.5)),
           shape = guide_legend(order = 2, override.aes = list(size = 2.5, color = "black")))
}

plot_share <- function(shares, yvar, ylabel) {
  d <- copy(shares)
  d[, `:=`(Year_f = factor(Year), Hour_f = factor(OPR_HR, levels = sort(unique(OPR_HR))))]
  ggplot(d, aes(x = net, y = .data[[yvar]], color = Hour_f, shape = Year_f)) +
    geom_point(alpha = 0.85, size = 2) +
    scale_color_viridis_d(name = "Operating hour", option = "plasma", end = 0.9, direction = -1) +
    scale_shape_manual(name = "Year", values = SHAPE_VALS[seq_len(nlevels(d$Year_f))]) +
    scale_x_continuous(labels = comma_format()) +
    scale_y_continuous(labels = function(x) paste0(x, "%")) +
    theme_minimal(base_size = 14) +
    labs(x = "Net Load (MW)", y = ylabel) +
    theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(color = "grey85")) +
    guides(color = guide_legend(order = 1, override.aes = list(shape = 16, size = 3)),
           shape = guide_legend(order = 2, override.aes = list(size = 3, color = "black")))
}

# ---- Supply curve with segments (Figure 3 and hourly diagnostics) ----
plot_segments <- function(curve, seg, cleared, price, labels = FALSE, title = NULL, subtitle = NULL) {
  seg2 <- seg[segment == 2]
  seg3 <- seg[segment == 3]
  p <- ggplot(curve) +
    geom_segment(aes(x = Cumulative_MW_Start, xend = Cumulative_MW_End, y = PRICE, yend = PRICE),
                 linewidth = 1.1, alpha = 0.85) +
    geom_vline(xintercept = cleared, linetype = "solid") +
    geom_hline(yintercept = price, linetype = "solid") +
    geom_vline(xintercept = c(seg2$start_MW, seg2$end_MW, seg3$end_MW), linetype = "dashed",
               color = "darkgray", linewidth = 0.8) +
    geom_segment(data = seg, aes(x = start_MW, xend = end_MW, y = start_price,
                                 yend = start_price + avg_slope * (end_MW - start_MW)),
                 color = "red", linewidth = 1.2, inherit.aes = FALSE) +
    scale_y_continuous(labels = dollar_format(), limits = c(-155, NA)) +
    scale_x_continuous(labels = comma_format()) +
    theme_minimal() +
    labs(x = "Total Market Quantity (MW)", y = "Bid Price ($/MWh)", title = title, subtitle = subtitle)
  if (labels) {
    p <- p + geom_label(data = seg, aes(x = (start_MW + end_MW) / 2, y = (start_price + end_price) / 2,
                                        label = sprintf("Segment %d\nAvg: %.4f $/MW\n[%.4f, %.4f]",
                                                        segment, avg_slope, min_slope, max_slope)),
                        inherit.aes = FALSE, color = "black", fill = "white", alpha = 0.85, size = 2.2, vjust = -0.3)
  }
  p
}

# ---- Figure 1: modeling framework (diagram, no data) ----
framework_figure <- function() {
  box <- function(x0, x1, y0, y1, label, size, fill = "grey92", col = "grey15", lwd = 1.6, r = 0.12) {
    grid::gTree(children = grid::gList(
      grid::roundrectGrob(x = (x0 + x1) / 2, y = (y0 + y1) / 2, width = x1 - x0, height = y1 - y0,
                          r = grid::unit(r, "snpc"), gp = grid::gpar(fill = fill, col = col, lwd = lwd)),
      grid::textGrob(label, x = (x0 + x1) / 2, y = (y0 + y1) / 2,
                     gp = grid::gpar(fontsize = size, col = "black", lineheight = 1.05))))
  }
  link <- function(x0, y0, x1, y1, col = "black", lwd = 1) grid::segmentsGrob(x0, y0, x1, y1, gp = grid::gpar(col = col, lwd = lwd))
  top <- c(x0 = 0.35, x1 = 0.70, y0 = 0.81, y1 = 0.96)
  hub <- c(x = 0.53, y = top[["y0"]])
  kids <- list(
    ac   = c(x0 = 0.05, x1 = 0.275, y0 = 0.50, y1 = 0.66),
    pe   = c(x0 = 0.285, x1 = 0.505, y0 = 0.50, y1 = 0.66),
    stp  = c(x0 = 0.52, x1 = 0.735, y0 = 0.49, y1 = 0.64),
    voll = c(x0 = 0.755, x1 = 0.965, y0 = 0.26, y1 = 0.67)
  )
  subs <- list(
    ac = c(x0 = 0.05, x1 = 0.275, y0 = 0.10, y1 = 0.41),
    pe = c(x0 = 0.285, x1 = 0.505, y0 = 0.10, y1 = 0.41)
  )
  labels <- list(top = "1 MWh of load reduced", ac = "Avoided Cost\n(reference)",
                 pe = "Price Effect \u2192\nwealth transfer", stp = "Speed-to-power",
                 voll = "Value of Lost\nLoad /\nImproved\nreliability")
  sub_labels <- list(ac = "Energy, capacity,\ntransmission, distribution,\netc. calculated using CPUC\nACC method",
                     pe = "Lowers price for remaining\nload (calculated using\nCAISO supply bid curves)")
  mid <- function(b) (b[["x0"]] + b[["x1"]]) / 2
  grobs <- grid::gList(
    grid::roundrectGrob(x = 0.2775, y = 0.4, width = 0.505, height = 0.66, r = grid::unit(0.05, "snpc"),
                        gp = grid::gpar(fill = NA, col = "grey20", lty = "dashed", lwd = 1.6)),
    link(hub[["x"]], hub[["y"]], mid(kids$ac), kids$ac[["y1"]]),
    link(hub[["x"]], hub[["y"]], mid(kids$pe), kids$pe[["y1"]], col = "red", lwd = 2),
    link(hub[["x"]], hub[["y"]], mid(kids$stp), kids$stp[["y1"]]),
    link(hub[["x"]], hub[["y"]], mid(kids$voll), kids$voll[["y1"]]),
    link(mid(kids$ac), kids$ac[["y0"]], mid(subs$ac), subs$ac[["y1"]]),
    link(mid(kids$pe), kids$pe[["y0"]], mid(subs$pe), subs$pe[["y1"]]),
    box(top[["x0"]], top[["x1"]], top[["y0"]], top[["y1"]], labels$top, 15),
    box(kids$ac[["x0"]], kids$ac[["x1"]], kids$ac[["y0"]], kids$ac[["y1"]], labels$ac, 13),
    box(kids$pe[["x0"]], kids$pe[["x1"]], kids$pe[["y0"]], kids$pe[["y1"]], labels$pe, 13),
    box(kids$stp[["x0"]], kids$stp[["x1"]], kids$stp[["y0"]], kids$stp[["y1"]], labels$stp, 14, lwd = 2.2),
    box(kids$voll[["x0"]], kids$voll[["x1"]], kids$voll[["y0"]], kids$voll[["y1"]], labels$voll, 14, lwd = 2.2),
    box(subs$ac[["x0"]], subs$ac[["x1"]], subs$ac[["y0"]], subs$ac[["y1"]], sub_labels$ac, 8.5),
    box(subs$pe[["x0"]], subs$pe[["x1"]], subs$pe[["y0"]], subs$pe[["y1"]], sub_labels$pe, 8.5)
  )
  grid::gTree(children = grobs, vp = grid::viewport(width = 0.98, height = 0.96))
}
save_fig(framework_figure(), "Figure_1.png", 8, 3.4)

# ---- Figure 2: supply and demand curve uncertainty ----
if (have(out_file("wt", "curves.rds"), out_file("wt", "metrics.csv"), out_file("wt", "fig2_row.csv"))) {
  curves <- readRDS(out_file("wt", "curves.rds"))
  metrics <- fread(out_file("wt", "metrics.csv"))
  metrics[, start_time := with_tz(start_time, TZ_LOCAL)]
  rn <- fread(out_file("wt", "fig2_row.csv"))$fig2_row
  r <- metrics[row_num == rn]
  cu <- curves[[paste0("row_", rn)]]
  display <- c(sup_max = "Supply MSG & Intertie Max", sup_min = "Supply MSG & Intertie Min",
               sup_lower = "Supply Max (Intertie Calibrated)", sup_alt = "Supply Min (Intertie Calibrated)",
               sup_cal = "Supply Calibrated", dem_max = "Demand Max", dem_min = "Demand Min",
               dem_cal = "Demand Calibrated")
  colors <- setNames(c("#9ECAE1", "#3182BD", "#A1D99B", "#006D2C", "black", "#FC9272", "#A50F15", "#E6550D"), display)
  combined <- rbindlist(lapply(names(display), function(k) {
    d <- cu[[CURVE_NAMES[[k]]]]
    if (is.null(d) || nrow(d) == 0) return(NULL)
    as.data.table(d)[, .(PRICE, Cumulative_MW_Start, Cumulative_MW_End, curve = display[[k]])]
  }))
  combined[, curve := factor(curve, levels = display)]
  setorder(combined, curve, Cumulative_MW_Start)
  combined[, prev_PRICE := shift(PRICE, fill = PRICE[1]), by = curve]
  cleared <- r$Export + r$Load + r$vb_dem_clear
  price <- r$clearing_price
  lam_raw <- cu[[CURVE_NAMES[["sup_cal"]]]]$lambda_raw[1]
  p <- ggplot(combined) +
    geom_segment(aes(x = Cumulative_MW_Start, xend = Cumulative_MW_End, y = PRICE, yend = PRICE, color = curve),
                 linewidth = 1.1, alpha = 0.85, lineend = "round") +
    geom_segment(aes(x = Cumulative_MW_Start, xend = Cumulative_MW_Start, y = prev_PRICE, yend = PRICE, color = curve),
                 linewidth = 1.1, alpha = 0.85, lineend = "round") +
    geom_hline(yintercept = price, linetype = "solid") +
    geom_vline(xintercept = cleared, linetype = "solid") +
    scale_color_manual(values = colors, drop = TRUE) +
    scale_y_continuous(labels = dollar_format(), limits = c(-155, NA)) +
    scale_x_continuous(labels = comma_format()) +
    theme_minimal() +
    annotate("text", x = -Inf, y = price, label = glue(" SMEC: ${round(price, 2)}/MWh"),
             hjust = 0, vjust = -0.5, fontface = "bold") +
    annotate("text", x = cleared, y = -Inf, label = glue("{round(cleared, 1)} MW "),
             hjust = 0, vjust = -0.5, angle = 90, fontface = "bold") +
    labs(x = "Total Market Quantity (MW)", y = "Bid Price ($/MWh)", color = "Curve")
  if (!is.na(lam_raw) && (lam_raw < 0 || lam_raw > 1)) {
    p <- p + annotate("point", x = cleared, y = price, shape = 8, colour = "red", size = 6, stroke = 1.6)
  }
  cum_at <- function(cv, q) sum(cv$bid_MW[cv$PRICE <= q], na.rm = TRUE)
  A <- cum_at(cu[[CURVE_NAMES[["sup_alt"]]]], price)
  L <- cum_at(cu[[CURVE_NAMES[["sup_lower"]]]], price)
  lam_blue <- "#3182BD"
  lam_red <- "red"
  draw_key_lambda <- function(data, params, size) {
    grid::grobTree(
      grid::segmentsGrob(0.05, 0.5, 0.95, 0.5, gp = grid::gpar(col = lam_blue, lwd = 4.5 * .pt, lineend = "butt")),
      grid::segmentsGrob(0.05, 0.5, 0.45, 0.5, gp = grid::gpar(col = lam_red, lwd = 2 * .pt, lineend = "butt")))
  }
  p <- p +
    geom_segment(data = data.frame(x = A, xend = L, y = price, key = "lambda"),
                 aes(x = x, xend = xend, y = y, yend = y, linetype = key),
                 colour = lam_blue, linewidth = 4.5, key_glyph = draw_key_lambda, inherit.aes = FALSE) +
    geom_segment(data = data.frame(x = A, xend = cleared, y = price),
                 aes(x = x, xend = xend, y = y, yend = y),
                 colour = lam_red, linewidth = 2, inherit.aes = FALSE) +
    scale_linetype_manual(name = NULL, values = c(lambda = "solid"),
                          labels = expression(lambda ~ "(proportional ratio)")) +
    guides(color = guide_legend(order = 1),
           linetype = guide_legend(order = 2, keywidth = grid::unit(2.5, "lines")))
  save_fig(p, "Figure_2.png", 8, 5)
}

# ---- Figure 3 and hourly slope diagnostics ----
if (have(out_file("wt", "curves.rds"), out_file("wt", "master_t.csv"), out_file("wt", "metrics.csv"))) {
  curves <- readRDS(out_file("wt", "curves.rds"))
  master_t <- fread(out_file("wt", "master_t.csv"))
  metrics <- fread(out_file("wt", "metrics.csv"))
  metrics[, start_time := with_tz(start_time, TZ_LOCAL)]
  one_hour <- function(rn, labels) {
    seg <- master_t[row_num == rn]
    r <- metrics[row_num == rn]
    cleared <- r$Export + r$Load + r$vb_dem_clear
    curve <- curves[[paste0("row_", rn)]][[CURVE_NAMES[["sup_cal"]]]]
    if (!labels) return(plot_segments(curve, seg, cleared, r$clearing_price))
    plot_segments(curve, seg, cleared, r$clearing_price, labels = TRUE,
                  title = glue("Supply Curve & Slope Estimation: row_{rn}"),
                  subtitle = glue("Hour Start: {format(r$start_time, '%Y-%m-%d %H:%M:%S')}  |  Cleared: {round(cleared)} MW  |  ",
                                  "SMEC: ${round(r$clearing_price, 2)}  |  Floor: ${round(seg$floor_price[1])}  |  ",
                                  "Breakpoint: {round(seg$bp[1])} MW (SE {round(seg$bp_se[1])})"))
  }
  if (FIG3_ROW %in% master_t$row_num) save_fig(one_hour(FIG3_ROW, FALSE), "Figure_3.png", 8, 5)
  if (MAKE_HOURLY_DIAGNOSTIC_PLOTS) {
    for (rn in unique(master_t$row_num)) {
      save_fig(one_hour(rn, TRUE), paste0("slope_estimation_", rn, ".png"), 12, 7, dir = out_dir("hour_plots"), dpi = 150, pdf = FALSE)
    }
  }
}

# ---- Figures 4-5 and Figure B.4: peak hour selection ----
if (have(out_file("peak", "ranking_table.csv"))) {
  rk <- fread(out_file("peak", "ranking_table.csv"))
  bp_net <- fit_price_breakpoint(rk)$psi[1]
  rk[, Year := factor(Year)]

  p4 <- ggplot(rk[price_rank <= DURATION_PLOT_HOURS], aes(x = price_rank, y = price, color = Year)) +
    geom_line(linewidth = 1) +
    theme_minimal() +
    scale_x_continuous(breaks = seq(0, 100, 10)) +
    scale_color_manual(values = YEAR_COLORS) +
    labs(x = "Hour Rank of Year (1 = Most Expensive)", y = "Energy Price ($/MWh)", color = "Year") +
    theme(legend.position = "right", panel.grid.minor = element_blank())
  save_fig(p4, "Figure_4.png", 6, 5.2)

  scatter <- function(d, xvar, xlab, bp = NULL) {
    p <- ggplot(d, aes(x = .data[[xvar]], y = price, color = Year)) +
      geom_point() +
      labs(x = xlab, y = "Energy Price ($/MWh)", color = "Year") +
      theme_minimal() +
      scale_y_continuous(labels = label_comma()) +
      scale_color_manual(values = YEAR_COLORS) +
      scale_x_continuous(breaks = seq(0, 55000, 5000), labels = label_comma()) +
      theme(legend.position = "right")
    if (!is.null(bp)) {
      p <- p +
        geom_vline(xintercept = bp, linetype = "dotted", linewidth = 0.9)
    }
    p
  }
  p5a <- scatter(rk[gross_rank <= BREAKPOINT_TOP_N], "gross", "Gross Load (MW)")
  p5b <- scatter(rk[net_rank <= BREAKPOINT_TOP_N], "net", "System Net Load (MW)", bp = bp_net) + labs(y = NULL)
  p5 <- p5a + p5b + plot_layout(ncol = 2, guides = "collect") + plot_annotation(tag_levels = "a")
  save_fig(p5, "Figure_5.png", 9, 4)

  loads <- rbind(rk[net_rank <= DURATION_PLOT_HOURS, .(Rank = net_rank, Load = net, Year, Type = "Net Load")],
                 rk[gross_rank <= DURATION_PLOT_HOURS, .(Rank = gross_rank, Load = gross, Year, Type = "Gross Load")])
  pa4 <- ggplot(loads, aes(x = Rank, y = Load, color = Year)) +
    geom_line(linewidth = 1) +
    facet_wrap(~Type) +
    scale_color_manual(values = YEAR_COLORS) +
    scale_x_continuous(breaks = seq(0, 100, 10)) +
    theme_minimal(base_size = 14) +
    labs(x = "Hour Rank of Year (1 = Highest Load)", y = "Load (MW)", color = "Year") +
    scale_y_continuous(labels = label_comma()) +
    theme(legend.position = "bottom", strip.text = element_text(face = "bold", size = 11)) +
    guides(color = guide_legend(nrow = 1))
  save_fig(pa4, "Figure_B4.png", 10, 4.8)
}

# ---- Figure 6: overlap between peak hour definitions ----
if (have(out_file("peak", "overlap_summary.csv"))) {
  ov <- fread(out_file("peak", "overlap_summary.csv"))
  heatmap <- function(df, colors) {
    df <- copy(df)
    df[, `:=`(Metric1 = factor(Metric1, levels = names(DEFINITION_LABELS), labels = DEFINITION_LABELS),
              Metric2 = factor(Metric2, levels = names(DEFINITION_LABELS), labels = DEFINITION_LABELS))]
    ggplot(df, aes(x = Metric1, y = Metric2, fill = Overlap)) +
      geom_tile(color = "white", lwd = 1) +
      geom_text(aes(label = paste0(Overlap, "\n(", Year, ")")), color = "black", fontface = "bold", size = 4) +
      scale_fill_gradientn(colors = colors) +
      theme_minimal(base_size = 14) +
      labs(x = "", y = "", fill = "Overlap (Hours)") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 12, color = "black"),
            axis.text.y = element_text(size = 12, color = "black"),
            panel.grid = element_blank())
  }
  p6a <- heatmap(overlap_extremes(ov, "greatest"), c("#e5f5f9", "#2ca25f"))
  p6b <- heatmap(overlap_extremes(ov, "lowest"), c("#fee0d2", "#de2d26"))
  save_fig(p6a + p6b + plot_layout(ncol = 2) + plot_annotation(tag_levels = "a"), "Figure_6.png", 11, 4.4)
}

# ---- Figure 7 and Figure B.5: wealth transfer ----
if (have(out_file("wt", "combined_data.csv"))) {
  cd <- fread(out_file("wt", "combined_data.csv"))
  agg <- cd[, .(mean_est = mean(full_estimate, na.rm = TRUE),
                intra_lo = mean(full_lower_bound, na.rm = TRUE), intra_hi = mean(full_upper_bound, na.rm = TRUE),
                inter_lo = quantile(full_estimate, SLOPE_PROBS[1], na.rm = TRUE),
                inter_hi = quantile(full_estimate, SLOPE_PROBS[2], na.rm = TRUE)), by = Year]
  intra_lab <- "Intra-hour (p15-p85 slope)"
  inter_lab <- "Inter-hour (p15-p85 of hours)"
  bands <- rbind(agg[, .(Year, type = intra_lab, ymin = intra_lo, ymax = intra_hi)],
                 agg[, .(Year, type = inter_lab, ymin = inter_lo, ymax = inter_hi)])
  bands[, type := factor(type, levels = c(intra_lab, inter_lab))]
  p7 <- ggplot() +
    geom_point(data = cd, aes(factor(Year), full_estimate), alpha = 0.22, size = 1, color = "grey55",
               position = position_jitter(width = 0.15, height = 0, seed = SEED)) +
    geom_errorbar(data = bands, aes(factor(Year), ymin = ymin, ymax = ymax, color = type),
                  width = 0.22, linewidth = 1, position = position_dodge(width = 0.55)) +
    geom_point(data = agg, aes(factor(Year), mean_est), size = 2.6, color = "black") +
    scale_color_manual(values = setNames(c("#08519c", "#e6550d"), c(intra_lab, inter_lab)), name = NULL) +
    scale_y_continuous(labels = dollar_format()) +
    theme_minimal(base_size = 14) +
    labs(x = "Year", y = "Estimated Wealth Transfer ($/MWh)") +
    theme(legend.position = "bottom", axis.text.x = element_text(face = "bold", color = "black"),
          axis.text.y = element_text(color = "black"), panel.grid.major.x = element_blank())
  save_fig(p7, "Figure_7.png", 6.5, 5)

  pa5a <- plot_reg(cd, "clearing_price", "full_estimate", "Energy Clearing Price ($/MWh)", "Wealth Transfer ($/MWh reduced)")
  pa5b <- plot_reg(cd, "net", "full_estimate", "Net Load (MW)", NULL)
  save_fig(pa5a + pa5b + plot_layout(ncol = 2) + plot_annotation(tag_levels = "a"), "Figure_B5.png", 10, 4.4)

  # ---- Figure 10 and Figures B.7, B.8 and B.10: bidding behaviour ----
  panels <- list(plot_reg_color_shape(cd, "net", "vb_sup_clear", "Net Load (MW)", "Cleared VB Supply (MW)"),
                 plot_reg_color_shape(cd, "net", "Import", "Net Load (MW)", "Cleared Imports (MW)"),
                 plot_reg_color_shape(cd, "net", "eb_dem_clear", "Net Load (MW)", "Cleared EB Demand (MW)"))
  p10 <- wrap_plots(panels, ncol = 3) + plot_layout(guides = "collect") + plot_annotation(tag_levels = "a") &
    theme(legend.position = "bottom")
  save_fig(p10, "Figure_10.png", 11.25, 5)

  save_fig(plot_reg_color_shape(cd, "net", "vb_dem_clear", "Net Load (MW)", "Cleared VB Demand (MW)"),
           "Figure_B7.png", 6.5, 5)
  pa9a <- plot_reg_color_shape(cd, "net", "eb_dem", "Net Load (MW)", "Bid EB Demand (MW)")
  pa9b <- plot_reg_color_shape(cd, "net", "sb_dem_clear", "Net Load (MW)", "Cleared SB Demand (MW)")
  save_fig(pa9a + pa9b + plot_layout(ncol = 2, guides = "collect") + plot_annotation(tag_levels = "a"),
           "Figure_B8.png", 10.5, 4.8)
  save_fig(plot_reg_color_shape(cd, "net", "start_MW_3", "Net Load (MW)", "Segment 3 start (MW)"),
           "Figure_B10.png", 5.5, 5)
}

# ---- Figure 11 and Figure B.9: demand side and scarcity ----
if (have(out_file("wt", "demand_shares.csv"), out_file("wt", "scarcity.csv"))) {
  ds <- fread(out_file("wt", "demand_shares.csv"))
  sc <- fread(out_file("wt", "scarcity.csv"))
  p11a <- plot_share(ds, "consumer_share", "Consumers (% of cleared demand)")
  pa10a <- plot_share(ds, "export_share", "Exports (% of cleared demand)")
  pa10b <- plot_share(ds, "virtual_share", "Virtuals (% of cleared demand)")
  save_fig(pa10a + pa10b + plot_layout(ncol = 2, guides = "collect") + plot_annotation(tag_levels = "a"),
           "Figure_B9.png", 10.5, 4.8)
  sc[, `:=`(Year_f = factor(Year), Hour_f = factor(OPR_HR, levels = sort(unique(OPR_HR))))]
  p11b <- ggplot(sc, aes(net, mw_to_exit, color = Hour_f, shape = Year_f)) +
    geom_point(alpha = 0.85, size = 2) +
    scale_color_viridis_d(name = "Operating hour", option = "plasma", end = 0.9, direction = -1) +
    scale_shape_manual(name = "Year", values = SHAPE_VALS[seq_len(nlevels(sc$Year_f))]) +
    scale_x_continuous(labels = comma_format()) +
    scale_y_continuous(labels = comma_format()) +
    theme_minimal(base_size = 14) +
    labs(x = "Net Load (MW)", y = "MW reduction to Exit Segment 3") +
    theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(color = "grey85")) +
    guides(color = guide_legend(order = 1, override.aes = list(shape = 16, size = 3)),
           shape = guide_legend(order = 2, override.aes = list(size = 3, color = "black")))
  save_fig(p11a + p11b + plot_layout(ncol = 2, guides = "collect") + plot_annotation(tag_levels = "a"),
           "Figure_11.png", 10.5, 4.8)
}

# ---- Figure 8 and Figure B.6: avoided cost ----
if (have(out_file("ac", "ac_components_reference_by_iou.csv"))) {
  bars <- fread(out_file("ac", "ac_components_reference_by_iou.csv"))
  ranges <- fread(out_file("ac", "ac_definition_ranges.csv"))
  points <- fread(out_file("ac", "ac_scenario_totals.csv"))
  by_def <- fread(out_file("ac", "ac_components_all_definitions_by_iou.csv"))
  bars[, Year := as.character(Year)]
  ranges[, Year := as.character(Year)]
  points[, Year := as.character(Year)]
  by_def[, Year := as.character(Year)]
  bars[, Component := component_factor(component)]
  p8 <- ggplot() +
    geom_col(data = bars, aes(x = Year, y = PeakVal, fill = Component), width = 0.7) +
    geom_errorbar(data = ranges, aes(x = Year, ymin = MinVal, ymax = MaxVal), width = 0.3, color = "black", linewidth = 0.8) +
    geom_point(data = points, aes(x = Year, y = TotalVal, shape = Scenario), size = 2.5, color = "black",
               fill = "white", stroke = 1.1) +
    facet_wrap(~IOU, ncol = 3) +
    scale_y_continuous(labels = label_comma()) +
    scale_fill_manual(values = ACC_COLORS) +
    scale_shape_manual(values = c("TD0" = 22, "Gen250" = 24, "Gen750" = 25)) +
    theme_minimal(base_size = 14) +
    labs(y = "Average Value ($/MWh)", x = "Year", shape = "Scenario") +
    theme(legend.position = "right", strip.text = element_text(face = "bold", size = 12), panel.spacing = unit(1, "lines"),
          axis.text.x = element_text(angle = 45, hjust = 1))
  save_fig(p8, "Figure_8.png", 10.75, 5.5)

  gross <- by_def[Definition == "gross_load"]
  gross[, Component := component_factor(component)]
  pa6 <- ggplot(gross, aes(x = Year, y = PeakVal, fill = Component)) +
    geom_col() +
    facet_wrap(~IOU) +
    theme_minimal(base_size = 14) +
    scale_fill_manual(values = ACC_COLORS) +
    scale_y_continuous(labels = label_comma()) +
    labs(y = "Avg Value ($/MWh)", x = "Year") +
    theme(strip.text = element_text(face = "bold", size = 12))
  save_fig(pa6, "Figure_B6.png", 12, 5)
}

# ---- Figure 9: avoided cost vs wealth transfer by hour rank ----
if (have(out_file("ac", "statewide_ac_reference_hours.csv"), out_file("wt", "combined_data.csv"))) {
  ac <- fread(out_file("ac", "statewide_ac_reference_hours.csv"))[Year %in% YEARS_WT]
  wt <- fread(out_file("wt", "combined_data.csv"))
  ac <- ac[order(Year, -AC)][, .(Duration_Index = seq_len(.N), value = AC, Data_Source = "Avoided Cost"), by = Year]
  wt <- wt[order(Year, -full_estimate)][, .(Duration_Index = seq_len(.N), value = full_estimate, Data_Source = "Wealth Transfer"), by = Year]
  both <- rbind(ac, wt, use.names = TRUE)
  both[, Year := factor(Year)]
  p9 <- ggplot(both, aes(x = Duration_Index, y = value, color = Year, linetype = Data_Source)) +
    geom_line(linewidth = 1) +
    scale_color_manual(values = YEAR_COLORS) +
    scale_linetype_manual(values = c("Avoided Cost" = "solid", "Wealth Transfer" = "dashed")) +
    scale_y_continuous(labels = scales::comma) +
    theme_minimal(base_size = 14) +
    labs(x = "Hour Rank (Highest to Lowest)", y = "Economic Effect ($/MWh)", color = "Year", linetype = "Dataset") +
    theme(panel.grid.minor = element_blank(), legend.position = "right")
  save_fig(p9, "Figure_9.png", 7, 4)
}

# ---- Figures B.1-B.2: real bids from one hour of the DAM public bid file ----
appx_file <- if (is.null(APPX1_HOUR)) "" else bid_file_path(APPX1_HOUR$OPR_DT)
if (file.exists(appx_file)) {
  appx_hr <- hours_from_lookup(APPX1_HOUR$OPR_DT, APPX1_HOUR$OPR_HR)
  hour_bids <- as.data.table(dam_bids_for_hour(read_dam_bid_day(APPX1_HOUR$OPR_DT), appx_hr$start_time, appx_hr$end_time))
  ie_dir <- as.data.table(classify_intertie_directions(hour_bids))
  hour_label <- sprintf("%s HE%02d (%s-%s Pacific)", APPX1_HOUR$OPR_DT, as.integer(APPX1_HOUR$OPR_HR),
                        format(appx_hr$start_time, "%H:%M"), format(appx_hr$end_time, "%H:%M"))

  resource_points <- function(id, figure, expect_direction = NULL, sc = NULL) {
    b <- hour_bids[RESOURCEBID_SEQ == id]
    if (!is.null(sc)) b <- b[SCHEDULINGCOORDINATOR_SEQ == sc]
    stop_if_not(nrow(b) > 0, figure, ": resource ", id, if (!is.null(sc)) paste0(" (SC ", sc, ")"),
                " has no DAM energy bids in ", hour_label,
                ". Pick another resource with tools/find_example_bid_hour.R.")
    if (!is.null(expect_direction)) {
      d <- ie_dir[RESOURCEBID_SEQ == id, direction]
      stop_if_not(identical(d, expect_direction), figure, ": resource ", id, " is classified as ",
                  paste(d, collapse = "/"), ", not ", expect_direction, ", in ", hour_label)
    }
    if (sum(b$SELFSCHEDMW, na.rm = TRUE) > 0) {
      message(figure, ": resource ", id, " also self-schedules ", sum(b$SELFSCHEDMW, na.rm = TRUE),
              " MW; only its economic bid points are drawn")
    }
    pts <- b[!is.na(SCH_BID_XAXISDATA) & !is.na(SCH_BID_Y1AXISDATA)]
    pts[, config := cumsum(c(TRUE, diff(SCH_BID_XAXISDATA) < 0 | diff(SCH_BID_Y1AXISDATA) < 0))]
    pts[, `:=`(figure = figure, point = seq_len(.N))]
    pts[]
  }
  source_note <- function(pts) {
    if (!APPX_SHOW_SOURCE) return(NULL)
    sprintf("CAISO DAM public bids, %s\nSC %s | resource %s", hour_label,
            pts$SCHEDULINGCOORDINATOR_SEQ[1], pts$RESOURCEBID_SEQ[1])
  }
  intertie_plot <- function(pts) {
    ggplot(pts, aes(SCH_BID_XAXISDATA, SCH_BID_Y1AXISDATA)) +
      geom_step(direction = "hv", linewidth = 1.2, color = "royalblue") +
      scale_x_continuous(labels = comma_format()) +
      scale_y_continuous(labels = dollar_format()) +
      expand_limits(x = 0) +
      labs(x = "Cumulative Quantity (MW)", y = "Bid Price ($/MWh)", caption = source_note(pts)) +
      theme_minimal() +
      theme(panel.grid.minor = element_blank(), plot.caption.position = "plot",
            plot.caption = element_text(color = "grey40", size = 7, hjust = 0))
  }

  imp <- resource_points(APPX1_IMPORT_ID, "Figure B.1a", "IMPORT")
  exp_ <- resource_points(APPX1_EXPORT_ID, "Figure B.1b", "EXPORT")
  msg_pts <- resource_points(APPX2_MSG_ID, "Figure B.2",
                             sc = if (exists("APPX2_MSG_SC")) APPX2_MSG_SC else NULL)
  if (uniqueN(msg_pts$config) < 2) message("Figure B.2: resource ", APPX2_MSG_ID, " has only one configuration in ", hour_label)
  save_fig(intertie_plot(imp) + intertie_plot(exp_) + plot_layout(ncol = 2) + plot_annotation(tag_levels = "a"),
           "Figure_B1.png", 9, 3.5)

  msg_plot <- msg_pts[, if (SCH_BID_XAXISDATA[1] > 0) {
    .(SCH_BID_XAXISDATA = c(0, SCH_BID_XAXISDATA), SCH_BID_Y1AXISDATA = c(SCH_BID_Y1AXISDATA[1], SCH_BID_Y1AXISDATA))
  } else {
    .(SCH_BID_XAXISDATA, SCH_BID_Y1AXISDATA)
  }, by = config]
  pa2 <- ggplot(msg_plot, aes(SCH_BID_XAXISDATA, SCH_BID_Y1AXISDATA, color = factor(config), group = config)) +
    geom_step(direction = "hv", linewidth = 1.1) +
    scale_color_brewer(palette = "Dark2") +
    scale_x_continuous(labels = comma_format()) +
    scale_y_continuous(labels = dollar_format(accuracy = 1),
                       limits = c(0, max(msg_plot$SCH_BID_Y1AXISDATA, na.rm = TRUE))) +
    expand_limits(x = 0) +
    labs(x = "Cumulative Quantity (MW)", y = "Bid Price ($/MWh)", color = "Configuration", caption = source_note(msg_pts)) +
    theme_bw(base_size = 14) +
    theme(panel.border = element_blank(), panel.grid.minor = element_blank(), legend.key.width = unit(2, "lines"),
          legend.title = element_text(size = 16), plot.caption.position = "plot",
          plot.caption = element_text(color = "grey40", size = 9, hjust = 0))
  save_fig(pa2, "Figure_B2.png", 7, 5)

  fmt_t <- function(x) format(x, "%Y-%m-%d %H:%M")
  src <- rbindlist(list(imp, exp_, msg_pts), fill = TRUE)
  src <- merge(src, ie_dir, by = "RESOURCEBID_SEQ", all.x = TRUE, sort = FALSE)
  src[, config := fifelse(figure == "Figure B.2", config, NA_integer_)]
  src <- src[, .(figure, bid_file = basename(appx_file), OPR_DT = APPX1_HOUR$OPR_DT, OPR_HR = as.integer(APPX1_HOUR$OPR_HR),
                 hour_start = fmt_t(appx_hr$start_time), hour_end = fmt_t(appx_hr$end_time),
                 SCHEDULINGCOORDINATOR_SEQ, RESOURCEBID_SEQ, RESOURCE_TYPE, intertie_direction = direction, config, point,
                 STARTTIME = fmt_t(STARTTIME), STOPTIME = fmt_t(STOPTIME), SELFSCHEDMW, SCH_BID_XAXISDATA, SCH_BID_Y1AXISDATA,
                 SCH_BID_CURVETYPE)]
  setorder(src, figure, config, point)
  fwrite(src, out_file("tables", "appfig01_02_bid_sources.csv"))
  log_step("saved appfig01_02_bid_sources.csv (", nrow(src), " bid points, ", hour_label, ")")
} else {
  message("Figures B.1-B.2 skipped: no DAM bid file for APPX1_HOUR (", appx_file, ")")
}

# ---- Figure B.3: modal window width sensitivity ----
if (have(out_file("wt", "width_sweep.csv"))) {
  sw <- fread(out_file("wt", "width_sweep.csv"))[!is.na(bp)]
  sw[, d_bp := bp - bp[width == WIDTH_REF][1], by = row]
  sw <- sw[!is.na(d_bp)]
  pa3 <- ggplot(sw, aes(width, d_bp, group = row)) +
    geom_line(alpha = 0.2, color = "steelblue") +
    geom_hline(yintercept = 0, linetype = "dashed") +
    stat_summary(aes(group = 1), fun = median, geom = "line", color = "black", linewidth = 1.3) +
    scale_x_continuous(breaks = sort(unique(sw$width))) +
    scale_y_continuous(labels = comma_format()) +
    theme_minimal(base_size = 14) +
    labs(x = "Modal-window width ($)", y = "Breakpoint shift vs reference (MW)") +
    theme(panel.grid.minor = element_blank())
  save_fig(pa3, "Figure_B3.png", 6.5, 4.5)
}
