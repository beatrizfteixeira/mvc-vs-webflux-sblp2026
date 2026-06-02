#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

out_dir <- file.path(repo_root, "artigo-sblp", "figures")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cenario_levels <- c("MVC 250t", "MVC 500t", "MVC 750t",
                     "MVC 1000t", "MVC 1250t", "MVC 1500t", "WebFlux")
cenario_short  <- c("250t", "500t", "750t",
                     "1000t", "1250t", "1500t", "WF")

data <- data.frame(
  cenario = factor(c(
    "MVC 250t", "MVC 500t", "MVC 750t", "MVC 1000t", "MVC 1250t", "MVC 1500t", "WebFlux",
    "MVC 250t", "MVC 500t", "MVC 750t", "MVC 1000t", "MVC 1250t", "MVC 1500t", "WebFlux"),
    levels = cenario_levels),
  fase = c("A","A","A","A","A","A","A", "B","B","B","B","B","B","B"),
  p95     = c(529.51, 272.66, 218.03, 272.29, 317.49, 885.97, 257.01,
              524.31, 275.46, 218.67, 222.35, 213.35, 224.50, 222.21),
  p95_inf = c(526.41, 272.31, 210.10, 218.84, 289.02, 330.72, 248.90,
              522.55, 272.62, 210.59, 215.89, 193.54, 222.09, 218.08),
  p95_sup = c(532.61, 273.00, 225.96, 325.74, 345.96, 1441.22, 265.11,
              526.07, 278.31, 226.74, 228.80, 233.16, 226.91, 226.34),
  rps     = c(2454, 4851, 6110, 5583, 5118, 4186, 5674,
              2456, 4875, 6472, 6613, 6640, 6413, 6604),
  rps_inf = c(2449, 4835, 5787, 5175, 4725, 3844, 5605,
              2456, 4875, 6221, 6380, 6574, 5663, 6334),
  rps_sup = c(2459, 4867, 6434, 5991, 5511, 4527, 5742,
              2456, 4875, 6723, 6845, 6706, 7162, 6875),
  stringsAsFactors = FALSE
)

color_mvc <- "#2E5984"
color_wf  <- "#C04545"

pdf(file.path(out_dir, "fig_p95_rps_fases.pdf"), width = 8.6, height = 5.4)

layout(matrix(c(1, 2, 3, 3), ncol = 2, byrow = TRUE),
       heights = c(1, 0.10))

par(mar = c(3.8, 5.0, 2.4, 0.8),
    mgp = c(3.0, 0.8, 0),
    las = 1, family = "sans",
    cex.axis = 1.05, cex.lab = 1.15)

draw_panel <- function(metric, lower, upper, ylab, ylim, panel_label,
                       clip_top = NULL, clip_marker_data = NULL) {
  n_cen   <- length(cenario_levels)
  spacing <- 0.46
  positions_a <- seq_len(n_cen) - spacing/2
  positions_b <- seq_len(n_cen) + spacing/2
  xlim <- c(0.25, n_cen + 0.75)

  plot(NA, xlim = xlim, ylim = ylim, xaxt = "n", yaxt = "n",
       xlab = "", ylab = ylab, bty = "l")
  axis(2, cex.axis = 1.05)
  text(x = seq_len(n_cen),
       y = par("usr")[3] - 0.04 * diff(ylim),
       labels = cenario_short,
       xpd = NA, cex = 1.05, adj = c(0.5, 1))
  abline(h = pretty(ylim), col = "gray85", lty = "dotted")

  mtext(panel_label, side = 3, adj = 0, line = 0.6,
        cex = 1.1, font = 2)

  bar_width   <- 0.17
  whisker_w   <- 0.10
  whisker_lwd <- 2.6

  draw_bar_with_ci <- function(x, value, lo, hi, fill_color, border_color,
                                clipped_at, hatch = FALSE) {
    bar_top <- if (!is.null(clipped_at) && value > clipped_at) clipped_at else value
    if (hatch) {
      rect(x - bar_width, 0, x + bar_width, bar_top,
           col = "white", border = border_color, lwd = 1.8)
      rect(x - bar_width, 0, x + bar_width, bar_top,
           col = border_color, border = border_color, lwd = 1.8,
           density = 22, angle = 45)
    } else {
      rect(x - bar_width, 0, x + bar_width, bar_top,
           col = fill_color, border = border_color, lwd = 1.8)
    }

    if (!is.null(clipped_at) && value > clipped_at) {
      jag_h <- 0.025 * diff(ylim)
      jag_w <- bar_width
      jag_x <- c(x - jag_w, x - jag_w*0.6, x - jag_w*0.2,
                 x + jag_w*0.2, x + jag_w*0.6, x + jag_w)
      jag_y <- c(clipped_at,
                 clipped_at + jag_h,
                 clipped_at,
                 clipped_at + jag_h,
                 clipped_at,
                 clipped_at + jag_h)
      polygon(c(jag_x, x + jag_w, x - jag_w),
              c(jag_y, clipped_at + jag_h*1.6, clipped_at + jag_h*1.6),
              col = if (hatch) "white" else fill_color,
              border = border_color, lwd = 1.8)
      if (hatch) {
        polygon(c(jag_x, x + jag_w, x - jag_w),
                c(jag_y, clipped_at + jag_h*1.6, clipped_at + jag_h*1.6),
                col = border_color, border = border_color, lwd = 1.8,
                density = 22, angle = 45)
      }
      segments(x - jag_w, clipped_at + jag_h*0.5,
               x + jag_w, clipped_at + jag_h*0.5,
               col = border_color, lwd = 0.6, lty = "dotted")
    }

    lo_v <- max(lo, 0)
    hi_v <- if (!is.null(clipped_at)) min(hi, clipped_at) else hi
    if (hi_v > lo_v) {
      segments(x, lo_v, x, hi_v, lwd = whisker_lwd, col = "gray15")
      segments(x - whisker_w, lo_v, x + whisker_w, lo_v,
               lwd = whisker_lwd, col = "gray15")
      if (is.null(clipped_at) || hi <= clipped_at) {
        segments(x - whisker_w, hi_v, x + whisker_w, hi_v,
                 lwd = whisker_lwd, col = "gray15")
      }
    }
  }

  highlighted_idx <- c(1, 6, 7)

  for (i in seq_len(n_cen)) {
    cen <- cenario_levels[i]
    rec_a <- data[data$cenario == cen & data$fase == "A", ]
    rec_b <- data[data$cenario == cen & data$fase == "B", ]
    is_highlight <- i %in% highlighted_idx
    base_color <- if (cen == "WebFlux") color_wf else color_mvc
    color <- if (is_highlight) base_color else "#A8B0BA"

    if (nrow(rec_a) == 1) {
      draw_bar_with_ci(positions_a[i],
                       rec_a[[metric]], rec_a[[lower]], rec_a[[upper]],
                       fill_color   = color,
                       border_color = color,
                       clipped_at   = clip_top,
                       hatch        = TRUE)
    }

    if (nrow(rec_b) == 1) {
      draw_bar_with_ci(positions_b[i],
                       rec_b[[metric]], rec_b[[lower]], rec_b[[upper]],
                       fill_color   = color,
                       border_color = color,
                       clipped_at   = clip_top,
                       hatch        = FALSE)
    }
  }

  invisible(clip_marker_data)
}

clip_top_p95 <- 400
clip_markers_p95 <- data.frame(
  x  = 6,
  y_label = 380,
  value = 885.97,
  lo    = 330.72,
  hi    = 1441.22
)

draw_panel("p95", "p95_inf", "p95_sup",
           ylab = "Latencia P95 (ms)",
           ylim = c(0, clip_top_p95),
           panel_label = "(a) Latencia P95",
           clip_top = clip_top_p95,
           clip_marker_data = clip_markers_p95)

draw_panel("rps", "rps_inf", "rps_sup",
           ylab = "Vazao (req/s)",
           ylim = c(0, 7500),
           panel_label = "(b) Vazao (RPS)")

par(mar = c(0, 0, 0, 0))
plot.new()
legend("center",
       legend = c("Fase A (4 vCPUs)", "Fase B (8 vCPUs)",
                  "MVC", "WebFlux"),
       fill    = c("#5A5A5A", "#5A5A5A", color_mvc, color_wf),
       density = c(22, NA, NA, NA),
       angle   = c(45, NA, NA, NA),
       border  = c("#5A5A5A", "#5A5A5A", color_mvc, color_wf),
       bty = "n", cex = 1.1, horiz = TRUE,
       inset = 0)

dev.off()
cat(sprintf("Gerado %s\n", file.path(out_dir, "fig_p95_rps_fases.pdf")))
