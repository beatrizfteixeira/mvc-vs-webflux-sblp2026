#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

out_dir <- file.path(repo_root, "artigo-sblp", "figures")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cenario_levels <- c("MVC 250t", "MVC 500t", "MVC 750t",
                     "MVC 1000t", "MVC 1250t", "MVC 1500t", "WebFlux")

data <- data.frame(
  cenario = factor(c(
    "MVC 250t", "MVC 500t", "MVC 750t", "MVC 1000t", "MVC 1250t", "MVC 1500t", "WebFlux",
    "MVC 750t", "MVC 1000t", "MVC 1500t", "WebFlux"),
    levels = cenario_levels),
  fase = c("A","A","A","A","A","A","A", "B","B","B","B"),
  p95     = c(527.42, 267.76, 218.03, 272.29, 317.49, 885.97, 257.01,
              218.67, 222.35, 224.50, 222.21),
  p95_inf = c(508.77, 250.83, 210.10, 218.84, 289.02, 330.72, 248.90,
              210.59, 215.89, 222.09, 218.08),
  p95_sup = c(546.06, 284.68, 225.96, 325.74, 345.96, 1441.22, 265.11,
              226.74, 228.80, 226.91, 226.34),
  rps     = c(2427, 4853, 6110, 5583, 5118, 4186, 5674,
              6472, 6613, 6413, 6604),
  rps_inf = c(2041, 4823, 5787, 5175, 4725, 3844, 5605,
              6221, 6380, 5663, 6334),
  rps_sup = c(2812, 4884, 6434, 5991, 5511, 4527, 5742,
              6723, 6845, 7162, 6875),
  cpu     = c(30, 59, 76, 78, 79, 82, 86,
              36, 37, 39, 48),
  stringsAsFactors = FALSE
)

color_mvc <- "#2E5984"
color_wf  <- "#C04545"

pdf(file.path(out_dir, "fig_p95_rps_cpu_fases.pdf"), width = 7.0, height = 8.0)

par(mfrow = c(3, 1),
    mar = c(3.4, 4.2, 2.0, 0.6),
    mgp = c(2.6, 0.8, 0),
    las = 1, family = "sans")

draw_panel <- function(metric, lower, upper, ylab, ylim, show_ci, panel_label) {
  n_cen   <- length(cenario_levels)
  spacing <- 0.35
  positions_a <- seq_len(n_cen)
  positions_b <- positions_a + spacing
  xlim <- c(0.5, n_cen + 1)

  plot(NA, xlim = xlim, ylim = ylim, xaxt = "n", yaxt = "n",
       xlab = "", ylab = ylab, bty = "l")
  axis(2)
  axis(1, at = positions_a + spacing/2,
       labels = sub("MVC ", "MVC\n", cenario_levels),
       cex.axis = 0.85, tick = FALSE)
  abline(h = pretty(ylim), col = "gray85", lty = "dotted")

  mtext(panel_label, side = 3, adj = 0, line = 0.4, cex = 0.95, font = 2)

  bar_width <- 0.13
  for (i in seq_len(n_cen)) {
    cen <- cenario_levels[i]
    rec_a <- data[data$cenario == cen & data$fase == "A", ]
    rec_b <- data[data$cenario == cen & data$fase == "B", ]
    color <- if (cen == "WebFlux") color_wf else color_mvc

    if (nrow(rec_a) == 1) {
      rect(positions_a[i] - bar_width, 0,
           positions_a[i] + bar_width, rec_a[[metric]],
           col = adjustcolor(color, alpha.f = 0.45), border = color)
      if (show_ci && !is.null(lower)) {
        segments(positions_a[i], rec_a[[lower]],
                 positions_a[i], rec_a[[upper]], lwd = 1.5, col = "gray20")
        segments(positions_a[i] - 0.06, rec_a[[lower]],
                 positions_a[i] + 0.06, rec_a[[lower]], lwd = 1.5, col = "gray20")
        segments(positions_a[i] - 0.06, rec_a[[upper]],
                 positions_a[i] + 0.06, rec_a[[upper]], lwd = 1.5, col = "gray20")
      }
    }

    if (nrow(rec_b) == 1) {
      rect(positions_b[i] - bar_width, 0,
           positions_b[i] + bar_width, rec_b[[metric]],
           col = color, border = color)
      if (show_ci && !is.null(lower)) {
        segments(positions_b[i], rec_b[[lower]],
                 positions_b[i], rec_b[[upper]], lwd = 1.5, col = "gray20")
        segments(positions_b[i] - 0.06, rec_b[[lower]],
                 positions_b[i] + 0.06, rec_b[[lower]], lwd = 1.5, col = "gray20")
        segments(positions_b[i] - 0.06, rec_b[[upper]],
                 positions_b[i] + 0.06, rec_b[[upper]], lwd = 1.5, col = "gray20")
      }
    }
  }
}

draw_panel("p95", "p95_inf", "p95_sup",
           ylab = "Latencia P95 (ms)",
           ylim = c(0, 1500), show_ci = TRUE,
           panel_label = "(a) Latencia P95")

draw_panel("rps", "rps_inf", "rps_sup",
           ylab = "Vazao (req/s)",
           ylim = c(0, 7500), show_ci = TRUE,
           panel_label = "(b) Vazao (RPS)")

draw_panel("cpu", NULL, NULL,
           ylab = "Utilizacao de CPU (% do total)",
           ylim = c(0, 100), show_ci = FALSE,
           panel_label = "(c) Utilizacao de CPU")

par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
plot(0, 0, type = "n", bty = "n", xaxt = "n", yaxt = "n")
legend("top",
       legend = c("Fase A (4 vCPUs)", "Fase B (8 vCPUs)"),
       fill   = c(adjustcolor("#5A5A5A", alpha.f = 0.45), "#5A5A5A"),
       border = "#5A5A5A", bty = "n", cex = 0.85, horiz = TRUE)

dev.off()
cat(sprintf("Gerado %s\n", file.path(out_dir, "fig_p95_rps_cpu_fases.pdf")))
