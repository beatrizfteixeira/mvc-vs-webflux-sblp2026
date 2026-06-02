#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

out_dir <- file.path(repo_root, "artigo-sblp", "figures")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

data <- data.frame(
  cenario  = c("MVC 250t", "MVC 500t", "MVC 750t", "MVC 1000t", "MVC 1250t", "MVC 1500t", "WebFlux",
               "MVC 750t",  "MVC 1000t", "MVC 1500t", "WebFlux"),
  fase     = c("A", "A", "A", "A", "A", "A", "A",
               "B", "B", "B", "B"),
  p50      = c(512.74, 205.84, 123.40, 133.09, 140.61, 147.39, 147.52,
               105.05, 103.74, 103.92, 105.85),
  p50_inf  = c(509.63, 204.92, 119.96, 120.18, 132.44, 135.88, 145.76,
               104.11, 103.23, 103.44, 105.37),
  p50_sup  = c(515.85, 206.75, 126.83, 146.00, 148.77, 158.89, 149.27,
               105.98, 104.24, 104.39, 106.33),
  p95      = c(527.42, 267.76, 218.03, 272.29, 317.49, 885.97, 257.01,
               218.67, 222.35, 224.50, 222.21),
  p95_inf  = c(508.77, 250.83, 210.10, 218.84, 289.02, 330.72, 248.90,
               210.59, 215.89, 222.09, 218.08),
  p95_sup  = c(546.06, 284.68, 225.96, 325.74, 345.96, 1441.22, 265.11,
               226.74, 228.80, 226.91, 226.34),
  stringsAsFactors = FALSE
)

cenario_levels <- c("MVC 250t", "MVC 500t", "MVC 750t", "MVC 1000t", "MVC 1250t", "MVC 1500t", "WebFlux")
data$cenario <- factor(data$cenario, levels = cenario_levels)

color_mvc <- "#2E5984"
color_wf  <- "#C04545"

plot_metric <- function(metric, lower, upper, ylab, filename, ylim = NULL) {
  pdf(file.path(out_dir, filename), width = 7.0, height = 3.6)
  par(mar = c(4.3, 4.2, 0.8, 0.5), mgp = c(2.7, 0.9, 0), las = 1, family = "sans")

  n_cen   <- length(cenario_levels)
  spacing <- 0.35
  positions_a <- seq_len(n_cen)
  positions_b <- positions_a + spacing
  xlim <- c(0.5, n_cen + 1)
  if (is.null(ylim)) {
    ylim <- range(c(data[[lower]], data[[upper]])) * c(0.95, 1.05)
  }

  plot(NA, xlim = xlim, ylim = ylim, xaxt = "n", yaxt = "n",
       xlab = "", ylab = ylab, bty = "l")
  axis(2)
  axis(1, at = positions_a + spacing/2,
       labels = sub("MVC ", "MVC\n", cenario_levels), cex.axis = 0.85, tick = FALSE)

  abline(h = pretty(ylim), col = "gray85", lty = "dotted")

  bar_width <- 0.13
  for (i in seq_len(n_cen)) {
    cen <- cenario_levels[i]
    rec_a <- data[data$cenario == cen & data$fase == "A", ]
    rec_b <- data[data$cenario == cen & data$fase == "B", ]
    color <- if (cen == "WebFlux") color_wf else color_mvc

    if (nrow(rec_a) == 1) {
      rect(positions_a[i] - bar_width, 0, positions_a[i] + bar_width, rec_a[[metric]],
           col = adjustcolor(color, alpha.f = 0.45), border = color)
      segments(positions_a[i], rec_a[[lower]], positions_a[i], rec_a[[upper]],
               lwd = 1.6, col = "gray20")
      segments(positions_a[i] - 0.07, rec_a[[lower]], positions_a[i] + 0.07, rec_a[[lower]], lwd = 1.6, col = "gray20")
      segments(positions_a[i] - 0.07, rec_a[[upper]], positions_a[i] + 0.07, rec_a[[upper]], lwd = 1.6, col = "gray20")
    }

    if (nrow(rec_b) == 1) {
      rect(positions_b[i] - bar_width, 0, positions_b[i] + bar_width, rec_b[[metric]],
           col = color, border = color)
      segments(positions_b[i], rec_b[[lower]], positions_b[i], rec_b[[upper]],
               lwd = 1.6, col = "gray20")
      segments(positions_b[i] - 0.07, rec_b[[lower]], positions_b[i] + 0.07, rec_b[[lower]], lwd = 1.6, col = "gray20")
      segments(positions_b[i] - 0.07, rec_b[[upper]], positions_b[i] + 0.07, rec_b[[upper]], lwd = 1.6, col = "gray20")
    }
  }

  legend("topright",
         legend = c("Fase A (4 vCPUs)", "Fase B (8 vCPUs)"),
         fill   = c(adjustcolor("#5A5A5A", alpha.f = 0.45), "#5A5A5A"),
         border = "#5A5A5A", bty = "n", cex = 0.85)

  dev.off()
  cat(sprintf("Gerado %s\n", file.path(out_dir, filename)))
}

plot_metric("p50", "p50_inf", "p50_sup",
            ylab = "Latencia P50 (ms)",
            filename = "fig_p50_fases.pdf",
            ylim = c(0, 560))

plot_metric("p95", "p95_inf", "p95_sup",
            ylab = "Latencia P95 (ms)",
            filename = "fig_p95_fases.pdf",
            ylim = c(0, 1500))

cat("\nGraficos gerados em ", out_dir, "\n")
