#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

out_dir <- file.path(repo_root, "artigo-sblp", "figures")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

mvc <- data.frame(
  threads = c(250, 500, 750, 1000, 1250, 1500),
  p95_a     = c(529.51, 272.66, 218.03, 272.29, 317.49, 885.97),
  p95_a_inf = c(526.41, 272.31, 210.10, 218.84, 289.02, 330.72),
  p95_a_sup = c(532.61, 273.00, 225.96, 325.74, 345.96, 1441.22),
  p95_b     = c(524.31, 275.46, 218.67, 222.35, 213.35, 224.50),
  p95_b_inf = c(522.55, 272.62, 210.59, 215.89, 193.54, 222.09),
  p95_b_sup = c(526.07, 278.31, 226.74, 228.80, 233.16, 226.91)
)

wf <- list(
  p95_a     = 257.01, p95_a_inf = 248.90, p95_a_sup = 265.11,
  p95_b     = 222.21, p95_b_inf = 218.08, p95_b_sup = 226.34
)

color_mvc <- "#2E5984"
color_wf  <- "#A0202A"
fill_mvc  <- adjustcolor(color_mvc, alpha.f = 0.18)
fill_wf   <- adjustcolor(color_wf,  alpha.f = 0.22)

pdf(file.path(out_dir, "fig_p95_fases_linha.pdf"), width = 8.6, height = 4.2)

layout(matrix(c(1, 2, 3, 3), ncol = 2, byrow = TRUE),
       heights = c(1, 0.12))

par(mar = c(4.0, 5.0, 2.6, 4.5),
    mgp = c(2.8, 0.7, 0),
    las = 1, family = "sans",
    cex.axis = 1.0, cex.lab = 1.1)

ylim <- c(130, 980)
clip_top <- 950
xlim <- range(mvc$threads) + c(-100, 100)

draw_panel <- function(p95_col, p95_inf_col, p95_sup_col,
                       wf_mean, wf_inf, wf_sup,
                       panel_label, label_below = c(),
                       label_xshift = list()) {
  plot(NA, xlim = xlim, ylim = ylim,
       xlab = "Pool de threads do MVC",
       ylab = "Latencia P95 (ms)",
       xaxt = "n", yaxt = "n", bty = "l")
  axis(1, at = mvc$threads, cex.axis = 0.95)
  axis(2, cex.axis = 1.0)
  abline(h = pretty(ylim), col = "gray88", lty = "dotted")

  mtext(panel_label, side = 3, adj = 0, line = 0.8,
        cex = 1.05, font = 2)

  rect(xlim[1], wf_inf, xlim[2], wf_sup,
       col = fill_wf, border = NA)
  abline(h = wf_mean, col = color_wf, lwd = 3.0, lty = "dashed")
  wf_lbl <- sprintf("WebFlux\n%.0f ms", wf_mean)
  text(xlim[2] + diff(xlim) * 0.02, wf_mean, wf_lbl,
       col = color_wf, cex = 0.85, pos = 4, offset = 0.1,
       font = 2, xpd = NA)

  y_inf <- pmin(mvc[[p95_inf_col]], clip_top)
  y_sup <- pmin(mvc[[p95_sup_col]], clip_top)
  polygon(c(mvc$threads, rev(mvc$threads)),
          c(y_inf, rev(y_sup)),
          col = fill_mvc, border = NA)

  y_mean <- pmin(mvc[[p95_col]], clip_top)
  lines(mvc$threads, y_mean,
        col = color_mvc, lwd = 2.4)
  points(mvc$threads, y_mean,
         pch = 21, bg = "white", col = color_mvc,
         lwd = 2.0, cex = 1.3)

  for (k in seq_along(mvc$threads)) {
    x <- mvc$threads[k]
    val <- mvc[[p95_col]][k]
    lbl <- sprintf("%.0f", val)
    if (val > clip_top) {
      next
    }
    xshift <- if (!is.null(label_xshift[[as.character(k)]]))
                 label_xshift[[as.character(k)]] else 0
    if (k %in% label_below) {
      text(x + xshift, val - 38, lbl, cex = 0.85, col = color_mvc, font = 2)
    } else {
      text(x + xshift, val + 32, lbl, cex = 0.85, col = color_mvc, font = 2)
    }
  }

  is_clipped <- mvc[[p95_col]] > clip_top
  if (any(is_clipped)) {
    idx <- which(is_clipped)
    for (k in idx) {
      x <- mvc$threads[k]
      lbl <- sprintf("%.0f ms", mvc[[p95_col]][k])
      arrows(x, clip_top - 60, x, clip_top - 8,
             length = 0.08, angle = 30, lwd = 1.8, col = color_mvc)
      text(x, clip_top - 70, lbl, pos = 1, offset = 0.1,
           cex = 0.85, col = color_mvc, font = 2)
    }
  }
}

draw_panel("p95_a", "p95_a_inf", "p95_a_sup",
           wf$p95_a, wf$p95_a_inf, wf$p95_a_sup,
           "(a) Fase A: 4 vCPUs",
           label_below = c(2, 3, 4),
           label_xshift = list("5" = 80))

draw_panel("p95_b", "p95_b_inf", "p95_b_sup",
           wf$p95_b, wf$p95_b_inf, wf$p95_b_sup,
           "(b) Fase B: 8 vCPUs",
           label_below = c(3, 4, 5, 6),
           label_xshift = list("2" = 80))

par(mar = c(0, 0, 0, 0))
plot.new()
legend("center",
       legend = c("MVC (linha = media, faixa = IC95%)",
                  "WebFlux (linha = media, faixa = IC95%)"),
       col    = c(color_mvc, color_wf),
       lty    = c("solid", "dashed"),
       lwd    = c(2.4, 2.2),
       pch    = c(21, NA),
       pt.bg  = c("white", NA),
       pt.cex = c(1.3, NA),
       bty = "n", cex = 1.0, horiz = TRUE,
       inset = 0)

dev.off()
cat(sprintf("Gerado %s\n", file.path(out_dir, "fig_p95_fases_linha.pdf")))
