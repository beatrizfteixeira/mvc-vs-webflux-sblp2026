#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

out_dir <- file.path(repo_root, "artigo-sblp", "figures")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

data <- data.frame(
  cenario = c("MVC 250t", "MVC 500t", "MVC 750t", "MVC 1000t", "MVC 1250t", "MVC 1500t", "WebFlux",
              "MVC 250t", "MVC 500t", "MVC 750t", "MVC 1000t", "MVC 1250t", "MVC 1500t", "WebFlux"),
  fase    = c("A","A","A","A","A","A","A", "B","B","B","B","B","B","B"),
  p95     = c(529.51, 272.66, 218.03, 272.29, 317.49, 885.97, 257.01,
              524.31, 275.46, 218.67, 222.35, 213.35, 224.50, 222.21),
  cpu     = c(31, 60, 76, 78, 79, 82, 86,
              14, 29, 36, 37, 38, 39, 48),
  stringsAsFactors = FALSE
)

color_mvc <- "#2E5984"
color_wf  <- "#C04545"

pdf(file.path(out_dir, "fig_tradeoff_p95_cpu.pdf"), width = 7.0, height = 4.2)

par(mar = c(4.2, 4.4, 1.0, 1.0), mgp = c(2.7, 0.9, 0),
    las = 1, family = "sans")

xlim <- c(20, 95)
ylim <- c(150, 1500)

plot(NA, xlim = xlim, ylim = ylim,
     xlab = "Utilizacao media de CPU (% do total disponivel)",
     ylab = "Latencia P95 (ms)",
     bty = "l")
abline(h = pretty(ylim), col = "gray85", lty = "dotted")
abline(v = pretty(xlim), col = "gray85", lty = "dotted")

for (i in seq_len(nrow(data))) {
  is_wf  <- data$cenario[i] == "WebFlux"
  is_a   <- data$fase[i] == "A"
  color  <- if (is_wf) color_wf else color_mvc
  pch_v  <- if (is_a) 21 else 19
  bg_v   <- if (is_a) "white" else color

  points(data$cpu[i], data$p95[i],
         pch = pch_v, bg = bg_v, col = color, cex = 1.6, lwd = 1.8)
}

label_data <- data.frame(
  cenario = c("MVC 250t", "MVC 500t", "MVC 750t", "MVC 1500t", "WebFlux",
              "MVC 250t", "MVC 500t", "MVC 750t", "WebFlux"),
  fase    = c("A","A","A","A","A", "B","B","B","B"),
  short   = c("250t", "500t", "750-1250t", "1500t", "WF",
              "250t", "500t", "750-1500t", "WF"),
  dx      = c(0, 0, 6, -2, 3, -4, -4, 5, 3),
  dy      = c(50, 35, 30, -55, -35, 0, 0, -45, 45),
  stringsAsFactors = FALSE
)

for (i in seq_len(nrow(label_data))) {
  row <- label_data[i, ]
  pt <- data[data$cenario == row$cenario & data$fase == row$fase, ]
  if (nrow(pt) == 1) {
    text(pt$cpu + row$dx, pt$p95 + row$dy,
         labels = row$short, cex = 0.72, col = "gray25")
  }
}

legend("topleft",
       legend = c("MVC (Fase A)", "MVC (Fase B)", "WebFlux (Fase A)", "WebFlux (Fase B)"),
       pch    = c(21, 19, 21, 19),
       pt.bg  = c("white", color_mvc, "white", color_wf),
       col    = c(color_mvc, color_mvc, color_wf, color_wf),
       pt.cex = 1.4, cex = 0.78, bty = "n",
       inset = c(0.02, 0.02))

dev.off()
cat(sprintf("Gerado %s\n", file.path(out_dir, "fig_tradeoff_p95_cpu.pdf")))
