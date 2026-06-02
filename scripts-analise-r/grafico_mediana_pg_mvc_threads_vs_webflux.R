#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root <- normalizePath(file.path(script_dir, ".."))
if (length(commandArgs(trailingOnly = TRUE)) >= 1) {
  repo_root <- normalizePath(commandArgs(trailingOnly = TRUE)[1])
}

k6_results <- file.path(repo_root, "k6-performance-files", "results")
out_dir <- file.path(repo_root, "graficos", "db-pg")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

configs <- data.frame(
  threads = c(200L, 400L, 800L, 1500L),
  dir = I(c(
    file.path(k6_results, "mvc_io_mvc_db_pg_20260515_103153"),
    file.path(k6_results, "mvc_io_mvc_db_pg400t_20260515_110934"),
    file.path(k6_results, "mvc_io_mvc_db_pg800t_20260515_112356"),
    file.path(k6_results, "mvc_io_mvc_db_pg1500t_20260515_113829")
  )),
  stringsAsFactors = FALSE
)

dir_webflux <- file.path(k6_results, "webflux_io_wf_db_pg_20260515_105017")
vus <- 1500L
n_reps <- 3L

median_rep <- function(csv_path) {
  if (!file.exists(csv_path)) stop("Ficheiro em falta: ", csv_path)
  d <- read.csv(csv_path, stringsAsFactors = FALSE)
  stats::median(d$duration_ms, na.rm = TRUE)
}

mean_of_rep_medians <- function(result_dir, fw_suffix) {
  meds <- numeric(n_reps)
  for (r in seq_len(n_reps)) {
    pat <- file.path(result_dir, sprintf("io_%d_%s_%d.csv", vus, fw_suffix, r))
    meds[r] <- median_rep(pat)
  }
  list(mean_p50 = mean(meds), rep_medians = meds)
}

rows <- list()
for (i in seq_len(nrow(configs))) {
  d <- configs$dir[[i]]
  if (!dir.exists(d)) stop("Pasta nao existe: ", d)
  s <- mean_of_rep_medians(d, "mvc")
  rows[[length(rows) + 1]] <- data.frame(
    grupo = "MVC",
    threads_tomcat = configs$threads[i],
    label = sprintf("MVC %dt", configs$threads[i]),
    mean_p50_ms = s$mean_p50,
    stringsAsFactors = FALSE
  )
}

if (!dir.exists(dir_webflux)) stop("Pasta WebFlux nao existe: ", dir_webflux)
s_wf <- mean_of_rep_medians(dir_webflux, "webflux")
rows[[length(rows) + 1]] <- data.frame(
  grupo = "WebFlux",
  threads_tomcat = NA_integer_,
  label = "WebFlux",
  mean_p50_ms = s_wf$mean_p50,
  stringsAsFactors = FALSE
)

tab <- do.call(rbind, rows)
tab$label <- factor(tab$label, levels = c(
  sprintf("MVC %dt", configs$threads),
  "WebFlux"
))

slug <- "mvc_pg_mediana_media3reps_threads_200_400_800_1500_vs_webflux"
csv_out <- file.path(out_dir, paste0(slug, ".csv"))
png_bars <- file.path(out_dir, paste0(slug, "_barras.png"))
png_line <- file.path(out_dir, paste0(slug, "_linha_mvc.png"))

write.csv(tab, csv_out, row.names = FALSE)
cat("CSV:", csv_out, "\n")
print(tab)

vals <- tab$mean_p50_ms
names_vals <- as.character(tab$label)
cols <- c("#E63946", "#E63946", "#E63946", "#E63946", "#2E86AB")

png(png_bars, width = 980, height = 660, res = 120)
par(mar = c(7.5, 5, 5, 1))
ylim <- c(0, max(vals) * 1.2)
bp <- barplot(
  vals,
  names.arg = names_vals,
  col = cols,
  border = NA,
  ylab = "Latencia em milissegundos (ms)",
  xlab = "Cenario (MVC: N = threads Tomcat; WebFlux: referencia)",
  main = "Latencia mediana (P50)",
  sub = sprintf("%d VUs | PostgreSQL /api/io | MVC (Tomcat threads.max) vs WebFlux", vus),
  ylim = ylim,
  las = 1,
  cex.names = 0.95,
  font.main = 2
)
text(bp, vals + max(vals) * 0.02, labels = sprintf("%.1f", vals), font = 2, cex = 0.95)
legend("topright", legend = c("MVC", "WebFlux"), fill = c("#E63946", "#2E86AB"), border = NA, bty = "n")
dev.off()
cat("PNG:", png_bars, "\n")

mvc_tab <- tab[tab$grupo == "MVC", ]
wf_y <- s_wf$mean_p50

png(png_line, width = 900, height = 680, res = 120)
par(mar = c(8.8, 5.2, 4.2, 2), xpd = FALSE)
y_top <- max(c(mvc_tab$mean_p50_ms, wf_y))
ylim <- c(0, y_top * 1.32)
plot(
  mvc_tab$threads_tomcat,
  mvc_tab$mean_p50_ms,
  type = "b",
  pch = 19,
  lwd = 2.2,
  col = "#E63946",
  xlab = "Eixo horizontal: numero de threads do Tomcat no MVC\n(server.tomcat.threads.max — valores 200, 400, 800, 1500)",
  ylab = "Eixo vertical: latencia em milissegundos (ms)",
  main = "MVC: efeito do threads.max na mediana (P50)",
  cex.lab = 0.98,
  sub = sprintf("%d VUs | endpoint /api/io (PostgreSQL)", vus),
  ylim = ylim,
  xaxt = "n",
  font.main = 2,
  panel.first = grid(nx = NA, ny = NULL, col = "gray92", lty = 1)
)
axis(1, at = mvc_tab$threads_tomcat)
abline(h = wf_y, lty = 2, lwd = 2.2, col = "#2E86AB")
points(mvc_tab$threads_tomcat, mvc_tab$mean_p50_ms, pch = 21, bg = "#E63946", cex = 1.25, lwd = 1.2)

legend(
  "topleft",
  legend = c(
    "MVC",
    sprintf("WebFlux (%.1f ms)", wf_y)
  ),
  col = c("#E63946", "#2E86AB"),
  lwd = 2.2,
  lty = c(1, 2),
  pch = c(19, NA),
  pt.cex = c(1.1, NA),
  bty = "n",
  inset = c(0.02, 0.02),
  cex = 0.95,
  seg.len = 2.2
)

y_scale <- y_top
for (i in seq_len(nrow(mvc_tab))) {
  xx <- mvc_tab$threads_tomcat[i]
  yy <- mvc_tab$mean_p50_ms[i]
  dy <- switch(
    as.character(i),
    "1" = 0.055 * y_scale,
    "2" = 0.055 * y_scale,
    "3" = -0.085 * y_scale,
    "4" = 0.11 * y_scale,
    0.05 * y_scale
  )
  text(xx, yy + dy, labels = sprintf("%.1f", yy), font = 2, cex = 0.88, col = "gray15")
}
dev.off()
cat("PNG:", png_line, "\n")
