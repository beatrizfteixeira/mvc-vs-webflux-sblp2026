#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

k6_results <- file.path(repo_root, "k6-performance-files", "results")
out_dir    <- file.path(repo_root, "graficos", "db-pg", "fase-a-comparativo")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

N_REPS      <- 3L
WARMUP_SECS <- 60L

CONFIGS <- list(
  list(label = "MVC 200t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus200t_20260517_214108",     vus = 1500L, col = "#E63946"),
  list(label = "MVC 400t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus400t_20260518_000555",     vus = 1500L, col = "#2DC653"),
  list(label = "MVC 800t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus800t_20260517_225210",     vus = 1500L, col = "#F77F00"),
  list(label = "MVC 1500t", fw = "mvc",     folder = "mvc_io_mvc_db_pg1500t_20260517_210303",           vus = 1500L, col = "#7B2FBE"),
  list(label = "WebFlux",   fw = "webflux", folder = "webflux_io_WEBFLUX_db_pg1500vus_20260518_002721", vus = 1500L, col = "#2E86AB")
)

steady_mean <- function(cfg, col_name) {
  dir_path <- file.path(k6_results, cfg$folder)
  vals <- unlist(lapply(seq_len(N_REPS), function(r) {
    f <- file.path(dir_path, sprintf("metricas_%d_%s_%d.csv", cfg$vus, cfg$fw, r))
    dt <- read.csv(f, stringsAsFactors = FALSE)
    dt$t_rel <- dt$timestamp - min(dt$timestamp)
    dt[dt$t_rel >= WARMUP_SECS, col_name]
  }))
  mean(vals, na.rm = TRUE)
}

labels  <- sapply(CONFIGS, function(c) c$label)
cols    <- sapply(CONFIGS, function(c) c$col)
threads <- sapply(CONFIGS, function(cfg) steady_mean(cfg, "threads_total"))
rss     <- sapply(CONFIGS, function(cfg) steady_mean(cfg, "mem_rss_kb") / 1024)

cat("Valores computados (steady, media 3 reps):\n")
for (i in seq_along(labels)) {
  cat(sprintf("  %-12s  threads=%.0f  RSS=%.0fMB\n", labels[i], threads[i], rss[i]))
}

png(file.path(out_dir, "fig_threads_rss_barras.png"),
    width = 1800, height = 820, res = 140)

layout(matrix(1:2, nrow = 1))
par(oma = c(0, 0, 3.5, 0))

draw_bar <- function(vals, main, ylab, fmt, y_annot_frac = 0.025) {
  y_max <- max(vals) * 1.28
  par(mar = c(5, 6.5, 2.5, 1.5))
  bp <- barplot(vals,
    names.arg = labels,
    col       = cols,
    border    = NA,
    ylim      = c(0, y_max),
    main      = main,
    ylab      = ylab,
    las       = 1,
    cex.names = 0.92,
    cex.axis  = 0.88,
    font.main = 2,
    cex.main  = 1.0,
    panel.first = grid(nx = NA, ny = NULL, col = "gray92", lty = 1)
  )
  text(bp, vals + y_max * y_annot_frac,
       sprintf(fmt, vals),
       cex = 0.85, font = 2, col = "gray15")
  bp
}

invisible(draw_bar(threads,
  main  = "(a) Threads JVM ativas (fase steady)",
  ylab  = "Threads (media das 3 reps)",
  fmt   = "%.0f"))

invisible(draw_bar(rss,
  main  = "(b) Memoria RSS do processo Java (fase steady)",
  ylab  = "RSS (MB) — media das 3 reps",
  fmt   = "%.0fMB"))

mtext(
  "Custo de recursos — threads e memoria RSS | PostgreSQL /api/io | 1500 VUs | c7i.xlarge",
  side = 3, outer = TRUE, line = 1.8, font = 2, cex = 1.05
)

dev.off()
cat("\nPNG: ", file.path(out_dir, "fig_threads_rss_barras.png"), "\n")
