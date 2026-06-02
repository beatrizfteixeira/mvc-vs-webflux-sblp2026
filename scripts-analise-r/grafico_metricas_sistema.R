#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))
if (length(commandArgs(trailingOnly = TRUE)) >= 1) {
  repo_root <- normalizePath(commandArgs(trailingOnly = TRUE)[1])
}

k6_results <- file.path(repo_root, "k6-performance-files", "results")
out_dir    <- file.path(repo_root, "graficos", "db-pg")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

CONFIGS <- list(
  list(label = "MVC 200t",  fw = "mvc", folder = "mvc_io_mvc_db_pg1500vus200t_20260517_214108", vus = 1500L, col = "#E63946"),
  list(label = "MVC 400t",  fw = "mvc", folder = "mvc_io_mvc_db_pg1500vus400t_20260518_000555", vus = 1500L, col = "#2DC653"),
  list(label = "MVC 800t",  fw = "mvc", folder = "mvc_io_mvc_db_pg1500vus800t_20260517_225210", vus = 1500L, col = "#F77F00"),
  list(label = "MVC 1500t", fw = "mvc", folder = "mvc_io_mvc_db_pg1500t_20260517_210303",       vus = 1500L, col = "#7B2FBE")
)

N_REPS        <- 3L
WARMUP_SECS   <- 60L
STEADY_SECS   <- 40L

read_metricas <- function(dir_path, fw, vus, r) {
  f <- file.path(dir_path, sprintf("metricas_%d_%s_%d.csv", vus, fw, r))
  if (!file.exists(f)) stop("Arquivo nao encontrado: ", f)
  dt <- read.csv(f, stringsAsFactors = FALSE)
  dt$t_rel <- dt$timestamp - min(dt$timestamp)
  dt$mem_rss_mb <- dt$mem_rss_kb / 1024
  dt$heap_used_mb <- dt$heap_used_kb / 1024
  dt$heap_cap_mb  <- dt$heap_capacity_kb / 1024
  dt
}

t_steady_start <- WARMUP_SECS
x_min          <- WARMUP_SECS - 20L

all_avgs <- list()
for (cfg in CONFIGS) {
  dir_path <- file.path(k6_results, cfg$folder)
  if (!dir.exists(dir_path)) {
    cat(sprintf("AVISO: pasta nao encontrada: %s\n", dir_path))
    next
  }
  cat(sprintf("Carregando %s...\n", cfg$label))
  reps <- lapply(seq_len(N_REPS), function(r) read_metricas(dir_path, cfg$fw, cfg$vus, r))

  all_t <- sort(unique(unlist(lapply(reps, function(d) d$t_rel))))
  mean_col <- function(col_name) {
    mat <- sapply(reps, function(d) approx(d$t_rel, d[[col_name]], xout = all_t, rule = 2)$y)
    rowMeans(mat, na.rm = TRUE)
  }
  all_avgs[[length(all_avgs) + 1]] <- list(
    label   = cfg$label,
    col     = cfg$col,
    t_rel   = all_t,
    cpu_pct = mean_col("cpu_pct"),
    threads = mean_col("threads_total")
  )

  reps_steady <- lapply(reps, function(d) d[d$t_rel >= t_steady_start, ])
  cat(sprintf("  Steady — CPU media: %.1f%%  max: %.1f%%  threads max: %d\n",
    mean(unlist(lapply(reps_steady, function(d) d$cpu_pct)), na.rm = TRUE),
    max(unlist(lapply(reps_steady, function(d) d$cpu_pct)), na.rm = TRUE),
    max(unlist(lapply(reps_steady, function(d) d$threads_total)), na.rm = TRUE)
  ))
}

x_max <- max(unlist(lapply(all_avgs, function(d) max(d$t_rel)))) + 2

png_out <- file.path(out_dir, "metricas_sistema_comparativo_mvc_threads.png")
png(png_out, width = 1800, height = 1000, res = 130)
layout(matrix(1:2, ncol = 1))
par(oma = c(3, 0, 4, 1))

draw_overlay_panel <- function(col_name, ylab, title) {
  all_vals <- unlist(lapply(all_avgs, function(d) d[[col_name]]))
  ylim <- c(0, max(all_vals, na.rm = TRUE) * 1.15)

  par(mar = c(2, 6, 2.8, 1.5))
  plot(NA, xlim = c(x_min, x_max), ylim = ylim,
    xlab = "", ylab = ylab,
    main = title, font.main = 2, cex.main = 1.05, las = 1, cex.axis = 0.88,
    panel.first = {
      grid(col = "gray92", lty = 1)
      rect(t_steady_start, ylim[1], x_max, ylim[2],
           col = adjustcolor("#FFF3CD", alpha.f = 0.5), border = NA)
      abline(v = t_steady_start, lty = 2, lwd = 1.5, col = "#CC8800")
    }
  )
  for (d in all_avgs) lines(d$t_rel, d[[col_name]], col = d$col, lwd = 2.5)
  text(t_steady_start + 1, ylim[2] * 0.96,
       "steady (1500 VUs)", col = "#CC8800", cex = 0.75, adj = 0, font = 2)
  legend("topleft",
    legend = sapply(all_avgs, function(d) d$label),
    col    = sapply(all_avgs, function(d) d$col),
    lwd = 2.5, bty = "n", cex = 0.88, inset = c(0.01, 0.01)
  )
}

draw_overlay_panel("cpu_pct",
  ylab  = "CPU do processo (%)\n100% = 1 core",
  title = "CPU — media das 3 repeticoes por configuracao de threads"
)
draw_overlay_panel("threads",
  ylab  = "Threads",
  title = "Threads JVM — media das 3 repeticoes por configuracao"
)

mtext("Tempo decorrido (s)", side = 1, outer = TRUE, line = 1.5, cex = 0.92)
mtext(
  "Metricas do processo Java — MVC (200/400/800/1500 threads) | PostgreSQL /api/io | 1500 VUs | media 3 reps",
  side = 3, outer = TRUE, line = 2.0, font = 2, cex = 1.0
)
dev.off()
cat(sprintf("\nPNG: %s\n", png_out))
cat("Concluido. Arquivos em:", out_dir, "\n")
