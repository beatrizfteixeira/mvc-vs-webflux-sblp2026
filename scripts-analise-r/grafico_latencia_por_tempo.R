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
  list(label = "MVC 200t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus200t_20260517_214108",  vus = 1500L, col = "#E63946"),
  list(label = "MVC 400t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus400t_20260518_000555",  vus = 1500L, col = "#2DC653"),
  list(label = "MVC 800t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus800t_20260517_225210",  vus = 1500L, col = "#F77F00"),
  list(label = "MVC 1500t", fw = "mvc",     folder = "mvc_io_mvc_db_pg1500t_20260517_210303",        vus = 1500L, col = "#7B2FBE"),
  list(label = "WebFlux",   fw = "webflux", folder = "webflux_io_WEBFLUX_db_pg1500vus_20260518_002721", vus = 1500L, col = "#2E86AB")
)

N_REPS   <- 3L
BIN_SECS <- 1L

read_rep <- function(dir_path, fw, vus, r) {
  f <- file.path(dir_path, sprintf("io_%d_%s_%d.csv", vus, fw, r))
  if (!file.exists(f)) stop("Arquivo nao encontrado: ", f)
  read.csv(f, stringsAsFactors = FALSE)
}

bin_latency <- function(dt, bin_secs = BIN_SECS) {
  t0   <- min(dt$timestamp)
  bins <- floor((dt$timestamp - t0) / bin_secs)
  ubins <- sort(unique(bins))
  data.frame(
    t_sec = ubins * bin_secs + bin_secs / 2,
    p50   = as.numeric(tapply(dt$duration_ms, bins, quantile, probs = 0.50, names = FALSE)),
    p95   = as.numeric(tapply(dt$duration_ms, bins, quantile, probs = 0.95, names = FALSE)),
    p99   = as.numeric(tapply(dt$duration_ms, bins, quantile, probs = 0.99, names = FALSE))
  )
}

shade <- function(hex, alpha) adjustcolor(hex, alpha.f = alpha)

all_data <- lapply(CONFIGS, function(cfg) {
  dir_path <- file.path(k6_results, cfg$folder)
  if (!dir.exists(dir_path)) stop("Pasta nao encontrada: ", dir_path)
  cat(sprintf("Carregando %s...\n", cfg$label))
  reps <- lapply(seq_len(N_REPS), function(r) {
    dt <- read_rep(dir_path, cfg$fw, cfg$vus, r)
    bin_latency(dt)
  })
  list(label = cfg$label, col = cfg$col, reps = reps)
})
cat("\n")

REP_ALPHAS <- c(0.35, 0.70, 1.0)
REP_LABELS <- c("Rep 1 (warmup)", "Rep 2", "Rep 3")

png_painel <- file.path(out_dir, "latencia_por_tempo_painel.png")
png(png_painel, width = 2400, height = 1500, res = 130)

layout(matrix(c(1, 2, 3, 4, 5, 6), nrow = 2, byrow = TRUE))
par(oma = c(3.5, 4, 4.5, 1))

for (i in seq_along(all_data)) {
  d <- all_data[[i]]

  all_p99_vals <- unlist(lapply(d$reps, function(r) r$p99))
  y_cap <- quantile(all_p99_vals, 0.995, na.rm = TRUE)
  y_max <- y_cap * 1.08
  x_max <- max(unlist(lapply(d$reps, function(r) max(r$t_sec))))

  par(mar = c(2.5, 3.5, 3.2, 1.2))
  plot(NA,
    xlim = c(0, x_max), ylim = c(0, y_max),
    xlab = "", ylab = "ms",
    main = d$label,
    las = 1, font.main = 2, cex.main = 1.15, cex.axis = 0.9,
    panel.first = {
      grid(col = "gray92", lty = 1)
      abline(h = seq(0, y_max, length.out = 6), col = "gray92", lty = 1)
    }
  )

  for (r in seq_along(d$reps)) {
    rep_d <- d$reps[[r]]
    col_r <- shade(d$col, REP_ALPHAS[r])
    lines(rep_d$t_sec, pmin(rep_d$p95, y_cap), col = col_r, lwd = 1.4, lty = 2)
    lines(rep_d$t_sec, pmin(rep_d$p50, y_cap), col = col_r, lwd = 2.2, lty = 1)
  }

  mtext(sprintf("y capturado em %.0fms (P99.5)", y_cap),
        side = 1, line = 1.5, cex = 0.62, col = "gray50")
}

par(mar = c(2.5, 3.5, 3.2, 1.2))
plot(NA, xlim = c(0, 1), ylim = c(0, 1), xaxt = "n", yaxt = "n",
     bty = "n", xlab = "", ylab = "", main = "Legenda", font.main = 2, cex.main = 1.15)

gray_base <- "#555555"
legend("center",
  legend = c(
    "P50 — Rep 1 (warmup)", "P50 — Rep 2", "P50 — Rep 3",
    "P95 — Rep 1 (warmup)", "P95 — Rep 2", "P95 — Rep 3"
  ),
  col = c(
    shade(gray_base, 0.35), shade(gray_base, 0.70), gray_base,
    shade(gray_base, 0.35), shade(gray_base, 0.70), gray_base
  ),
  lwd = c(2.2, 2.2, 2.2, 1.4, 1.4, 1.4),
  lty = c(1, 1, 1, 2, 2, 2),
  bty = "n", cex = 0.95, y.intersp = 1.35
)

mtext("Tempo decorrido (s)", side = 1, outer = TRUE, line = 2.0, cex = 0.95)
mtext("Latencia (ms)", side = 2, outer = TRUE, line = 2.5, cex = 0.95)
mtext(
  "Latencia por tempo — MVC (200/400/800/1500 threads) vs WebFlux | PostgreSQL /api/io | 1500 VUs",
  side = 3, outer = TRUE, line = 2.0, font = 2, cex = 1.05
)

dev.off()
cat("PNG painel:", png_painel, "\n")

mean_reps <- function(reps, idx, col_name) {
  selected <- reps[idx]
  all_t <- sort(unique(unlist(lapply(selected, function(r) r$t_sec))))
  mat <- sapply(selected, function(r) {
    approx(r$t_sec, r[[col_name]], xout = all_t, rule = 2)$y
  })
  list(t_sec = all_t, vals = rowMeans(mat))
}

overlay_stats <- lapply(all_data, function(d) {
  p50 <- mean_reps(d$reps, 2:3, "p50")
  p95 <- mean_reps(d$reps, 2:3, "p95")
  list(label = d$label, col = d$col, p50 = p50, p95 = p95)
})

make_overlay <- function(filepath, stat_name, title_suffix, y_cap_q = 0.998) {
  all_vals <- unlist(lapply(overlay_stats, function(d) d[[stat_name]]$vals))
  y_cap    <- quantile(all_vals, y_cap_q, na.rm = TRUE)
  x_max    <- max(unlist(lapply(overlay_stats, function(d) max(d[[stat_name]]$t_sec))))

  png(filepath, width = 1600, height = 900, res = 130)
  par(mar = c(5.5, 5.5, 4.5, 2))

  plot(NA,
    xlim = c(0, x_max), ylim = c(0, y_cap * 1.12),
    xlab = "Tempo decorrido (s)",
    ylab = "Latencia (ms)",
    main = sprintf("Latencia %s — todos os cenarios | media reps 2+3", title_suffix),
    las = 1, font.main = 2,
    panel.first = grid(col = "gray92", lty = 1)
  )

  for (d in overlay_stats) {
    vals <- pmin(d[[stat_name]]$vals, y_cap)
    lines(d[[stat_name]]$t_sec, vals, col = d$col, lwd = 2.8)
  }

  legend("topright",
    legend = sapply(overlay_stats, function(d) d$label),
    col    = sapply(overlay_stats, function(d) d$col),
    lwd    = 2.8, bty = "n", cex = 0.97, inset = c(0.01, 0.02)
  )

  dev.off()
  cat("PNG overlay:", filepath, "\n")
}

make_overlay(
  file.path(out_dir, "latencia_por_tempo_overlay_p50.png"),
  "p50", "P50 (mediana)"
)

make_overlay(
  file.path(out_dir, "latencia_por_tempo_overlay_p95.png"),
  "p95", "P95"
)

cat("\nConcluido. Arquivos em:", out_dir, "\n")
