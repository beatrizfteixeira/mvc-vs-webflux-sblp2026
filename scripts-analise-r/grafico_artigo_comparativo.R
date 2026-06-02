#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

k6_results <- file.path(repo_root, "k6-performance-files", "results")
out_dir    <- file.path(repo_root, "graficos", "db-pg")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

WARMUP_SECS <- 60L
N_REPS      <- 3L
NUM_VCPUS   <- 4L
x_min       <- WARMUP_SECS - 20L

COLS <- c(
  "MVC 200t"  = "#E63946",
  "MVC 400t"  = "#2DC653",
  "MVC 800t"  = "#F77F00",
  "MVC 1500t" = "#7B2FBE",
  "WebFlux"   = "#2E86AB"
)

MVC_CFGS <- list(
  list(label = "MVC 200t",  fw = "mvc", folder = "mvc_io_mvc_db_pg1500vus200t_20260517_214108",  vus = 1500L, threads = 200L),
  list(label = "MVC 400t",  fw = "mvc", folder = "mvc_io_mvc_db_pg1500vus400t_20260518_000555",  vus = 1500L, threads = 400L),
  list(label = "MVC 800t",  fw = "mvc", folder = "mvc_io_mvc_db_pg1500vus800t_20260517_225210",  vus = 1500L, threads = 800L),
  list(label = "MVC 1500t", fw = "mvc", folder = "mvc_io_mvc_db_pg1500t_20260517_210303",        vus = 1500L, threads = 1500L)
)
WF_CFG <- list(label = "WebFlux", fw = "webflux",
               folder = "webflux_io_WEBFLUX_db_pg1500vus_20260518_002721", vus = 1500L)
ALL_CFGS <- c(MVC_CFGS, list(WF_CFG))

read_latency <- function(dir_path, fw, vus, r) {
  f <- file.path(dir_path, sprintf("io_%d_%s_%d.csv", vus, fw, r))
  if (!file.exists(f)) stop("Arquivo nao encontrado: ", f)
  read.csv(f, stringsAsFactors = FALSE)
}

read_metricas <- function(dir_path, fw, vus, r) {
  f <- file.path(dir_path, sprintf("metricas_%d_%s_%d.csv", vus, fw, r))
  if (!file.exists(f)) stop("Arquivo nao encontrado: ", f)
  dt <- read.csv(f, stringsAsFactors = FALSE)
  dt$t_rel      <- dt$timestamp - min(dt$timestamp)
  dt$mem_rss_mb <- dt$mem_rss_kb / 1024
  dt
}

lat_stats <- function(cfg, reps_idx = 2:3) {
  dir_path <- file.path(k6_results, cfg$folder)
  reps <- lapply(reps_idx, function(r) read_latency(dir_path, cfg$fw, cfg$vus, r))
  list(
    p50 = mean(sapply(reps, function(d) quantile(d$duration_ms, 0.50))),
    p95 = mean(sapply(reps, function(d) quantile(d$duration_ms, 0.95))),
    p99 = mean(sapply(reps, function(d) quantile(d$duration_ms, 0.99))),
    rps = mean(sapply(reps, function(d) nrow(d) / (max(d$timestamp) - min(d$timestamp))))
  )
}

mean_series <- function(cfg, col_name) {
  dir_path <- file.path(k6_results, cfg$folder)
  reps <- lapply(seq_len(N_REPS), function(r) read_metricas(dir_path, cfg$fw, cfg$vus, r))
  all_t <- sort(unique(unlist(lapply(reps, function(d) d$t_rel))))
  mat   <- sapply(reps, function(d) approx(d$t_rel, d[[col_name]], xout = all_t, rule = 2)$y)
  list(t_rel = all_t, vals = rowMeans(mat, na.rm = TRUE))
}

steady_mean <- function(series) mean(series$vals[series$t_rel >= WARMUP_SECS], na.rm = TRUE)

add_steady_region <- function(x_max, y_max) {
  rect(WARMUP_SECS, 0, x_max, y_max,
       col = adjustcolor("#FFF3CD", alpha.f = 0.45), border = NA)
  abline(v = WARMUP_SECS, lty = 2, lwd = 1.6, col = "#CC8800")
  text(WARMUP_SECS + 0.8, y_max * 0.97,
       "steady (1500 VUs)", col = "#CC8800", cex = 0.75, adj = 0, font = 2)
}

stagger_labels <- function(y_raw, y_max, min_gap_frac = 0.09) {
  ord   <- order(y_raw)
  y_adj <- y_raw[ord]
  gap   <- y_max * min_gap_frac
  for (i in seq(2, length(y_adj))) {
    if (y_adj[i] - y_adj[i - 1] < gap) y_adj[i] <- y_adj[i - 1] + gap
  }
  result <- numeric(length(y_raw))
  result[ord] <- y_adj
  result
}

cat("Gerando fig1_threads_rss_webflux_vs_mvc.png...\n")

cfg_mvc1500 <- MVC_CFGS[[4]]
cfg_wf      <- WF_CFG

threads_mvc <- mean_series(cfg_mvc1500, "threads_total")
threads_wf  <- mean_series(cfg_wf,      "threads_total")
rss_mvc     <- mean_series(cfg_mvc1500, "mem_rss_mb")
rss_wf      <- mean_series(cfg_wf,      "mem_rss_mb")

x_max <- max(c(max(threads_mvc$t_rel), max(threads_wf$t_rel))) + 2

png(file.path(out_dir, "fig1_threads_rss_webflux_vs_mvc.png"),
    width = 1800, height = 1100, res = 140)
layout(matrix(1:2, ncol = 1))
par(oma = c(3, 0, 4.5, 1))

for (info in list(
  list(mvc = threads_mvc, wf = threads_wf, ylab = "Threads (JVM)",
       title = "Threads ativas — WebFlux vs MVC 1500t"),
  list(mvc = rss_mvc,     wf = rss_wf,     ylab = "Memoria RSS (MB)",
       title = "Memoria RSS — WebFlux vs MVC 1500t")
)) {
  y_max <- max(c(info$mvc$vals, info$wf$vals), na.rm = TRUE) * 1.18
  par(mar = c(2, 6.5, 3, 2))
  plot(NA, xlim = c(x_min, x_max), ylim = c(0, y_max),
       xlab = "", ylab = info$ylab, main = info$title,
       font.main = 2, cex.main = 1.08, las = 1, cex.axis = 0.9,
       panel.first = { grid(col = "gray92", lty = 1); add_steady_region(x_max, y_max) })

  lines(info$mvc$t_rel, info$mvc$vals, col = COLS["MVC 1500t"], lwd = 2.8)
  lines(info$wf$t_rel,  info$wf$vals,  col = COLS["WebFlux"],   lwd = 2.8)

  mvc_end <- info$mvc$vals[length(info$mvc$vals)]
  wf_end  <- info$wf$vals[length(info$wf$vals)]
  y_adj   <- stagger_labels(c(mvc_end, wf_end), y_max, 0.10)
  x_lbl   <- x_max + 0.5

  for (k in 1:2) {
    cfg_k  <- list(cfg_mvc1500, cfg_wf)[[k]]
    col_k  <- c(COLS["MVC 1500t"], COLS["WebFlux"])[[k]]
    y_raw  <- c(mvc_end, wf_end)[k]
    sval   <- c(steady_mean(info$mvc), steady_mean(info$wf))[k]
    segments(x_max, y_raw, x_lbl + 0.2, y_adj[k],
             col = adjustcolor(col_k, 0.5), lwd = 1, xpd = TRUE)
    text(x_lbl + 0.4, y_adj[k],
         sprintf("%s\nmed=%.0f", cfg_k$label, sval),
         col = col_k, cex = 0.80, adj = 0, font = 2, xpd = TRUE)
  }
}

mtext("Tempo decorrido (s)", side = 1, outer = TRUE, line = 1.5, cex = 0.95)
mtext("Custo arquitetural — threads e memoria | PostgreSQL /api/io | 1500 VUs | media 3 reps",
      side = 3, outer = TRUE, line = 2.5, font = 2, cex = 1.0)
dev.off()
cat("  OK\n")

cat("Gerando fig2_latencia_barras.png...\n")

cat("  Calculando percentis (media reps 2+3)...\n")
stats_list <- lapply(ALL_CFGS, function(cfg) {
  s <- lat_stats(cfg)
  cat(sprintf("    %s: P50=%.0f  P95=%.0f  P99=%.0f  RPS=%.0f\n",
              cfg$label, s$p50, s$p95, s$p99, s$rps))
  s
})

labels  <- sapply(ALL_CFGS, function(c) c$label)
p50_v   <- sapply(stats_list, function(s) s$p50)
p95_v   <- sapply(stats_list, function(s) s$p95)
p99_v   <- sapply(stats_list, function(s) s$p99)
bar_mat <- rbind(P50 = p50_v, P95 = p95_v, P99 = p99_v)

bar_cols   <- c(P50 = "#4CAF50", P95 = "#FF9800", P99 = "#E63946")
y_max_bars <- max(bar_mat) * 1.22

png(file.path(out_dir, "fig2_latencia_barras.png"),
    width = 1800, height = 960, res = 140)
par(mar = c(5, 6, 4.5, 1.5))

bp <- barplot(bar_mat,
  beside      = TRUE,
  col         = bar_cols,
  border      = NA,
  names.arg   = labels,
  ylim        = c(0, y_max_bars),
  ylab        = "Latencia media (ms) — media reps 2+3",
  main        = "Latencia por cenario — P50 / P95 / P99 | PostgreSQL /api/io | 1500 VUs",
  font.main   = 2, cex.main = 1.05,
  las         = 1, cex.names = 0.92,
  legend.text = rownames(bar_mat),
  args.legend = list(x = "topright", bty = "n", cex = 0.9,
                     fill = bar_cols, border = NA, inset = c(0.01, 0.02))
)

for (i in seq_len(ncol(bar_mat))) {
  for (j in seq_len(nrow(bar_mat))) {
    text(bp[j, i], bar_mat[j, i] + y_max_bars * 0.012,
         sprintf("%.0f", bar_mat[j, i]),
         cex = 0.72, font = 2, col = "gray20")
  }
}

rps_vals <- sapply(stats_list, function(s) s$rps)
x_center <- colMeans(bp)
mtext(sprintf("RPS: %.0f", rps_vals), side = 1, at = x_center,
      line = 3.2, cex = 0.75, col = "gray30", font = 2)
mtext("RPS (requisicoes/s):", side = 1, at = bp[1, 1] - diff(bp[1, 1:2]) * 1.2,
      line = 3.2, cex = 0.75, col = "gray30", font = 2, adj = 1)

dev.off()
cat("  OK\n")

cat("Gerando fig3_curva_escalabilidade_mvc.png...\n")

mvc_threads  <- sapply(MVC_CFGS, function(c) c$threads)
mvc_p50      <- sapply(seq_along(MVC_CFGS), function(i) stats_list[[i]]$p50)
mvc_p95      <- sapply(seq_along(MVC_CFGS), function(i) stats_list[[i]]$p95)
wf_p50       <- stats_list[[5]]$p50
wf_p95       <- stats_list[[5]]$p95

y_max_sc <- max(c(mvc_p50, mvc_p95)) * 1.28

png(file.path(out_dir, "fig3_curva_escalabilidade_mvc.png"),
    width = 1600, height = 960, res = 140)
par(mar = c(5.5, 6, 4.5, 2))

plot(NA,
  xlim = c(100, 1600), ylim = c(0, y_max_sc),
  xlab = "server.tomcat.threads.max (configuracao do pool Tomcat)",
  ylab = "Latencia media (ms) — media reps 2+3",
  main = "Efeito do pool de threads na latencia MVC | PostgreSQL /api/io | 1500 VUs",
  font.main = 2, cex.main = 1.05, las = 1, xaxt = "n",
  panel.first = grid(col = "gray92", lty = 1)
)
axis(1, at = mvc_threads, labels = mvc_threads)

abline(h = wf_p50, lty = 2, lwd = 2.2, col = COLS["WebFlux"])
abline(h = wf_p95, lty = 2, lwd = 2.2, col = adjustcolor(COLS["WebFlux"], 0.55))

lines(mvc_threads, mvc_p50, col = "#E63946", lwd = 2.8, type = "b", pch = 19, cex = 1.4)
lines(mvc_threads, mvc_p95, col = "#E63946", lwd = 2.0, lty = 2,
      type = "b", pch = 21, bg = "white", cex = 1.3)

for (i in seq_along(mvc_threads)) {
  dy_50 <- if (mvc_p50[i] > y_max_sc * 0.5) -y_max_sc * 0.07 else y_max_sc * 0.05
  dy_95 <- if (mvc_p95[i] > y_max_sc * 0.8) -y_max_sc * 0.07 else y_max_sc * 0.05
  text(mvc_threads[i], mvc_p50[i] + dy_50, sprintf("%.0f", mvc_p50[i]),
       font = 2, cex = 0.82, col = "#E63946")
  text(mvc_threads[i], mvc_p95[i] + dy_95, sprintf("%.0f", mvc_p95[i]),
       font = 2, cex = 0.78, col = adjustcolor("#E63946", 0.75))
}

text(1520, wf_p50 + y_max_sc * 0.03,
     sprintf("WebFlux P50 = %.0fms", wf_p50),
     col = COLS["WebFlux"], cex = 0.80, adj = 0, font = 2, xpd = TRUE)
text(1520, wf_p95 + y_max_sc * 0.03,
     sprintf("WebFlux P95 = %.0fms", wf_p95),
     col = adjustcolor(COLS["WebFlux"], 0.75), cex = 0.78, adj = 0, font = 2, xpd = TRUE)

legend("topright",
  legend = c("MVC P50", "MVC P95", "WebFlux P50 (ref.)", "WebFlux P95 (ref.)"),
  col    = c("#E63946", "#E63946", COLS["WebFlux"], adjustcolor(COLS["WebFlux"], 0.55)),
  lwd    = c(2.8, 2.0, 2.2, 2.2),
  lty    = c(1, 2, 2, 2),
  pch    = c(19, 21, NA, NA),
  pt.bg  = c(NA, "white", NA, NA),
  bty = "n", cex = 0.88, inset = c(0.02, 0.02)
)

dev.off()
cat("  OK\n")

cat("\nTodos os graficos gerados em:", out_dir, "\n")
cat("  fig1_threads_rss_webflux_vs_mvc.png\n")
cat("  fig2_latencia_barras.png\n")
cat("  fig3_curva_escalabilidade_mvc.png\n")
