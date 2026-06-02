#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

k6_results <- file.path(repo_root, "k6-performance-files", "results")
out_dir    <- file.path(repo_root, "graficos", "db-pg")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

N_REPS           <- 3L
WARMUP_SECS      <- 60L
NUM_VCPUS_ORIG   <- 4L
NUM_VCPUS_UPGRADE <- 8L

COL_ORIG <- "#2E86AB"
COL_UPG  <- "#E63946"

ORIGINAL <- list(
  list(label = "MVC 200t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus200t_20260517_214108",       vus = 1500L, threads = 200L),
  list(label = "MVC 400t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus400t_20260518_000555",       vus = 1500L, threads = 400L),
  list(label = "MVC 800t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus800t_20260517_225210",       vus = 1500L, threads = 800L),
  list(label = "MVC 1500t", fw = "mvc",     folder = "mvc_io_mvc_db_pg1500t_20260517_210303",             vus = 1500L, threads = 1500L),
  list(label = "WebFlux",   fw = "webflux", folder = "webflux_io_WEBFLUX_db_pg1500vus_20260518_002721",   vus = 1500L, threads = NA_integer_)
)

UPGRADE <- list(
  list(label = "MVC 200t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg_maquina_upgrade_config_200t_20260518_040239",    vus = 1500L, threads = 200L),
  list(label = "MVC 400t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg_maquina_upgrade_config_400t_20260518_042925",    vus = 1500L, threads = 400L),
  list(label = "MVC 800t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg_maquina_upgrade_config_800t_20260518_044159",    vus = 1500L, threads = 800L),
  list(label = "MVC 1500t", fw = "mvc",     folder = "mvc_io_mvc_db_pg_maquina_upgrade_config_1500t_20260518_045821",   vus = 1500L, threads = 1500L),
  list(label = "WebFlux",   fw = "webflux", folder = "webflux_io_webflux_db_pg_maquina_upgrade_config_20260518_051006", vus = 1500L, threads = NA_integer_)
)

pool_latency <- function(cfg) {
  dir_path <- file.path(k6_results, cfg$folder)
  reps <- lapply(seq_len(N_REPS), function(r) {
    f <- file.path(dir_path, sprintf("io_%d_%s_%d.csv", cfg$vus, cfg$fw, r))
    if (!file.exists(f)) stop("Arquivo nao encontrado: ", f)
    read.csv(f, stringsAsFactors = FALSE)
  })
  combined   <- do.call(rbind, reps)
  total_time <- sum(sapply(reps, function(d) max(d$timestamp) - min(d$timestamp)))
  list(
    p50 = quantile(combined$duration_ms, 0.50, names = FALSE),
    p95 = quantile(combined$duration_ms, 0.95, names = FALSE),
    p99 = quantile(combined$duration_ms, 0.99, names = FALSE),
    rps = nrow(combined) / total_time
  )
}

pool_cpu_steady <- function(cfg, num_vcpus) {
  dir_path <- file.path(k6_results, cfg$folder)
  vals <- unlist(lapply(seq_len(N_REPS), function(r) {
    f <- file.path(dir_path, sprintf("metricas_%d_%s_%d.csv", cfg$vus, cfg$fw, r))
    if (!file.exists(f)) stop("Arquivo nao encontrado: ", f)
    dt <- read.csv(f, stringsAsFactors = FALSE)
    dt$t_rel <- dt$timestamp - min(dt$timestamp)
    dt[dt$t_rel >= WARMUP_SECS, "cpu_pct"] / num_vcpus
  }))
  mean(vals, na.rm = TRUE)
}

pool_rss_steady <- function(cfg) {
  dir_path <- file.path(k6_results, cfg$folder)
  vals <- unlist(lapply(seq_len(N_REPS), function(r) {
    f <- file.path(dir_path, sprintf("metricas_%d_%s_%d.csv", cfg$vus, cfg$fw, r))
    dt <- read.csv(f, stringsAsFactors = FALSE)
    dt$t_rel <- dt$timestamp - min(dt$timestamp)
    dt[dt$t_rel >= WARMUP_SECS, "mem_rss_kb"] / 1024
  }))
  mean(vals, na.rm = TRUE)
}

pool_threads_steady <- function(cfg) {
  dir_path <- file.path(k6_results, cfg$folder)
  vals <- unlist(lapply(seq_len(N_REPS), function(r) {
    f <- file.path(dir_path, sprintf("metricas_%d_%s_%d.csv", cfg$vus, cfg$fw, r))
    dt <- read.csv(f, stringsAsFactors = FALSE)
    dt$t_rel <- dt$timestamp - min(dt$timestamp)
    dt[dt$t_rel >= WARMUP_SECS, "threads_total"]
  }))
  mean(vals, na.rm = TRUE)
}

cat("Calculando estatisticas (todas as reps pooladas)...\n")
labels <- sapply(ORIGINAL, function(c) c$label)

orig_stats <- lapply(seq_along(ORIGINAL), function(i) {
  s <- pool_latency(ORIGINAL[[i]])
  cat(sprintf("  [c7i.xlarge ] %s: P50=%.0f P95=%.0f P99=%.0f RPS=%.0f\n",
              ORIGINAL[[i]]$label, s$p50, s$p95, s$p99, s$rps))
  s
})

upg_stats <- lapply(seq_along(UPGRADE), function(i) {
  s <- pool_latency(UPGRADE[[i]])
  cat(sprintf("  [c7i.2xlarge] %s: P50=%.0f P95=%.0f P99=%.0f RPS=%.0f\n",
              UPGRADE[[i]]$label, s$p50, s$p95, s$p99, s$rps))
  s
})

p50_orig <- sapply(orig_stats, function(s) s$p50)
p95_orig <- sapply(orig_stats, function(s) s$p95)
p99_orig <- sapply(orig_stats, function(s) s$p99)
rps_orig <- sapply(orig_stats, function(s) s$rps)

p50_upg  <- sapply(upg_stats,  function(s) s$p50)
p95_upg  <- sapply(upg_stats,  function(s) s$p95)
p99_upg  <- sapply(upg_stats,  function(s) s$p99)
rps_upg  <- sapply(upg_stats,  function(s) s$rps)

cat("\nGerando upgrade_fig1_latencia_comparativo.png...\n")

y_max <- max(c(p50_orig, p50_upg, p95_orig, p95_upg, p99_orig, p99_upg)) * 1.28

draw_panel <- function(orig_v, upg_v, ptitle, ylab_str, show_rps = FALSE) {
  bar_mat <- rbind("c7i.xlarge (orig)" = orig_v, "c7i.2xlarge (upg)" = upg_v)
  bp <- barplot(bar_mat,
    beside     = TRUE,
    col        = c(COL_ORIG, COL_UPG),
    border     = NA,
    names.arg  = labels,
    ylim       = c(0, y_max),
    ylab       = ylab_str,
    main       = ptitle,
    font.main  = 2, cex.main = 0.98,
    las        = 1, cex.names = 0.88,
    legend.text = rownames(bar_mat),
    args.legend = list(x = "topright", bty = "n", cex = 0.85,
                       fill = c(COL_ORIG, COL_UPG), border = NA, inset = c(0.01, 0.02))
  )
  for (i in seq_len(ncol(bar_mat))) {
    for (j in seq_len(nrow(bar_mat))) {
      text(bp[j, i], bar_mat[j, i] + y_max * 0.013,
           sprintf("%.0f", bar_mat[j, i]),
           cex = 0.70, font = 2, col = "gray20")
    }
  }
  if (show_rps) {
    x_center <- colMeans(bp)
    mtext(sprintf("orig: %.0f rps", rps_orig), side = 1, at = x_center,
          line = 3.0, cex = 0.65, col = COL_ORIG, font = 2)
    mtext(sprintf("upg: %.0f rps",  rps_upg),  side = 1, at = x_center,
          line = 3.9, cex = 0.65, col = COL_UPG,  font = 2)
  }
}

png(file.path(out_dir, "upgrade_fig1_latencia_comparativo.png"),
    width = 2000, height = 1500, res = 140)
layout(matrix(1:3, ncol = 1))
par(oma = c(5, 0, 4, 1))

par(mar = c(2, 6.5, 3, 1.5))
draw_panel(p50_orig, p50_upg, "P50 (mediana)", "Latencia P50 (ms)")

par(mar = c(2, 6.5, 3, 1.5))
draw_panel(p95_orig, p95_upg, "P95", "Latencia P95 (ms)")

par(mar = c(6, 6.5, 3, 1.5))
draw_panel(p99_orig, p99_upg, "P99", "Latencia P99 (ms)", show_rps = TRUE)

mtext("Cenario", side = 1, outer = TRUE, line = 3.0, cex = 0.92)
mtext("Comparativo de latencia — c7i.xlarge vs c7i.2xlarge | PostgreSQL /api/io | 1500 VUs | 3 reps pooladas",
      side = 3, outer = TRUE, line = 2.0, font = 2, cex = 1.0)
dev.off()
cat("  OK\n")

cat("Gerando upgrade_fig2_escalabilidade.png...\n")

mvc_threads  <- c(200, 400, 800, 1500)
mvc_p50_orig <- p50_orig[1:4]
mvc_p50_upg  <- p50_upg[1:4]
mvc_p95_orig <- p95_orig[1:4]
mvc_p95_upg  <- p95_upg[1:4]
wf_p50_orig  <- p50_orig[5]
wf_p50_upg   <- p50_upg[5]

y_max_sc <- max(c(mvc_p50_orig, mvc_p50_upg, mvc_p95_orig, mvc_p95_upg)) * 1.35

wf_labels <- c(
  sprintf("WebFlux P50 orig = %.0fms", wf_p50_orig),
  sprintf("WebFlux P50 upg  = %.0fms", wf_p50_upg)
)
wf_y <- c(wf_p50_orig, wf_p50_upg)
wf_y_adj <- wf_y
if (abs(wf_y[1] - wf_y[2]) < y_max_sc * 0.06) {
  wf_y_adj[1] <- min(wf_y) - y_max_sc * 0.03
  wf_y_adj[2] <- min(wf_y) + y_max_sc * 0.03
}

png(file.path(out_dir, "upgrade_fig2_escalabilidade.png"),
    width = 1700, height = 960, res = 140)
par(mar = c(5.5, 6, 4.5, 2))

plot(NA,
  xlim = c(100, 1650), ylim = c(0, y_max_sc),
  xlab = "server.tomcat.threads.max",
  ylab = "Latencia poolada (ms) — 3 reps",
  main = "Efeito do pool de threads — c7i.xlarge vs c7i.2xlarge | PostgreSQL /api/io | 1500 VUs",
  font.main = 2, cex.main = 1.0, las = 1, xaxt = "n",
  panel.first = grid(col = "gray92", lty = 1)
)
axis(1, at = mvc_threads, labels = mvc_threads)

abline(h = wf_p50_orig, lty = 3, lwd = 1.6, col = adjustcolor(COL_ORIG, 0.6))
abline(h = wf_p50_upg,  lty = 3, lwd = 1.6, col = adjustcolor(COL_UPG,  0.6))

lines(mvc_threads, mvc_p50_orig, col = COL_ORIG, lwd = 2.8, type = "b", pch = 19, cex = 1.3)
lines(mvc_threads, mvc_p50_upg,  col = COL_UPG,  lwd = 2.8, type = "b", pch = 19, cex = 1.3)
lines(mvc_threads, mvc_p95_orig, col = COL_ORIG, lwd = 1.8, lty = 2, type = "b", pch = 21, bg = "white", cex = 1.1)
lines(mvc_threads, mvc_p95_upg,  col = COL_UPG,  lwd = 1.8, lty = 2, type = "b", pch = 21, bg = "white", cex = 1.1)

for (i in seq_along(mvc_threads)) {
  dy_o <- if ((mvc_p50_orig[i] - mvc_p50_upg[i]) < y_max_sc * 0.07) y_max_sc * 0.06 else y_max_sc * 0.05
  dy_u <- -y_max_sc * 0.06
  text(mvc_threads[i], mvc_p50_orig[i] + dy_o, sprintf("%.0f", mvc_p50_orig[i]),
       font = 2, cex = 0.78, col = COL_ORIG)
  text(mvc_threads[i], mvc_p50_upg[i]  + dy_u, sprintf("%.0f", mvc_p50_upg[i]),
       font = 2, cex = 0.78, col = COL_UPG)
}

text(1520, wf_y_adj[1] + y_max_sc * 0.02, wf_labels[1],
     col = adjustcolor(COL_ORIG, 0.85), cex = 0.75, adj = 0, font = 2, xpd = TRUE)
text(1520, wf_y_adj[2] + y_max_sc * 0.02, wf_labels[2],
     col = adjustcolor(COL_UPG,  0.85), cex = 0.75, adj = 0, font = 2, xpd = TRUE)

legend("topright",
  legend = c("c7i.xlarge P50", "c7i.2xlarge P50", "c7i.xlarge P95", "c7i.2xlarge P95"),
  col    = c(COL_ORIG, COL_UPG, COL_ORIG, COL_UPG),
  lwd    = c(2.8, 2.8, 1.8, 1.8),
  lty    = c(1, 1, 2, 2),
  pch    = c(19, 19, 21, 21),
  pt.bg  = c(NA, NA, "white", "white"),
  bty = "n", cex = 0.88, inset = c(0.02, 0.02)
)

dev.off()
cat("  OK\n")

cat("Gerando upgrade_fig3_cpu_rss_comparativo.png...\n")

cpu_orig <- sapply(seq_along(ORIGINAL), function(i) pool_cpu_steady(ORIGINAL[[i]], NUM_VCPUS_ORIG))
cpu_upg  <- sapply(seq_along(UPGRADE),  function(i) pool_cpu_steady(UPGRADE[[i]],  NUM_VCPUS_UPGRADE))
rss_orig <- sapply(seq_along(ORIGINAL), function(i) pool_rss_steady(ORIGINAL[[i]]))
rss_upg  <- sapply(seq_along(UPGRADE),  function(i) pool_rss_steady(UPGRADE[[i]]))

cat("  CPU steady (% maquina):\n")
for (i in seq_along(labels)) {
  cat(sprintf("    %s — orig: %.0f%%  upg: %.0f%%\n", labels[i], cpu_orig[i], cpu_upg[i]))
}
cat("  RSS steady (MB):\n")
for (i in seq_along(labels)) {
  cat(sprintf("    %s — orig: %.0fMB  upg: %.0fMB\n", labels[i], rss_orig[i], rss_upg[i]))
}

png(file.path(out_dir, "upgrade_fig3_cpu_rss_comparativo.png"),
    width = 1900, height = 1100, res = 140)
layout(matrix(1:2, ncol = 1))
par(oma = c(3, 0, 4, 1))

draw_metric_panel <- function(orig_v, upg_v, ptitle, ylab_str, fmt = "%.0f%%") {
  bar_mat <- rbind("c7i.xlarge (orig)" = orig_v, "c7i.2xlarge (upg)" = upg_v)
  y_max_m <- max(bar_mat) * 1.28
  par(mar = c(2, 7, 3, 1.5))
  bp <- barplot(bar_mat,
    beside     = TRUE,
    col        = c(COL_ORIG, COL_UPG),
    border     = NA,
    names.arg  = labels,
    ylim       = c(0, y_max_m),
    ylab       = ylab_str,
    main       = ptitle,
    font.main  = 2, cex.main = 0.98,
    las        = 1, cex.names = 0.88,
    legend.text = rownames(bar_mat),
    args.legend = list(x = "topright", bty = "n", cex = 0.85,
                       fill = c(COL_ORIG, COL_UPG), border = NA, inset = c(0.01, 0.02))
  )
  for (i in seq_len(ncol(bar_mat))) {
    for (j in seq_len(nrow(bar_mat))) {
      text(bp[j, i], bar_mat[j, i] + y_max_m * 0.014,
           sprintf(fmt, bar_mat[j, i]),
           cex = 0.70, font = 2, col = "gray20")
    }
  }
}

draw_metric_panel(cpu_orig, cpu_upg,
  "CPU da maquina — c7i.xlarge (4 vCPUs) vs c7i.2xlarge (8 vCPUs)",
  "Utilizacao CPU (%)\n100% = todos os vCPUs saturados",
  "%.0f%%")

draw_metric_panel(rss_orig, rss_upg,
  "Memoria RSS do processo Java",
  "RSS (MB)",
  "%.0fMB")

mtext("Cenario", side = 1, outer = TRUE, line = 1.2, cex = 0.92)
mtext("CPU e memoria — c7i.xlarge vs c7i.2xlarge | PostgreSQL /api/io | 1500 VUs | 3 reps pooladas",
      side = 3, outer = TRUE, line = 2.0, font = 2, cex = 1.0)
dev.off()
cat("  OK\n")

cat("\nTodos os graficos gerados em:", out_dir, "\n")
cat("  upgrade_fig1_latencia_comparativo.png\n")
cat("  upgrade_fig2_escalabilidade.png\n")
cat("  upgrade_fig3_cpu_rss_comparativo.png\n")
