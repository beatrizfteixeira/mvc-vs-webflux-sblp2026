#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

k6_results <- file.path(repo_root, "k6-performance-files", "results")
out_dir    <- file.path(repo_root, "graficos", "db-pg")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

CONFIGS <- list(
  list(label = "MVC 200t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus200t_20260517_214108",       vus = 1500L, col = "#E63946"),
  list(label = "MVC 400t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus400t_20260518_000555",       vus = 1500L, col = "#2DC653"),
  list(label = "MVC 800t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus800t_20260517_225210",       vus = 1500L, col = "#F77F00"),
  list(label = "MVC 1500t", fw = "mvc",     folder = "mvc_io_mvc_db_pg1500t_20260517_210303",             vus = 1500L, col = "#7B2FBE"),
  list(label = "WebFlux",   fw = "webflux", folder = "webflux_io_WEBFLUX_db_pg1500vus_20260518_002721",   vus = 1500L, col = "#2E86AB")
)

N_REPS       <- 3L
WARMUP_SECS  <- 60L
x_min        <- WARMUP_SECS - 20L
NUM_VCPUS    <- 4L

read_metricas <- function(dir_path, fw, vus, r) {
  f <- file.path(dir_path, sprintf("metricas_%d_%s_%d.csv", vus, fw, r))
  if (!file.exists(f)) stop("Arquivo nao encontrado: ", f)
  dt <- read.csv(f, stringsAsFactors = FALSE)
  dt$t_rel <- dt$timestamp - min(dt$timestamp)
  dt
}

all_series <- list()
for (cfg in CONFIGS) {
  dir_path <- file.path(k6_results, cfg$folder)
  if (!dir.exists(dir_path)) { cat("AVISO: pasta nao encontrada:", dir_path, "\n"); next }
  cat(sprintf("Carregando %s...\n", cfg$label))

  reps <- lapply(seq_len(N_REPS), function(r) read_metricas(dir_path, cfg$fw, cfg$vus, r))
  all_t <- sort(unique(unlist(lapply(reps, function(d) d$t_rel))))
  cpu_mat <- sapply(reps, function(d) approx(d$t_rel, d$cpu_pct / NUM_VCPUS, xout = all_t, rule = 2)$y)
  cpu_mean <- rowMeans(cpu_mat, na.rm = TRUE)

  steady_idx <- all_t >= WARMUP_SECS
  steady_mean <- mean(cpu_mean[steady_idx], na.rm = TRUE)
  steady_max  <- max(cpu_mean[steady_idx], na.rm = TRUE)

  all_series[[length(all_series) + 1]] <- list(
    label       = cfg$label,
    col         = cfg$col,
    t_rel       = all_t,
    cpu_mean    = cpu_mean,
    steady_mean = steady_mean,
    steady_max  = steady_max
  )
  cat(sprintf("  CPU steady — media: %.1f%%  max: %.1f%%\n", steady_mean, steady_max))
}

x_max    <- max(unlist(lapply(all_series, function(d) max(d$t_rel)))) + 2
all_cpu  <- unlist(lapply(all_series, function(d) d$cpu_mean))
y_max    <- max(all_cpu, na.rm = TRUE) * 1.18

png_out <- file.path(out_dir, "cpu_comparativo_mvc_threads_vs_webflux.png")
png(png_out, width = 1800, height = 900, res = 140)
par(mar = c(5, 6.5, 4, 10))

plot(NA,
  xlim = c(x_min, x_max), ylim = c(0, y_max),
  xlab = "Tempo decorrido (s)",
  ylab = sprintf("Utilizacao de CPU da maquina (%%)\n100%% = todos os %d vCPUs saturados", NUM_VCPUS),
  main = "Utilizacao de CPU da maquina — MVC (200/400/800/1500 threads) vs WebFlux | PostgreSQL /api/io | 1500 VUs",
  font.main = 2, cex.main = 1.05, las = 1, cex.axis = 0.9,
  panel.first = {
    grid(col = "gray92", lty = 1)
    rect(WARMUP_SECS, 0, x_max, y_max,
         col = adjustcolor("#FFF3CD", alpha.f = 0.45), border = NA)
    abline(v = WARMUP_SECS, lty = 2, lwd = 1.6, col = "#CC8800")
  }
)

text(WARMUP_SECS + 0.8, y_max * 0.985,
     "steady (1500 VUs)", col = "#CC8800", cex = 0.78, adj = 0, font = 2)

for (d in all_series) {
  lines(d$t_rel, d$cpu_mean, col = d$col, lwd = 2.8)
  abline(h = d$steady_mean, col = adjustcolor(d$col, alpha.f = 0.32), lty = 3, lwd = 1.2)
}

endpoints <- lapply(all_series, function(d) {
  list(
    label       = d$label,
    col         = d$col,
    x_end       = max(d$t_rel),
    y_end       = d$cpu_mean[length(d$cpu_mean)],
    steady_mean = d$steady_mean,
    steady_max  = d$steady_max
  )
})
endpoints <- endpoints[order(sapply(endpoints, function(e) e$y_end))]

min_gap <- y_max * 0.09
y_adj <- sapply(endpoints, function(e) e$y_end)
for (i in seq(2, length(y_adj))) {
  if (y_adj[i] - y_adj[i - 1] < min_gap) y_adj[i] <- y_adj[i - 1] + min_gap
}

x_label <- max(sapply(endpoints, function(e) e$x_end)) + 1
for (i in seq_along(endpoints)) {
  e <- endpoints[[i]]
  segments(e$x_end, e$y_end, x_label - 0.3, y_adj[i],
           col = adjustcolor(e$col, alpha.f = 0.55), lwd = 1, xpd = TRUE)
  text(x_label, y_adj[i],
       sprintf("%s\nmed=%.0f%%  max=%.0f%%", e$label, e$steady_mean, e$steady_max),
       col = e$col, cex = 0.78, adj = 0, font = 2, xpd = TRUE)
}

dev.off()
cat(sprintf("\nPNG: %s\n", png_out))
