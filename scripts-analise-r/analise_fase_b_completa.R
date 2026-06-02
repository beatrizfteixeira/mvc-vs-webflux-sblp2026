#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

CONF <- 0.95

CONFIGS_B <- list(
  list(label = "MVC 250t (B)",  fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_upgrade_250t_20260523_050135",
       reps_use = 3:5),
  list(label = "MVC 500t (B)",  fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_upgrade_500t_20260523_180736",
       reps_use = 3:5),
  list(label = "MVC 750t (B)",  fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_750threads_20260521_184952",
       reps_use = 3:5),
  list(label = "MVC 1000t (B)", fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_1000threads_20260521_192716",
       reps_use = 3:5),
  list(label = "MVC 1250t (B)", fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_upgrade_1250t_20260523_052639",
       reps_use = 3:5),
  list(label = "MVC 1500t (B)", fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_1500threads_20260521_195107",
       reps_use = 3:5),
  list(label = "WebFlux (B)",   fw = "webflux",
       path = "k6-performance-files/results/webflux_io_webflux_db_pg_ec2_2xlarge-21-05_20260522_030516",
       reps_use = 3:5)
)

per_rep <- function(dir_path, fw, rep_idx) {
  final_io <- file.path(repo_root, dir_path, sprintf("io_1500_%s_%d.csv", fw, rep_idx))
  final_mt <- file.path(repo_root, dir_path, sprintf("metricas_1500_%s_%d.csv", fw, rep_idx))
  d  <- read.csv(final_io, stringsAsFactors = FALSE)
  mt <- read.csv(final_mt, stringsAsFactors = FALSE)
  final_q   <- quantile(d$duration_ms, c(0.50, 0.95, 0.99), names = FALSE)
  final_rps <- nrow(d) / (max(d$timestamp) - min(d$timestamp))
  final_st  <- tail(mt, 30)
  c(P50 = final_q[1], P95 = final_q[2], P99 = final_q[3], RPS = final_rps,
    CPU = median(final_st$cpu_pct),
    Thr = median(final_st$threads_total),
    RSS = median(final_st$mem_rss_kb) / 1024)
}

collect_cfg <- function(cfg) {
  rows <- lapply(cfg$reps_use, function(r) per_rep(cfg$path, cfg$fw, r))
  m <- do.call(rbind, rows)
  rownames(m) <- sprintf("%s/Rep%d", basename(cfg$path), cfg$reps_use)
  m
}

ic_t <- function(v, conf = 0.95) {
  n <- length(v); m <- mean(v)
  if (n < 2) return(c(mean = m, ic_inf = NA, ic_sup = NA))
  sdv <- sd(v); se <- sdv / sqrt(n)
  tc <- qt(1 - (1 - conf) / 2, df = n - 1)
  c(mean = m, ic_inf = m - tc * se, ic_sup = m + tc * se)
}

print_summary <- function(label, mtx) {
  cat(sprintf("\n--- %s (n=%d) ---\n", label, nrow(mtx)))
  for (m in c("P50","P95","RPS","CPU","RSS")) {
    ic <- ic_t(mtx[, m])
    cat(sprintf("  %-5s  %10.2f  [%10.2f ; %10.2f]\n",
                m, ic["mean"], ic["ic_inf"], ic["ic_sup"]))
  }
}

cat("===========================================================================\n")
cat("  FASE B COMPLETA (c7i.2xlarge, 8 vCPUs) - 6 cenarios\n")
cat("===========================================================================\n")

for (cfg in CONFIGS_B) {
  m <- collect_cfg(cfg)
  print_summary(cfg$label, m)
}

cat("\n===========================================================================\n")
cat("  CPU normalizada para 8 vCPUs (% do total disponivel)\n")
cat("  Como cpu_pct e medida em % por vCPU, dividimos por 8 e *100\n")
cat("===========================================================================\n")
for (cfg in CONFIGS_B) {
  m <- collect_cfg(cfg)
  cpu_per_vcpu <- mean(m[, "CPU"])
  cpu_norm <- cpu_per_vcpu / 8
  cat(sprintf("  %-18s  CPU/vCPU=%6.1f%%  CPU_total=%5.1f%%\n",
              cfg$label, cpu_per_vcpu, cpu_norm))
}
