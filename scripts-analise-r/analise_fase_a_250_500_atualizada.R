#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

CONFIGS <- list(
  list(label = "MVC 250t (A)",
       parts = list(
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_fase_a_250t_20260523_224516",
              reps = 1:5)
       ),
       reps_to_drop = 2),
  list(label = "MVC 500t (A)",
       parts = list(
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_fase_a_500t_20260523_192740",
              reps = 1:3),
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_fase_a_500t_20260523_193745",
              reps = 1:2)
       ),
       reps_to_drop = 2)
)

collect <- function(cfg) {
  rows <- list(); labs <- character(0); idx <- 0
  for (part in cfg$parts) {
    for (r in part$reps) {
      idx <- idx + 1
      io <- file.path(repo_root, part$path, sprintf("io_1500_mvc_%d.csv", r))
      mt <- file.path(repo_root, part$path, sprintf("metricas_1500_mvc_%d.csv", r))
      d  <- read.csv(io, stringsAsFactors = FALSE)
      mts <- read.csv(mt, stringsAsFactors = FALSE)
      qs  <- quantile(d$duration_ms, c(0.50, 0.95), names = FALSE)
      rps <- nrow(d) / (max(d$timestamp) - min(d$timestamp))
      cpu <- median(tail(mts, 30)$cpu_pct)
      rss <- median(tail(mts, 30)$mem_rss_kb) / 1024
      rows[[length(rows) + 1]] <- c(P50 = qs[1], P95 = qs[2], RPS = rps, CPU = cpu, RSS = rss)
      labs <- c(labs, sprintf("%s/Rep%d (parte %d)", basename(part$path), r, idx))
    }
  }
  m <- do.call(rbind, rows)
  rownames(m) <- labs
  m
}

ic_t <- function(v, conf = 0.95) {
  n <- length(v); m <- mean(v)
  if (n < 2) return(c(mean = m, ic_inf = NA, ic_sup = NA))
  sdv <- sd(v); se <- sdv / sqrt(n)
  tc <- qt(1 - (1 - conf) / 2, df = n - 1)
  c(mean = m, ic_inf = m - tc * se, ic_sup = m + tc * se)
}

cat("===========================================================================\n")
cat("  FASE A: 250t e 500t recoletados (3+2 reps cada)\n")
cat("===========================================================================\n\n")

for (cfg in CONFIGS) {
  m <- collect(cfg)
  cat(sprintf("\n--- %s (todas as reps: n=%d) ---\n", cfg$label, nrow(m)))
  for (i in seq_len(nrow(m))) {
    cat(sprintf("  %-65s P50=%7.2f  P95=%7.2f  RPS=%6.0f  CPU=%6.1f%%  RSS=%5.0fMB\n",
                rownames(m)[i], m[i,"P50"], m[i,"P95"], m[i,"RPS"], m[i,"CPU"], m[i,"RSS"]))
  }

  m_valid <- m[(cfg$reps_to_drop + 1):nrow(m), , drop = FALSE]
  cat(sprintf("\n  Reps validas apos descartar primeiras %d (n=%d):\n",
              cfg$reps_to_drop, nrow(m_valid)))
  for (metric in c("P50","P95","RPS","CPU","RSS")) {
    ic <- ic_t(m_valid[, metric])
    cat(sprintf("    %-5s  mean=%10.2f  IC=[%10.2f ; %10.2f]\n",
                metric, ic["mean"], ic["ic_inf"], ic["ic_sup"]))
  }
}

cat("\n===========================================================================\n")
cat("  CPU normalizada para 4 vCPUs (Fase A)\n")
cat("===========================================================================\n")
for (cfg in CONFIGS) {
  m <- collect(cfg)
  m_valid <- m[(cfg$reps_to_drop + 1):nrow(m), , drop = FALSE]
  cpu_per_vcpu <- mean(m_valid[, "CPU"])
  cpu_norm <- cpu_per_vcpu / 4
  cat(sprintf("  %-15s  CPU/vCPU=%6.1f%%  CPU_total=%5.1f%%\n",
              cfg$label, cpu_per_vcpu, cpu_norm))
}
