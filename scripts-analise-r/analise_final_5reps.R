#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

out_dir <- file.path(repo_root, "analises-r", "output", "final")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

CONF   <- 0.95

CONFIGS <- list(
  list(label = "MVC 250t",  fw = "mvc", n_reps = 3, descarte = 1,
       path = "k6-performance-files/results/20-05/mvc_io_mvc_db_pg_new_20_05_250threads_20260521_012239",
       reps_use = 2:3),
  list(label = "MVC 500t",  fw = "mvc", n_reps = 3, descarte = 1,
       path = "k6-performance-files/results/20-05/mvc_io_mvc_db_pg_new_20_05_500threads_20260521_014055",
       reps_use = 2:3),
  list(label = "MVC 750t",  fw = "mvc", n_reps = 5, descarte = 2,
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_750threads_20260521_030812",
       reps_use = 3:5),
  list(label = "MVC 1000t", fw = "mvc", n_reps = 5, descarte = 2,
       path = c(
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1000threads_20260521_033217",
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1000threads_20260521_115138"
       ),
       reps_use = list(3:5, 3:5)),
  list(label = "MVC 1250t", fw = "mvc", n_reps = 5, descarte = 2,
       path = c(
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1250threads_20260521_034930",
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1250threads_20260521_134006"
       ),
       reps_use = list(3:5, 3:5)),
  list(label = "MVC 1500t", fw = "mvc", n_reps = 5, descarte = 2,
       path = c(
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1500threads_20260521_040621",
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1500threads_20260521_140002"
       ),
       reps_use = list(3:5, 3:5)),
  list(label = "WebFlux", fw = "webflux", n_reps = 3, descarte = 1,
       path = c(
         "k6-performance-files/results/20-05/webflux/webflux_io_webflux_db_pg_new_20_05_20260521_023649",
         "k6-performance-files/results/webflux_io_webflux_db_pg_new_20_05_21-05_20260521_153748"
       ),
       reps_use = list(2:3, 2:4))
)

cfg_batches <- function(cfg) {
  final_paths <- cfg$path
  final_reps  <- cfg$reps_use
  if (!is.list(final_reps)) final_reps <- list(final_reps)
  if (length(final_paths) != length(final_reps)) {
    stop("cfg$path e cfg$reps_use devem ter o mesmo tamanho em '", cfg$label, "'")
  }
  Map(list, path = as.list(final_paths), reps = final_reps)
}

read_io <- function(cfg, batch_path, rep_idx) {
  final_f <- file.path(repo_root, batch_path,
                       sprintf("io_1500_%s_%d.csv", cfg$fw, rep_idx))
  if (!file.exists(final_f)) stop("Arquivo nao encontrado: ", final_f)
  read.csv(final_f, stringsAsFactors = FALSE)
}

read_met <- function(cfg, batch_path, rep_idx) {
  final_f <- file.path(repo_root, batch_path,
                       sprintf("metricas_1500_%s_%d.csv", cfg$fw, rep_idx))
  if (!file.exists(final_f)) stop("Arquivo nao encontrado: ", final_f)
  read.csv(final_f, stringsAsFactors = FALSE)
}

per_rep_summary <- function(cfg, batch_path, rep_idx) {
  d  <- read_io(cfg, batch_path, rep_idx)
  mt <- read_met(cfg, batch_path, rep_idx)
  final_q <- quantile(d$duration_ms, c(0.50, 0.95, 0.99, 0.999), names = FALSE)
  final_rps <- nrow(d) / (max(d$timestamp) - min(d$timestamp))
  final_steady <- tail(mt, 30)
  c(P50      = final_q[1],
    P95      = final_q[2],
    P99      = final_q[3],
    P999     = final_q[4],
    RPS      = final_rps,
    threads  = median(final_steady$threads_total),
    cpu_pct  = median(final_steady$cpu_pct),
    rss_mb   = median(final_steady$mem_rss_kb) / 1024)
}

per_cfg_summary_matrix <- function(cfg) {
  rows <- list()
  labels <- character(0)
  for (b in cfg_batches(cfg)) {
    for (r in b$reps) {
      rows[[length(rows) + 1]] <- per_rep_summary(cfg, b$path, r)
      labels <- c(labels, sprintf("%s/Rep%d", basename(b$path), r))
    }
  }
  m <- do.call(rbind, rows)
  rownames(m) <- labels
  colnames(m) <- c("P50", "P95", "P99", "P999", "RPS", "Threads", "CPU%", "RSS")
  m
}

ic_t <- function(values, conf = 0.95) {
  final_n  <- length(values)
  final_m  <- mean(values)
  if (final_n < 2) return(c(mean = final_m, ic_inf = NA_real_, ic_sup = NA_real_, cv_pct = NA_real_))
  final_sd <- sd(values)
  final_se <- final_sd / sqrt(final_n)
  final_t  <- qt(1 - (1 - conf) / 2, df = final_n - 1)
  c(mean   = final_m,
    ic_inf = final_m - final_t * final_se,
    ic_sup = final_m + final_t * final_se,
    cv_pct = if (final_m != 0) final_sd / final_m * 100 else NA_real_)
}

cv_status <- function(cv) {
  if (is.na(cv))      "-      "
  else if (cv < 1)    "OK     "
  else if (cv < 5)    "ALERTA "
  else                "RUIM   "
}

cat("==========================================================================\n")
cat("  ANALISE FINAL \u2014 nova base com 5 reps onde necessario\n")
cat("==========================================================================\n\n")

rows_ic <- list()

for (cfg in CONFIGS) {
  rep_mat <- per_cfg_summary_matrix(cfg)
  final_n <- nrow(rep_mat)
  final_t_crit <- qt(1 - (1 - CONF) / 2, df = final_n - 1)
  cat(sprintf("--- %s (n=%d, descartando reps 1..%d, t=%.3f) ---\n",
              cfg$label, final_n, cfg$descarte, final_t_crit))

  for (i in seq_len(final_n)) {
    cat(sprintf("  %-46s P50=%7.2f  P95=%7.2f  P99=%7.2f  RPS=%6.0f Thr=%4.0f CPU=%5.1f%% RSS=%4.0fMB\n",
                rownames(rep_mat)[i],
                rep_mat[i, "P50"], rep_mat[i, "P95"], rep_mat[i, "P99"],
                rep_mat[i, "RPS"], rep_mat[i, "Threads"],
                rep_mat[i, "CPU%"], rep_mat[i, "RSS"]))
  }

  cat(sprintf("  %-9s  %10s  %26s  %8s %s\n", "Metrica", "Media", "IC 95%", "CV%", "Status"))
  for (mtr in c("P50", "P95", "P99", "RPS", "Threads", "CPU%", "RSS")) {
    final_ic <- ic_t(rep_mat[, mtr], conf = CONF)
    cat(sprintf("  %-9s  %10.2f  [%10.2f, %10.2f]  %7.2f%% %s\n",
                mtr, final_ic["mean"], final_ic["ic_inf"], final_ic["ic_sup"],
                final_ic["cv_pct"], cv_status(final_ic["cv_pct"])))
    rows_ic[[length(rows_ic) + 1]] <- data.frame(
      cenario     = cfg$label,
      framework   = cfg$fw,
      n_reps      = final_n,
      metrica     = mtr,
      media       = unname(final_ic["mean"]),
      ic_inf_95   = unname(final_ic["ic_inf"]),
      ic_sup_95   = unname(final_ic["ic_sup"]),
      cv_pct      = unname(final_ic["cv_pct"]),
      stringsAsFactors = FALSE
    )
  }
  cat("\n")
}

df_ic <- do.call(rbind, rows_ic)
write.csv(df_ic, file.path(out_dir, "ic_t_results.csv"), row.names = FALSE)

cat("==========================================================================\n")
cat("  RESUMO CV%% (latencia) por cenario\n")
cat("==========================================================================\n\n")
cat(sprintf("  %-10s  %5s  %8s  %8s  %8s\n", "Cenario", "n", "CV P50", "CV P95", "CV P99"))
cat("  ", paste(rep("-", 50), collapse = ""), "\n", sep = "")
for (lbl in unique(df_ic$cenario)) {
  s <- df_ic[df_ic$cenario == lbl, ]
  cat(sprintf("  %-10s  %5d  %7.2f%%  %7.2f%%  %7.2f%%\n",
              lbl, s$n_reps[1],
              s$cv_pct[s$metrica == "P50"],
              s$cv_pct[s$metrica == "P95"],
              s$cv_pct[s$metrica == "P99"]))
}

cat("\n==========================================================================\n")
cat("  WILCOXON RANK-SUM \u2014 MVC X WebFlux (reps validas pooladas)\n")
cat("==========================================================================\n\n")

read_pooled <- function(cfg) {
  out <- list()
  for (b in cfg_batches(cfg)) {
    for (r in b$reps) {
      out[[length(out) + 1]] <- read_io(cfg, b$path, r)$duration_ms
    }
  }
  do.call(c, out)
}

effect_label <- function(r) {
  if      (abs(r) >= 0.5) "grande"
  else if (abs(r) >= 0.3) "medio"
  else if (abs(r) >= 0.1) "pequeno"
  else                    "negligivel"
}

cat("Carregando observacoes individuais...\n")
samples <- list()
for (cfg in CONFIGS) {
  cat(sprintf("  %s ... ", cfg$label))
  d <- read_pooled(cfg)
  samples[[cfg$label]] <- d
  cat(sprintf("n=%d\n", length(d)))
}
cat("\n")

wf <- samples[["WebFlux"]]
n_wf <- as.double(length(wf))

cat(sprintf("  %-12s  %10s  %10s  %12s  %10s  %s\n",
            "Cenario MVC", "n_MVC", "n_WF", "p-valor", "r", "Efeito"))
cat("  ", paste(rep("-", 78), collapse = ""), "\n", sep = "")

rows_w <- list()
for (lbl in c("MVC 250t", "MVC 500t", "MVC 750t", "MVC 1000t", "MVC 1250t", "MVC 1500t")) {
  x  <- samples[[lbl]]
  n1 <- as.double(length(x))
  wt <- wilcox.test(x, wf, exact = FALSE, correct = FALSE)
  final_w <- as.numeric(wt$statistic)
  r       <- (2 * final_w / (n1 * n_wf)) - 1
  p_str   <- if (wt$p.value < 2.2e-16) "< 2.2e-16" else sprintf("%.4e", wt$p.value)
  eff     <- effect_label(r)
  cat(sprintf("  %-12s  %10.0f  %10.0f  %12s  %+8.4f  %s\n",
              lbl, n1, n_wf, p_str, r, eff))
  rows_w[[length(rows_w) + 1]] <- data.frame(
    cenario_a   = lbl,
    cenario_b   = "WebFlux",
    n_a         = as.integer(n1),
    n_b         = as.integer(n_wf),
    w_statistic = final_w,
    p_value     = wt$p.value,
    r_biserial  = r,
    efeito      = eff,
    stringsAsFactors = FALSE
  )
}

df_w <- do.call(rbind, rows_w)
write.csv(df_w, file.path(out_dir, "wilcoxon_vs_webflux.csv"), row.names = FALSE)

cat(sprintf("\nCSVs exportados em: %s\n", out_dir))
