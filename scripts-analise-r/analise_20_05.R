#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

k6_results <- file.path(repo_root, "k6-performance-files", "results", "20-05")
out_dir    <- file.path(repo_root, "analises-r", "output", "20-05")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

REPS_IDX <- 2:3
CONF     <- 0.95
T_CRIT   <- qt(1 - (1 - CONF) / 2, df = length(REPS_IDX) - 1L)

CONFIGS <- list(
  list(label = "MVC 250t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg_new_20_05_250threads_20260521_012239",  vus = 1500L),
  list(label = "MVC 500t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg_new_20_05_500threads_20260521_014055",  vus = 1500L),
  list(label = "MVC 750t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg_new_20_05_750threads_20260521_015629",  vus = 1500L),
  list(label = "MVC 1000t", fw = "mvc",     folder = "mvc_io_mvc_db_pg_new_20_05_1000threads_20260521_020630", vus = 1500L),
  list(label = "MVC 1250t", fw = "mvc",     folder = "mvc_io_mvc_db_pg_new_20_05_1250threads_20260521_021713", vus = 1500L),
  list(label = "MVC 1500t", fw = "mvc",     folder = "mvc_io_mvc_db_pg_new_20_05_1500threads_20260521_022627", vus = 1500L),
  list(label = "WebFlux",   fw = "webflux", folder = "webflux/webflux_io_webflux_db_pg_new_20_05_20260521_023649", vus = 1500L)
)

read_csv_rep <- function(cfg, rep_idx, kind = "io") {
  fname <- if (kind == "io") sprintf("io_%d_%s_%d.csv", cfg$vus, cfg$fw, rep_idx)
           else              sprintf("metricas_%d_%s_%d.csv", cfg$vus, cfg$fw, rep_idx)
  final_f <- file.path(k6_results, cfg$folder, fname)
  if (!file.exists(final_f)) stop("Arquivo nao encontrado: ", final_f)
  read.csv(final_f, stringsAsFactors = FALSE)
}

per_rep_summary <- function(cfg, rep_idx) {
  d  <- read_csv_rep(cfg, rep_idx, "io")
  mt <- read_csv_rep(cfg, rep_idx, "metricas")
  final_q <- quantile(d$duration_ms, c(0.50, 0.95, 0.99, 0.999), names = FALSE)
  final_rps <- nrow(d) / (max(d$timestamp) - min(d$timestamp))
  final_steady <- tail(mt, 30)
  c(P50     = final_q[1],
    P95     = final_q[2],
    P99     = final_q[3],
    P999    = final_q[4],
    RPS     = final_rps,
    threads = median(final_steady$threads_total),
    cpu_pct = median(final_steady$cpu_pct),
    rss_mb  = median(final_steady$mem_rss_kb) / 1024)
}

ic_t <- function(values, conf = 0.95) {
  final_n <- length(values)
  final_m <- mean(values)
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
cat("  ANALISE COLETA 20/05 \u2014 PostgreSQL c7i.2xlarge \u2014 6 niveis MVC + WebFlux\n")
cat(sprintf("  Reps usadas: %s | IC %d%% t-Student (df=%d, t=%.3f)\n",
            paste(REPS_IDX, collapse = ", "),
            as.integer(CONF * 100), length(REPS_IDX) - 1L, T_CRIT))
cat("==========================================================================\n\n")

rows_ic <- list()
rows_cv <- list()

for (cfg in CONFIGS) {
  cat(sprintf("--- %s ---\n", cfg$label))

  rep_mat <- do.call(rbind, lapply(REPS_IDX, function(r) per_rep_summary(cfg, r)))
  colnames(rep_mat) <- c("P50", "P95", "P99", "P999", "RPS", "Threads", "CPU%", "RSS")

  for (r in seq_along(REPS_IDX)) {
    cat(sprintf("  Rep%d: P50=%7.2f  P95=%7.2f  P99=%7.2f  RPS=%7.0f  Thr=%4.0f  CPU=%6.1f%%  RSS=%4.0fMB\n",
                REPS_IDX[r],
                rep_mat[r, "P50"], rep_mat[r, "P95"], rep_mat[r, "P99"],
                rep_mat[r, "RPS"], rep_mat[r, "Threads"],
                rep_mat[r, "CPU%"], rep_mat[r, "RSS"]))
  }

  for (mtr in colnames(rep_mat)) {
    final_ic <- ic_t(rep_mat[, mtr], conf = CONF)
    rows_ic[[length(rows_ic) + 1]] <- data.frame(
      cenario     = cfg$label,
      framework   = cfg$fw,
      metrica     = mtr,
      n_reps      = length(REPS_IDX),
      media       = unname(final_ic["mean"]),
      ic_inf_95   = unname(final_ic["ic_inf"]),
      ic_sup_95   = unname(final_ic["ic_sup"]),
      cv_pct      = unname(final_ic["cv_pct"]),
      status      = cv_status(unname(final_ic["cv_pct"])),
      stringsAsFactors = FALSE
    )
  }

  cat(sprintf("  %-9s  %12s  %26s  %8s %s\n", "Metrica", "Media", "IC 95%", "CV%", "Status"))
  for (mtr in c("P50", "P95", "P99", "P999", "RPS", "Threads", "CPU%", "RSS")) {
    final_ic <- ic_t(rep_mat[, mtr], conf = CONF)
    cat(sprintf("  %-9s  %12.2f  [%10.2f, %10.2f]  %7.2f%% %s\n",
                mtr, final_ic["mean"], final_ic["ic_inf"], final_ic["ic_sup"],
                final_ic["cv_pct"], cv_status(final_ic["cv_pct"])))
  }
  cat("\n")

  rows_cv[[length(rows_cv) + 1]] <- data.frame(
    cenario      = cfg$label,
    framework    = cfg$fw,
    p50_cv       = ic_t(rep_mat[, "P50"])["cv_pct"],
    p95_cv       = ic_t(rep_mat[, "P95"])["cv_pct"],
    p99_cv       = ic_t(rep_mat[, "P99"])["cv_pct"],
    p999_cv      = ic_t(rep_mat[, "P999"])["cv_pct"],
    rps_cv       = ic_t(rep_mat[, "RPS"])["cv_pct"],
    threads_med  = unname(ic_t(rep_mat[, "Threads"])["mean"]),
    cpu_med      = unname(ic_t(rep_mat[, "CPU%"])["mean"]),
    rss_med      = unname(ic_t(rep_mat[, "RSS"])["mean"]),
    row.names    = NULL,
    stringsAsFactors = FALSE
  )
}

df_ic <- do.call(rbind, rows_ic)
df_cv <- do.call(rbind, rows_cv)
write.csv(df_ic, file.path(out_dir, "ic_t_results.csv"), row.names = FALSE)
write.csv(df_cv, file.path(out_dir, "cv_summary.csv"),   row.names = FALSE)

cat("==========================================================================\n")
cat("  RESUMO CV%% (reps 2 e 3) \u2014 todos os cen\u00e1rios\n")
cat("==========================================================================\n\n")
cat(sprintf("  %-10s  %8s  %8s  %8s  %8s  %8s\n",
            "Cenario", "CV P50", "CV P95", "CV P99", "CV P999", "CV RPS"))
cat("  ", paste(rep("-", 64), collapse = ""), "\n", sep = "")
for (i in seq_len(nrow(df_cv))) {
  cat(sprintf("  %-10s  %7.2f%%  %7.2f%%  %7.2f%%  %7.2f%%  %7.2f%%\n",
              df_cv$cenario[i], df_cv$p50_cv[i], df_cv$p95_cv[i],
              df_cv$p99_cv[i], df_cv$p999_cv[i], df_cv$rps_cv[i]))
}

cat("\n==========================================================================\n")
cat("  WILCOXON RANK-SUM \u2014 MVC vs WebFlux (cada MVC contra WebFlux)\n")
cat("==========================================================================\n\n")

read_pooled <- function(cfg, reps_idx) {
  do.call(c, lapply(reps_idx, function(r) read_csv_rep(cfg, r, "io")$duration_ms))
}

effect_label <- function(r) {
  if      (abs(r) >= 0.5) "grande"
  else if (abs(r) >= 0.3) "medio"
  else if (abs(r) >= 0.1) "pequeno"
  else                    "negligivel"
}

cat("Carregando observacoes individuais (reps 2+3 pooladas)...\n")
samples <- list()
for (cfg in CONFIGS) {
  cat(sprintf("  %s ... ", cfg$label))
  final_d <- read_pooled(cfg, REPS_IDX)
  samples[[cfg$label]] <- final_d
  cat(sprintf("n=%d\n", length(final_d)))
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
cat("  ic_t_results.csv\n")
cat("  cv_summary.csv\n")
cat("  wilcoxon_vs_webflux.csv\n")
