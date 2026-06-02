#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

out_dir <- file.path(repo_root, "analises-r", "output", "fase_b")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

CONF <- 0.95

CONFIGS_B <- list(
  list(label = "MVC 750t (B)",  fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_750threads_20260521_184952",
       reps_use = 3:5),
  list(label = "MVC 1000t (B)", fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_1000threads_20260521_192716",
       reps_use = 3:5),
  list(label = "MVC 1500t (B)", fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_1500threads_20260521_195107",
       reps_use = 3:5),
  list(label = "WebFlux (B)",   fw = "webflux",
       path = "k6-performance-files/results/webflux_io_webflux_db_pg_ec2_2xlarge-21-05_20260522_030516",
       reps_use = 3:5)
)

CONFIGS_A_REF <- list(
  list(label = "MVC 750t (A)",  fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_750threads_20260521_030812",
       reps_use = 3:5),
  list(label = "MVC 1000t (A)", fw = "mvc",
       paths = c(
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1000threads_20260521_033217",
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1000threads_20260521_115138"
       ),
       reps_use_list = list(3:5, 3:5)),
  list(label = "MVC 1500t (A)", fw = "mvc",
       paths = c(
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1500threads_20260521_040621",
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1500threads_20260521_140002"
       ),
       reps_use_list = list(3:5, 3:5)),
  list(label = "WebFlux (A)",   fw = "webflux",
       paths = c(
         "k6-performance-files/results/20-05/webflux/webflux_io_webflux_db_pg_new_20_05_20260521_023649",
         "k6-performance-files/results/webflux_io_webflux_db_pg_new_20_05_21-05_20260521_153748"
       ),
       reps_use_list = list(2:3, 2:4))
)

per_rep <- function(dir_path, fw, rep_idx) {
  final_io <- file.path(repo_root, dir_path, sprintf("io_1500_%s_%d.csv", fw, rep_idx))
  final_mt <- file.path(repo_root, dir_path, sprintf("metricas_1500_%s_%d.csv", fw, rep_idx))
  d  <- read.csv(final_io, stringsAsFactors = FALSE)
  mt <- read.csv(final_mt, stringsAsFactors = FALSE)
  final_q   <- quantile(d$duration_ms, c(0.50, 0.95, 0.99), names = FALSE)
  final_rps <- nrow(d) / (max(d$timestamp) - min(d$timestamp))
  final_st  <- tail(mt, 30)
  c(P50  = final_q[1], P95 = final_q[2], P99 = final_q[3], RPS = final_rps,
    CPU  = median(final_st$cpu_pct),
    Thr  = median(final_st$threads_total),
    RSS  = median(final_st$mem_rss_kb) / 1024)
}

collect_cfg <- function(cfg) {
  if (!is.null(cfg$paths)) {
    rows <- list(); labs <- character(0)
    for (i in seq_along(cfg$paths)) {
      for (r in cfg$reps_use_list[[i]]) {
        rows[[length(rows) + 1]] <- per_rep(cfg$paths[i], cfg$fw, r)
        labs <- c(labs, sprintf("%s/Rep%d", basename(cfg$paths[i]), r))
      }
    }
  } else {
    rows <- lapply(cfg$reps_use, function(r) per_rep(cfg$path, cfg$fw, r))
    labs <- sprintf("%s/Rep%d", basename(cfg$path), cfg$reps_use)
  }
  m <- do.call(rbind, rows)
  rownames(m) <- labs
  m
}

ic_t <- function(v, conf = 0.95) {
  n <- length(v); m <- mean(v)
  if (n < 2) return(c(mean = m, ic_inf = NA, ic_sup = NA, cv = NA))
  sdv <- sd(v); se <- sdv / sqrt(n)
  tc <- qt(1 - (1 - conf) / 2, df = n - 1)
  c(mean = m, ic_inf = m - tc * se, ic_sup = m + tc * se, cv = sdv / m * 100)
}

cv_status <- function(cv) {
  if (is.na(cv)) "-"
  else if (cv < 1) "OK"
  else if (cv < 5) "ALERTA"
  else             "RUIM"
}

print_block <- function(label, mtx) {
  cat(sprintf("\n--- %s (n=%d) ---\n", label, nrow(mtx)))
  for (i in seq_len(nrow(mtx))) {
    cat(sprintf("  %-65s P50=%7.2f  P95=%7.2f  P99=%7.2f  RPS=%6.0f Thr=%4.0f CPU=%6.1f%% RSS=%5.0fMB\n",
                rownames(mtx)[i], mtx[i,"P50"], mtx[i,"P95"], mtx[i,"P99"],
                mtx[i,"RPS"], mtx[i,"Thr"], mtx[i,"CPU"], mtx[i,"RSS"]))
  }
  cat(sprintf("  %-9s  %10s  %26s  %8s  %s\n", "Metrica", "Media", "IC 95%", "CV%", "Status"))
  for (m in c("P50","P95","P99","RPS","CPU","Thr","RSS")) {
    ic <- ic_t(mtx[, m])
    cat(sprintf("  %-9s  %10.2f  [%10.2f, %10.2f]  %7.2f%%  %s\n",
                m, ic["mean"], ic["ic_inf"], ic["ic_sup"], ic["cv"], cv_status(ic["cv"])))
  }
}

cat("===========================================================================\n")
cat("  FASE B (c7i.2xlarge, 8 vCPUs) - resultados por cenario\n")
cat("===========================================================================\n")

results_b <- list()
for (cfg in CONFIGS_B) {
  m <- collect_cfg(cfg)
  results_b[[cfg$label]] <- m
  print_block(cfg$label, m)
}

cat("\n\n===========================================================================\n")
cat("  FASE A (c7i.xlarge, 4 vCPUs) - referencia\n")
cat("===========================================================================\n")

results_a <- list()
for (cfg in CONFIGS_A_REF) {
  m <- collect_cfg(cfg)
  results_a[[cfg$label]] <- m
  print_block(cfg$label, m)
}

cat("\n\n===========================================================================\n")
cat("  COMPARATIVO FASE A vs FASE B (medias entre reps)\n")
cat("===========================================================================\n\n")

pairs <- list(
  c("MVC 750t (A)",  "MVC 750t (B)"),
  c("MVC 1000t (A)", "MVC 1000t (B)"),
  c("MVC 1500t (A)", "MVC 1500t (B)"),
  c("WebFlux (A)",   "WebFlux (B)")
)

cat(sprintf("  %-15s  %-9s  %10s  %10s  %10s\n", "Cenario", "Metrica", "Fase A", "Fase B", "Delta %"))
cat("  ", paste(rep("-", 65), collapse=""), "\n", sep="")
for (p in pairs) {
  a <- results_a[[p[1]]]; b <- results_b[[p[2]]]
  label <- sub(" \\(A\\)", "", p[1])
  for (m in c("P50","P95","P99","RPS","CPU","RSS")) {
    va <- mean(a[, m]); vb <- mean(b[, m])
    cat(sprintf("  %-15s  %-9s  %10.2f  %10.2f  %+9.1f%%\n",
                label, m, va, vb, (vb - va)/va*100))
  }
  cat("\n")
}

cat("\n===========================================================================\n")
cat("  WILCOXON intra-cenario: Fase A vs Fase B\n")
cat("===========================================================================\n\n")

read_pool <- function(cfg) {
  if (!is.null(cfg$paths)) {
    do.call(c, lapply(seq_along(cfg$paths), function(i) {
      do.call(c, lapply(cfg$reps_use_list[[i]], function(r) {
        read.csv(file.path(repo_root, cfg$paths[i], sprintf("io_1500_%s_%d.csv", cfg$fw, r)),
                 stringsAsFactors=FALSE)$duration_ms
      }))
    }))
  } else {
    do.call(c, lapply(cfg$reps_use, function(r) {
      read.csv(file.path(repo_root, cfg$path, sprintf("io_1500_%s_%d.csv", cfg$fw, r)),
               stringsAsFactors=FALSE)$duration_ms
    }))
  }
}

eff <- function(r) {
  if      (abs(r) >= 0.5) "grande"
  else if (abs(r) >= 0.3) "medio"
  else if (abs(r) >= 0.1) "pequeno"
  else                    "negligivel"
}

cat(sprintf("  %-15s  %12s  %12s  %12s  %10s  %s\n",
            "Cenario", "n_A", "n_B", "p-valor", "r", "Efeito"))
cat("  ", paste(rep("-", 78), collapse=""), "\n", sep="")
for (p in pairs) {
  ca <- CONFIGS_A_REF[[which(sapply(CONFIGS_A_REF, function(x) x$label) == p[1])]]
  cb <- CONFIGS_B[[which(sapply(CONFIGS_B, function(x) x$label) == p[2])]]
  xa <- read_pool(ca); xb <- read_pool(cb)
  wt <- wilcox.test(xa, xb, exact = FALSE, correct = FALSE)
  W <- as.numeric(wt$statistic)
  r_eff <- (2 * W / (as.double(length(xa)) * as.double(length(xb)))) - 1
  p_str <- if (wt$p.value < 2.2e-16) "< 2.2e-16" else sprintf("%.4e", wt$p.value)
  label <- sub(" \\(A\\)", "", p[1])
  cat(sprintf("  %-15s  %12.0f  %12.0f  %12s  %+10.4f  %s\n",
              label, length(xa), length(xb), p_str, r_eff, eff(r_eff)))
}
cat("\n  (r > 0 indica Fase A pior; r < 0 indica Fase B pior)\n")

cat("\n===========================================================================\n")
cat("  WILCOXON Fase B: MVC vs WebFlux (linha de base na Fase B)\n")
cat("===========================================================================\n\n")
xw <- read_pool(CONFIGS_B[[which(sapply(CONFIGS_B, function(x) x$label) == "WebFlux (B)")]])
cat(sprintf("  %-15s  %12s  %12s  %12s  %10s  %s\n",
            "Cenario MVC", "n_MVC", "n_WF", "p-valor", "r", "Efeito"))
cat("  ", paste(rep("-", 78), collapse=""), "\n", sep="")
for (lbl in c("MVC 750t (B)", "MVC 1000t (B)", "MVC 1500t (B)")) {
  cmvc <- CONFIGS_B[[which(sapply(CONFIGS_B, function(x) x$label) == lbl)]]
  xm <- read_pool(cmvc)
  wt <- wilcox.test(xm, xw, exact = FALSE, correct = FALSE)
  W <- as.numeric(wt$statistic)
  r_eff <- (2 * W / (as.double(length(xm)) * as.double(length(xw)))) - 1
  p_str <- if (wt$p.value < 2.2e-16) "< 2.2e-16" else sprintf("%.4e", wt$p.value)
  cat(sprintf("  %-15s  %12.0f  %12.0f  %12s  %+10.4f  %s\n",
              lbl, length(xm), length(xw), p_str, r_eff, eff(r_eff)))
}
cat("\n  (r > 0 indica MVC pior; r < 0 indica WebFlux pior)\n")
