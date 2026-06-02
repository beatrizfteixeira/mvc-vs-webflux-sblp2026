#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

k6_results <- file.path(repo_root, "k6-performance-files", "results")
out_dir    <- file.path(repo_root, "analises-r", "output")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

CONFIGS <- list(
  list(label = "MVC 200t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus200t_20260517_214108",     vus = 1500L),
  list(label = "MVC 400t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus400t_20260518_000555",     vus = 1500L),
  list(label = "MVC 800t",  fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus800t_20260517_225210",     vus = 1500L),
  list(label = "MVC 1500t", fw = "mvc",     folder = "mvc_io_mvc_db_pg1500t_20260517_210303",           vus = 1500L),
  list(label = "WebFlux",   fw = "webflux", folder = "webflux_io_WEBFLUX_db_pg1500vus_20260518_002721", vus = 1500L)
)

REPS_IDX <- 2:3

read_latency_reps <- function(cfg, reps_idx) {
  dir_path <- file.path(k6_results, cfg$folder)
  do.call(rbind, lapply(reps_idx, function(r) {
    f <- file.path(dir_path, sprintf("io_%d_%s_%d.csv", cfg$vus, cfg$fw, r))
    if (!file.exists(f)) stop("Arquivo nao encontrado: ", f)
    read.csv(f, stringsAsFactors = FALSE)
  }))
}

effect_label <- function(r) {
  if      (abs(r) >= 0.5) "grande"
  else if (abs(r) >= 0.3) "medio"
  else if (abs(r) >= 0.1) "pequeno"
  else                    "negligivel"
}

cat("==========================================================================\n")
cat("  COEFICIENTE DE VARIACAO — reps 2 e 3 (rep 1 descartada como warmup)\n")
cat("  CV% = (desvio padrao / media) * 100\n")
cat("  Criterio: < 1% OK | 1-5% ALERTA | > 5% RUIM\n")
cat("==========================================================================\n\n")

cv_status <- function(cv) {
  if      (cv < 1) "OK     "
  else if (cv < 5) "ALERTA "
  else             "RUIM   "
}

cv_results <- list()

for (cfg in CONFIGS) {
  dir_path <- file.path(k6_results, cfg$folder)
  reps <- lapply(REPS_IDX, function(r) {
    f <- file.path(dir_path, sprintf("io_%d_%s_%d.csv", cfg$vus, cfg$fw, r))
    read.csv(f, stringsAsFactors = FALSE)
  })

  per_rep <- lapply(reps, function(d) {
    c(P50  = quantile(d$duration_ms, 0.50,  names = FALSE),
      P95  = quantile(d$duration_ms, 0.95,  names = FALSE),
      P99  = quantile(d$duration_ms, 0.99,  names = FALSE),
      P999 = quantile(d$duration_ms, 0.999, names = FALSE),
      RPS  = nrow(d) / (max(d$timestamp) - min(d$timestamp)))
  })

  mat   <- do.call(rbind, per_rep)
  means <- colMeans(mat)
  cvs   <- apply(mat, 2, sd) / means * 100

  cat(sprintf("  Cenario: %s\n", cfg$label))
  cat(sprintf("    Rep2:   P50=%.1f  P95=%.1f  P99=%.1f  P999=%.1f  RPS=%.0f\n",
              mat[1,"P50"], mat[1,"P95"], mat[1,"P99"], mat[1,"P999"], mat[1,"RPS"]))
  cat(sprintf("    Rep3:   P50=%.1f  P95=%.1f  P99=%.1f  P999=%.1f  RPS=%.0f\n",
              mat[2,"P50"], mat[2,"P95"], mat[2,"P99"], mat[2,"P999"], mat[2,"RPS"]))
  cat(sprintf("    Media:  P50=%.1f  P95=%.1f  P99=%.1f  P999=%.1f  RPS=%.0f\n",
              means["P50"], means["P95"], means["P99"], means["P999"], means["RPS"]))
  cat(sprintf("    CV%%:    P50=%s%.2f%%  P95=%s%.2f%%  P99=%s%.2f%%  P999=%s%.2f%%  RPS=%s%.2f%%\n",
              cv_status(cvs["P50"]),  cvs["P50"],
              cv_status(cvs["P95"]),  cvs["P95"],
              cv_status(cvs["P99"]),  cvs["P99"],
              cv_status(cvs["P999"]), cvs["P999"],
              cv_status(cvs["RPS"]),  cvs["RPS"]))
  cat("\n")

  cv_results[[cfg$label]] <- list(means = means, cvs = cvs, mat = mat)
}

cat("  Resumo consolidado:\n")
cat(sprintf("  %-12s | %8s %6s | %8s %6s | %8s %6s | %8s %6s\n",
            "Cenario", "P50(ms)", "CV%", "P95(ms)", "CV%", "P99(ms)", "CV%", "RPS", "CV%"))
cat("  ", paste(rep("-", 80), collapse = ""), "\n", sep = "")
for (lbl in names(cv_results)) {
  r <- cv_results[[lbl]]
  cat(sprintf("  %-12s | %8.1f %5.2f%% | %8.1f %5.2f%% | %8.1f %5.2f%% | %8.0f %5.2f%%\n",
              lbl,
              r$means["P50"],  r$cvs["P50"],
              r$means["P95"],  r$cvs["P95"],
              r$means["P99"],  r$cvs["P99"],
              r$means["RPS"],  r$cvs["RPS"]))
}

cat("\n==========================================================================\n")
cat("  WILCOXON RANK-SUM TEST (Mann-Whitney U)\n")
cat("  Dados: observacoes individuais de latencia (reps 2+3 concatenadas)\n")
cat("  H0: as duas distribuicoes de latencia sao identicas\n")
cat("  Tamanho de efeito: rank-biserial r = 2U/(n1*n2) - 1\n")
cat("  Interpretacao r: < 0.1 negligivel | 0.1-0.3 pequeno | 0.3-0.5 medio | >= 0.5 grande\n")
cat("  Nota: com n > 200.000 obs/cenario p-values sao sempre significativos;\n")
cat("        interprete o tamanho de efeito, nao apenas o p-value.\n")
cat("==========================================================================\n\n")

cat("Carregando amostras (pode levar alguns segundos)...\n")
samples <- lapply(CONFIGS, function(cfg) {
  cat(sprintf("  %s... ", cfg$label))
  d <- read_latency_reps(cfg, REPS_IDX)$duration_ms
  cat(sprintf("n=%d\n", length(d)))
  d
})
names(samples) <- sapply(CONFIGS, function(c) c$label)
cat("\n")

labels_cfg <- names(samples)
n_cfg      <- length(labels_cfg)

wilcox_rows <- list()

cat(sprintf("  %-14s  %-14s  %6s  %12s  %8s  %10s  %s\n",
            "Cenario A", "Cenario B", "n_A", "n_B", "p-valor", "r", "Efeito"))
cat("  ", paste(rep("-", 90), collapse = ""), "\n", sep = "")

for (i in seq(1, n_cfg - 1)) {
  for (j in seq(i + 1, n_cfg)) {
    lbl_a <- labels_cfg[i]
    lbl_b <- labels_cfg[j]
    x     <- samples[[lbl_a]]
    y     <- samples[[lbl_b]]
    n1    <- as.double(length(x))
    n2    <- as.double(length(y))

    wt    <- wilcox.test(x, y, exact = FALSE, correct = FALSE)
    W     <- as.numeric(wt$statistic)
    r     <- (2 * W / (n1 * n2)) - 1
    p_str <- if (wt$p.value < 2.2e-16) "< 2.2e-16" else sprintf("%.4e", wt$p.value)
    eff   <- effect_label(r)

    cat(sprintf("  %-14s  %-14s  %6.0f  %12.0f  %9s  %+8.4f  %s\n",
                lbl_a, lbl_b, n1, n2, p_str, r, eff))

    wilcox_rows[[length(wilcox_rows) + 1]] <- list(
      a = lbl_a, b = lbl_b, n_a = as.integer(n1), n_b = as.integer(n2),
      W = W, p_value = wt$p.value, r = r, effect = eff
    )
  }
}

cat("\n==========================================================================\n")
cat("  ESTATISTICAS DESCRITIVAS — distribuicao completa (reps 2+3 pooladas)\n")
cat("==========================================================================\n\n")

cat(sprintf("  %-12s  %8s  %8s  %8s  %8s  %8s  %8s  %8s\n",
            "Cenario", "N", "Media", "Mediana", "P95", "P99", "P999", "IQR"))
cat("  ", paste(rep("-", 85), collapse = ""), "\n", sep = "")

desc_rows <- list()
for (lbl in labels_cfg) {
  d <- samples[[lbl]]
  q <- quantile(d, c(0.25, 0.50, 0.75, 0.95, 0.99, 0.999), names = FALSE)
  iqr_v <- q[3] - q[1]
  cat(sprintf("  %-12s  %8d  %8.1f  %8.1f  %8.1f  %8.1f  %8.1f  %8.1f\n",
              lbl, length(d), mean(d), q[2], q[4], q[5], q[6], iqr_v))
  desc_rows[[lbl]] <- list(n=length(d), mean=mean(d), median=q[2],
                           p95=q[4], p99=q[5], p999=q[6], iqr=iqr_v)
}

wilcox_df <- do.call(rbind, lapply(wilcox_rows, function(r) {
  data.frame(cenario_a=r$a, cenario_b=r$b, n_a=r$n_a, n_b=r$n_b,
             W=r$W, p_value=r$p_value, r_biserial=r$r, efeito=r$effect,
             stringsAsFactors=FALSE)
}))
write.csv(wilcox_df, file.path(out_dir, "wilcoxon_results.csv"), row.names=FALSE)

cv_df <- do.call(rbind, lapply(names(cv_results), function(lbl) {
  r <- cv_results[[lbl]]
  data.frame(cenario=lbl,
             p50_mean=r$means["P50"], p50_cv=r$cvs["P50"],
             p95_mean=r$means["P95"], p95_cv=r$cvs["P95"],
             p99_mean=r$means["P99"], p99_cv=r$cvs["P99"],
             rps_mean=r$means["RPS"], rps_cv=r$cvs["RPS"],
             row.names=NULL, stringsAsFactors=FALSE)
}))
write.csv(cv_df, file.path(out_dir, "cv_results.csv"), row.names=FALSE)

cat(sprintf("\nCSVs exportados em: %s\n", out_dir))
cat("  wilcoxon_results.csv\n")
cat("  cv_results.csv\n")
