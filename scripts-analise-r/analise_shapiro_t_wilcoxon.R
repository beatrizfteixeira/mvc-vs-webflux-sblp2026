#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

out_dir <- file.path(repo_root, "analises-r", "output", "shapiro_t_wilcoxon")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

ALPHA <- 0.05

CFGS <- list(
  list(label = "MVC 250t (A)",  fw = "mvc", fase = "A",
       paths = "k6-performance-files/results/20-05/mvc_io_mvc_db_pg_new_20_05_250threads_20260521_012239",
       reps_use_list = list(2:3)),
  list(label = "MVC 500t (A)",  fw = "mvc", fase = "A",
       paths = "k6-performance-files/results/20-05/mvc_io_mvc_db_pg_new_20_05_500threads_20260521_014055",
       reps_use_list = list(2:3)),
  list(label = "MVC 750t (A)",  fw = "mvc", fase = "A",
       paths = "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_750threads_20260521_030812",
       reps_use_list = list(3:5)),
  list(label = "MVC 1000t (A)", fw = "mvc", fase = "A",
       paths = c(
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1000threads_20260521_033217",
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1000threads_20260521_115138"
       ),
       reps_use_list = list(3:5, 3:5)),
  list(label = "MVC 1250t (A)", fw = "mvc", fase = "A",
       paths = c(
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1250threads_20260521_034930",
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1250threads_20260521_134006"
       ),
       reps_use_list = list(3:5, 3:5)),
  list(label = "MVC 1500t (A)", fw = "mvc", fase = "A",
       paths = c(
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1500threads_20260521_040621",
         "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1500threads_20260521_140002"
       ),
       reps_use_list = list(3:5, 3:5)),
  list(label = "WebFlux (A)",   fw = "webflux", fase = "A",
       paths = c(
         "k6-performance-files/results/20-05/webflux/webflux_io_webflux_db_pg_new_20_05_20260521_023649",
         "k6-performance-files/results/webflux_io_webflux_db_pg_new_20_05_21-05_20260521_153748"
       ),
       reps_use_list = list(2:3, 2:4)),
  list(label = "MVC 750t (B)",  fw = "mvc", fase = "B",
       paths = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_750threads_20260521_184952",
       reps_use_list = list(3:5)),
  list(label = "MVC 1000t (B)", fw = "mvc", fase = "B",
       paths = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_1000threads_20260521_192716",
       reps_use_list = list(3:5)),
  list(label = "MVC 1500t (B)", fw = "mvc", fase = "B",
       paths = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_1500threads_20260521_195107",
       reps_use_list = list(3:5)),
  list(label = "WebFlux (B)",   fw = "webflux", fase = "B",
       paths = "k6-performance-files/results/webflux_io_webflux_db_pg_ec2_2xlarge-21-05_20260522_030516",
       reps_use_list = list(3:5))
)

read_latencies_pooled <- function(cfg) {
  do.call(c, lapply(seq_along(cfg$paths), function(i) {
    do.call(c, lapply(cfg$reps_use_list[[i]], function(r) {
      read.csv(file.path(repo_root, cfg$paths[i],
                         sprintf("io_1500_%s_%d.csv", cfg$fw, r)),
               stringsAsFactors = FALSE)$duration_ms
    }))
  }))
}

mean_per_rep <- function(cfg) {
  out <- numeric(0)
  for (i in seq_along(cfg$paths)) {
    for (r in cfg$reps_use_list[[i]]) {
      d <- read.csv(file.path(repo_root, cfg$paths[i],
                              sprintf("io_1500_%s_%d.csv", cfg$fw, r)),
                    stringsAsFactors = FALSE)
      out <- c(out, mean(d$duration_ms))
    }
  }
  out
}

cat("Carregando observacoes individuais e medias por rep...\n")
individuais <- list()
medias      <- list()
for (cfg in CFGS) {
  cat(sprintf("  %s ", cfg$label))
  v_ind <- read_latencies_pooled(cfg)
  v_med <- mean_per_rep(cfg)
  individuais[[cfg$label]] <- v_ind
  medias[[cfg$label]]      <- v_med
  cat(sprintf("(n_ind=%d, n_reps=%d)\n", length(v_ind), length(v_med)))
}
cat("\n")

eff_label <- function(r) {
  if      (abs(r) >= 0.5) "grande"
  else if (abs(r) >= 0.3) "medio"
  else if (abs(r) >= 0.1) "pequeno"
  else                    "negligivel"
}

format_p <- function(p) {
  if (is.na(p))         "n/a"
  else if (p < 2.2e-16) "< 2.2e-16"
  else if (p < 0.001)   "< 0.001"
  else                  sprintf("%.4f", p)
}

shapiro_safe <- function(v) {
  n_full <- length(v)
  if (n_full < 3)    return(list(p = NA_real_, n = n_full))
  if (n_full > 5000) v <- sample(v, 5000)
  st <- shapiro.test(v)
  list(p = st$p.value, n = length(v))
}

test_pair <- function(x, y, label_x, label_y, label_test) {
  sx <- shapiro_safe(x); sy <- shapiro_safe(y)
  shapiro_inconclusive <- is.na(sx$p) || is.na(sy$p)
  both_normal <- !shapiro_inconclusive && sx$p >= ALPHA && sy$p >= ALPHA

  if (both_normal) {
    tt <- t.test(x, y, var.equal = FALSE)
    test_name <- "t de Welch"
    stat   <- as.numeric(tt$statistic)
    p_val  <- tt$p.value
    df_str <- sprintf("df=%.2f", tt$parameter)
    es_name <- "Cohen d"
    pooled_var <- ((length(x)-1)*var(x) + (length(y)-1)*var(y)) /
                  (length(x) + length(y) - 2)
    es_val  <- (mean(x) - mean(y)) / sqrt(pooled_var)
    es_lab  <- {
      a <- abs(es_val)
      if      (a >= 0.8) "grande"
      else if (a >= 0.5) "medio"
      else if (a >= 0.2) "pequeno"
      else               "negligivel"
    }
  } else {
    wt <- wilcox.test(x, y, exact = FALSE, correct = FALSE)
    test_name <- "Wilcoxon"
    stat   <- as.numeric(wt$statistic)
    p_val  <- wt$p.value
    df_str <- "-"
    es_name <- "r"
    es_val  <- (2 * stat / (as.double(length(x)) * as.double(length(y)))) - 1
    es_lab  <- eff_label(es_val)
  }

  cat(sprintf("  %s\n", label_test))
  cat(sprintf("    Shapiro-Wilk %-22s  p = %s  (n=%d, %s)\n",
              label_x, format_p(sx$p), sx$n,
              if (is.na(sx$p)) "n insuficiente" else if (sx$p >= ALPHA) "NORMAL" else "NAO NORMAL"))
  cat(sprintf("    Shapiro-Wilk %-22s  p = %s  (n=%d, %s)\n",
              label_y, format_p(sy$p), sy$n,
              if (is.na(sy$p)) "n insuficiente" else if (sy$p >= ALPHA) "NORMAL" else "NAO NORMAL"))
  decisao <- if (shapiro_inconclusive) "n insuficiente para Shapiro (n<3); por preven\u00e7\u00e3o"
             else if (both_normal)     "ambas NORMAIS"
             else                      "pelo menos uma NAO NORMAL"
  cat(sprintf("    Decisao: %s  ->  %s (%s)\n", decisao, test_name, df_str))
  cat(sprintf("    Estatistica = %.4f | p = %s | %s = %+0.4f (%s)\n\n",
              stat, format_p(p_val), es_name, es_val, es_lab))

  data.frame(
    comparacao   = label_test,
    grupo_x      = label_x,
    grupo_y      = label_y,
    n_x          = sx$n,
    n_y          = sy$n,
    shapiro_p_x  = sx$p,
    shapiro_p_y  = sy$p,
    teste_usado  = test_name,
    p_valor      = p_val,
    efeito_nome  = es_name,
    efeito_valor = es_val,
    efeito_label = es_lab,
    stringsAsFactors = FALSE
  )
}

cat("==========================================================================\n")
cat("  FORMA A: testes sobre LATENCIAS INDIVIDUAIS poladas (alto n)\n")
cat("==========================================================================\n\n")

rows_a <- list()

cat("--- MVC vs WebFlux na FASE A ---\n\n")
wf_a <- individuais[["WebFlux (A)"]]
for (lbl in c("MVC 250t (A)", "MVC 500t (A)", "MVC 750t (A)",
              "MVC 1000t (A)", "MVC 1250t (A)", "MVC 1500t (A)")) {
  rows_a[[length(rows_a)+1]] <- test_pair(individuais[[lbl]], wf_a, lbl, "WebFlux (A)",
                                          sprintf("[Forma A] %s vs WebFlux (A)", lbl))
}

cat("--- MVC vs WebFlux na FASE B ---\n\n")
wf_b <- individuais[["WebFlux (B)"]]
for (lbl in c("MVC 750t (B)", "MVC 1000t (B)", "MVC 1500t (B)")) {
  rows_a[[length(rows_a)+1]] <- test_pair(individuais[[lbl]], wf_b, lbl, "WebFlux (B)",
                                          sprintf("[Forma A] %s vs WebFlux (B)", lbl))
}

cat("--- Mesmo cenario: FASE A vs FASE B ---\n\n")
for (cen in c("MVC 750t", "MVC 1000t", "MVC 1500t", "WebFlux")) {
  a_lbl <- paste0(cen, " (A)")
  b_lbl <- paste0(cen, " (B)")
  rows_a[[length(rows_a)+1]] <- test_pair(individuais[[a_lbl]], individuais[[b_lbl]],
                                          a_lbl, b_lbl,
                                          sprintf("[Forma A] %s (A) vs %s (B)", cen, cen))
}

df_a <- do.call(rbind, rows_a)
write.csv(df_a, file.path(out_dir, "forma_a_individuais.csv"), row.names = FALSE)

cat("==========================================================================\n")
cat("  FORMA B: testes sobre MEDIAS POR REP (unidade experimental, baixo n)\n")
cat("==========================================================================\n\n")

cat("Medias por rep (em ms):\n")
for (lbl in names(medias)) {
  cat(sprintf("  %-20s  n=%d  valores: %s\n",
              lbl, length(medias[[lbl]]),
              paste(sprintf("%.2f", medias[[lbl]]), collapse = ", ")))
}
cat("\n")

rows_b <- list()

cat("--- MVC vs WebFlux na FASE A ---\n\n")
wf_a_m <- medias[["WebFlux (A)"]]
for (lbl in c("MVC 250t (A)", "MVC 500t (A)", "MVC 750t (A)",
              "MVC 1000t (A)", "MVC 1250t (A)", "MVC 1500t (A)")) {
  rows_b[[length(rows_b)+1]] <- test_pair(medias[[lbl]], wf_a_m, lbl, "WebFlux (A)",
                                          sprintf("[Forma B] %s vs WebFlux (A)", lbl))
}

cat("--- MVC vs WebFlux na FASE B ---\n\n")
wf_b_m <- medias[["WebFlux (B)"]]
for (lbl in c("MVC 750t (B)", "MVC 1000t (B)", "MVC 1500t (B)")) {
  rows_b[[length(rows_b)+1]] <- test_pair(medias[[lbl]], wf_b_m, lbl, "WebFlux (B)",
                                          sprintf("[Forma B] %s vs WebFlux (B)", lbl))
}

cat("--- Mesmo cenario: FASE A vs FASE B ---\n\n")
for (cen in c("MVC 750t", "MVC 1000t", "MVC 1500t", "WebFlux")) {
  a_lbl <- paste0(cen, " (A)")
  b_lbl <- paste0(cen, " (B)")
  rows_b[[length(rows_b)+1]] <- test_pair(medias[[a_lbl]], medias[[b_lbl]],
                                          a_lbl, b_lbl,
                                          sprintf("[Forma B] %s (A) vs %s (B)", cen, cen))
}

df_b <- do.call(rbind, rows_b)
write.csv(df_b, file.path(out_dir, "forma_b_medias.csv"), row.names = FALSE)

cat(sprintf("CSVs exportados em %s\n", out_dir))
