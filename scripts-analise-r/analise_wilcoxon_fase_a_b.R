#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

k6_results <- file.path(repo_root, "k6-performance-files", "results")
out_dir    <- file.path(repo_root, "analises-r", "output")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

CONFIGS <- list(
  list(label = "MVC 200t",   fase = "A", fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus200t_20260517_214108",                vus = 1500L),
  list(label = "MVC 400t",   fase = "A", fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus400t_20260518_000555",                vus = 1500L),
  list(label = "MVC 800t",   fase = "A", fw = "mvc",     folder = "mvc_io_mvc_db_pg1500vus800t_20260517_225210",                vus = 1500L),
  list(label = "MVC 1500t",  fase = "A", fw = "mvc",     folder = "mvc_io_mvc_db_pg1500t_20260517_210303",                      vus = 1500L),
  list(label = "WebFlux",    fase = "A", fw = "webflux", folder = "webflux_io_WEBFLUX_db_pg1500vus_20260518_002721",            vus = 1500L),
  list(label = "MVC 200t",   fase = "B", fw = "mvc",     folder = "mvc_io_mvc_db_pg_maquina_upgrade_config_200t_20260518_040239",  vus = 1500L),
  list(label = "MVC 400t",   fase = "B", fw = "mvc",     folder = "mvc_io_mvc_db_pg_maquina_upgrade_config_400t_20260518_042925",  vus = 1500L),
  list(label = "MVC 800t",   fase = "B", fw = "mvc",     folder = "mvc_io_mvc_db_pg_maquina_upgrade_config_800t_20260518_044159",  vus = 1500L),
  list(label = "MVC 1500t",  fase = "B", fw = "mvc",     folder = "mvc_io_mvc_db_pg_maquina_upgrade_config_1500t_20260518_045821", vus = 1500L),
  list(label = "WebFlux",    fase = "B", fw = "webflux", folder = "webflux_io_webflux_db_pg_maquina_upgrade_config_20260518_051006", vus = 1500L)
)

REPS_IDX <- 2:3

read_latency_reps <- function(cfg, reps_idx) {
  final_dir <- file.path(k6_results, cfg$folder)
  do.call(rbind, lapply(reps_idx, function(r) {
    final_f <- file.path(final_dir, sprintf("io_%d_%s_%d.csv", cfg$vus, cfg$fw, r))
    if (!file.exists(final_f)) stop("Arquivo nao encontrado: ", final_f)
    read.csv(final_f, stringsAsFactors = FALSE)
  }))
}

effect_label <- function(r) {
  if      (abs(r) >= 0.5) "grande"
  else if (abs(r) >= 0.3) "medio"
  else if (abs(r) >= 0.1) "pequeno"
  else                    "negligivel"
}

cat("==========================================================================\n")
cat("  WILCOXON RANK-SUM (Mann-Whitney U) \u2014 Fase A + Fase B\n")
cat("  Pares relevantes: MVC x WebFlux (mesma fase) e MVC x MVC (entre fases)\n")
cat("  H0: as duas distribuicoes de latencia sao identicas\n")
cat("  Efeito: r rank-biserial = 2W/(n1*n2) - 1\n")
cat("==========================================================================\n\n")

cat("Carregando amostras...\n")
samples <- list()
for (cfg in CONFIGS) {
  final_key <- sprintf("%s_%s", cfg$label, cfg$fase)
  cat(sprintf("  %-18s ... ", final_key))
  final_d <- read_latency_reps(cfg, REPS_IDX)$duration_ms
  samples[[final_key]] <- final_d
  cat(sprintf("n=%d\n", length(final_d)))
}
cat("\n")

run_pair <- function(label_a, label_b) {
  x  <- samples[[label_a]]
  y  <- samples[[label_b]]
  n1 <- as.double(length(x))
  n2 <- as.double(length(y))
  wt <- wilcox.test(x, y, exact = FALSE, correct = FALSE)
  final_w <- as.numeric(wt$statistic)
  r       <- (2 * final_w / (n1 * n2)) - 1
  p_str   <- if (wt$p.value < 2.2e-16) "< 2.2e-16" else sprintf("%.4e", wt$p.value)
  list(label_a = label_a, label_b = label_b,
       n_a = as.integer(n1), n_b = as.integer(n2),
       w = final_w, p_value = wt$p.value, p_str = p_str,
       r = r, efeito = effect_label(r))
}

pairs_set <- list()

mvc_configs <- c("MVC 200t", "MVC 400t", "MVC 800t", "MVC 1500t")
for (m in mvc_configs) {
  pairs_set[[length(pairs_set) + 1]] <- c(sprintf("%s_A", m), "WebFlux_A")
  pairs_set[[length(pairs_set) + 1]] <- c(sprintf("%s_B", m), "WebFlux_B")
}

for (m in mvc_configs) {
  pairs_set[[length(pairs_set) + 1]] <- c(sprintf("%s_A", m), sprintf("%s_B", m))
}

pairs_set[[length(pairs_set) + 1]] <- c("WebFlux_A", "WebFlux_B")

cat(sprintf("  %-14s  %-14s  %10s  %12s  %10s  %s\n",
            "Cenario A", "Cenario B", "n_A", "n_B", "p-valor", "r (efeito)"))
cat("  ", paste(rep("-", 90), collapse = ""), "\n", sep = "")

rows_out <- list()
for (pp in pairs_set) {
  final_res <- run_pair(pp[1], pp[2])
  cat(sprintf("  %-14s  %-14s  %10d  %12d  %10s  %+7.4f (%s)\n",
              final_res$label_a, final_res$label_b,
              final_res$n_a, final_res$n_b,
              final_res$p_str, final_res$r, final_res$efeito))
  rows_out[[length(rows_out) + 1]] <- data.frame(
    cenario_a   = final_res$label_a,
    cenario_b   = final_res$label_b,
    n_a         = final_res$n_a,
    n_b         = final_res$n_b,
    w_statistic = final_res$w,
    p_value     = final_res$p_value,
    r_biserial  = final_res$r,
    efeito      = final_res$efeito,
    stringsAsFactors = FALSE
  )
}

final_df  <- do.call(rbind, rows_out)
final_csv <- file.path(out_dir, "wilcoxon_fase_a_b_results.csv")
write.csv(final_df, final_csv, row.names = FALSE)

cat(sprintf("\nCSV exportado: %s\n", final_csv))
