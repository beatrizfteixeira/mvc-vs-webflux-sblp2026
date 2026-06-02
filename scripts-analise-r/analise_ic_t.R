#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

k6_results <- file.path(repo_root, "k6-performance-files", "results")
out_dir    <- file.path(repo_root, "analises-r", "output")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

REPS_IDX <- 2:3
CONF     <- 0.95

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

per_rep_stats <- function(cfg, rep_idx) {
  final_f <- file.path(k6_results, cfg$folder, sprintf("io_%d_%s_%d.csv", cfg$vus, cfg$fw, rep_idx))
  if (!file.exists(final_f)) stop("Arquivo nao encontrado: ", final_f)
  final_d <- read.csv(final_f, stringsAsFactors = FALSE)
  final_q <- quantile(final_d$duration_ms, probs = c(0.50, 0.95, 0.99), names = FALSE)
  final_rps <- nrow(final_d) / (max(final_d$timestamp) - min(final_d$timestamp))
  c(P50 = final_q[1], P95 = final_q[2], P99 = final_q[3], RPS = final_rps)
}

ic_t <- function(values, conf = 0.95) {
  final_n <- length(values)
  final_m <- mean(values)
  if (final_n < 2) return(c(mean = final_m, ic_inf = NA, ic_sup = NA, cv_pct = NA))
  final_sd <- sd(values)
  final_se <- final_sd / sqrt(final_n)
  final_t  <- qt(1 - (1 - conf) / 2, df = final_n - 1)
  c(mean   = final_m,
    ic_inf = final_m - final_t * final_se,
    ic_sup = final_m + final_t * final_se,
    cv_pct = ifelse(final_m != 0, final_sd / final_m * 100, NA))
}

cat("==========================================================================\n")
cat(sprintf("  IC %d%% t-Student sobre P50, P95, P99 e RPS \u2014 n = %d reps (reps %s)\n",
            as.integer(CONF * 100), length(REPS_IDX), paste(REPS_IDX, collapse = ", ")))
cat(sprintf("  t critico (df=%d): %.3f\n", length(REPS_IDX) - 1L,
            qt(1 - (1 - CONF) / 2, df = length(REPS_IDX) - 1L)))
cat("==========================================================================\n\n")

rows_out <- list()

for (cfg in CONFIGS) {
  final_label <- sprintf("%s [%s]", cfg$label, cfg$fase)
  cat(sprintf("  Cenario: %-15s\n", final_label))

  rep_mat <- do.call(rbind, lapply(REPS_IDX, function(r) per_rep_stats(cfg, r)))
  colnames(rep_mat) <- c("P50", "P95", "P99", "RPS")

  for (r in seq_along(REPS_IDX)) {
    cat(sprintf("    Rep%d:  P50=%7.2f  P95=%7.2f  P99=%7.2f  RPS=%7.1f\n",
                REPS_IDX[r], rep_mat[r, "P50"], rep_mat[r, "P95"], rep_mat[r, "P99"], rep_mat[r, "RPS"]))
  }

  for (m in colnames(rep_mat)) {
    final_ic <- ic_t(rep_mat[, m], conf = CONF)
    cat(sprintf("    %-3s:   media=%8.2f  IC%d%%=[%8.2f, %8.2f]  CV%%=%.3f\n",
                m, final_ic["mean"], as.integer(CONF * 100), final_ic["ic_inf"], final_ic["ic_sup"], final_ic["cv_pct"]))
    rows_out[[length(rows_out) + 1]] <- data.frame(
      cenario     = cfg$label,
      fase        = cfg$fase,
      framework   = cfg$fw,
      metrica     = m,
      n_reps      = length(REPS_IDX),
      media       = unname(final_ic["mean"]),
      ic_inf_95   = unname(final_ic["ic_inf"]),
      ic_sup_95   = unname(final_ic["ic_sup"]),
      largura_ic  = unname(final_ic["ic_sup"] - final_ic["ic_inf"]),
      cv_pct      = unname(final_ic["cv_pct"]),
      stringsAsFactors = FALSE
    )
  }
  cat("\n")
}

final_df  <- do.call(rbind, rows_out)
final_csv <- file.path(out_dir, "ic_t_results.csv")
write.csv(final_df, final_csv, row.names = FALSE)

cat("==========================================================================\n")
cat("  Resumo \u2014 IC 95% por cenario (apenas P50, P95, P99)\n")
cat("==========================================================================\n\n")
cat(sprintf("  %-12s %-5s %-7s %12s %28s %8s\n",
            "Cenario", "Fase", "Metrica", "Media", "IC 95%", "CV%"))
cat("  ", paste(rep("-", 80), collapse = ""), "\n", sep = "")
for (i in seq_len(nrow(final_df))) {
  if (final_df$metrica[i] == "RPS") next
  cat(sprintf("  %-12s %-5s %-7s %12.2f      [%8.2f, %8.2f]  %6.2f\n",
              final_df$cenario[i], final_df$fase[i], final_df$metrica[i],
              final_df$media[i], final_df$ic_inf_95[i], final_df$ic_sup_95[i],
              final_df$cv_pct[i]))
}

cat(sprintf("\nCSV exportado: %s\n", final_csv))
