#!/usr/bin/env Rscript

suppressMessages({
  .libPaths(c("~/R/library", .libPaths()))
  library(data.table)
})

resolve_base <- function() {
  args_full <- commandArgs(trailingOnly = FALSE)
  file_flag <- "--file="
  script_arg <- grep(file_flag, args_full, value = TRUE)
  if (length(script_arg) > 0) {
    script_path <- normalizePath(sub(file_flag, "", script_arg[1]))
    return(normalizePath(file.path(dirname(script_path), "..", "k6-performance-files", "results")))
  }
  normalizePath("../k6-performance-files/results")
}

CONFIGS <- list(
  list(label = "MVC  200t", framework = "mvc",     threads = 200,  folder = "mvc_io_mvc_db_pg_20260515_103153",      file_vus = 1500),
  list(label = "MVC  400t", framework = "mvc",     threads = 400,  folder = "mvc_io_mvc_db_pg400t_20260515_110934",  file_vus = 1500),
  list(label = "MVC  800t", framework = "mvc",     threads = 800,  folder = "mvc_io_mvc_db_pg800t_20260515_112356",  file_vus = 1500),
  list(label = "MVC 1500t", framework = "mvc",     threads = 1500, folder = "mvc_io_mvc_db_pg1500vus1500t_20260517_173202", file_vus = 1500),
  list(label = "WebFlux",   framework = "webflux", threads = NA,   folder = "webflux_io_wf_db_pg_20260515_105017",   file_vus = 1500)
)

N_REPS   <- 3
SKIP_REP1 <- TRUE

read_reps <- function(dir_path, framework, file_vus, n_reps) {
  reps <- vector("list", n_reps)
  for (r in seq_len(n_reps)) {
    f <- file.path(dir_path, sprintf("io_%d_%s_%d.csv", file_vus, framework, r))
    if (!file.exists(f)) stop("Arquivo nao encontrado: ", f)
    reps[[r]] <- fread(f, showProgress = FALSE)
  }
  reps
}

stats_rep <- function(dt) {
  dur_s <- max(dt$timestamp) - min(dt$timestamp)
  list(
    n    = nrow(dt),
    p50  = as.numeric(quantile(dt$duration_ms, 0.500)),
    p95  = as.numeric(quantile(dt$duration_ms, 0.950)),
    p99  = as.numeric(quantile(dt$duration_ms, 0.990)),
    p999 = as.numeric(quantile(dt$duration_ms, 0.999)),
    mean = mean(dt$duration_ms),
    sd   = sd(dt$duration_ms),
    max  = max(dt$duration_ms),
    rps  = nrow(dt) / dur_s
  )
}

cv_pct <- function(vals) {
  m <- mean(vals)
  if (m == 0) return(0)
  sd(vals) / m * 100
}

cv_label <- function(cv) {
  if      (cv < 1) "OK"
  else if (cv < 5) "ALERTA"
  else             "RUIM"
}

print_cv_block <- function(reps, label) {
  cat(sprintf("  [%s]\n", label))
  metrics <- list(
    list(name = "P50",  q = 0.500),
    list(name = "P95",  q = 0.950),
    list(name = "P99",  q = 0.990),
    list(name = "P999", q = 0.999)
  )

  header <- sprintf("    %-6s |", "Metrica")
  for (i in seq_along(reps)) header <- paste0(header, sprintf("   Rep%-2d    |", i))
  header <- paste0(header, "    Media   |   CV%%  | Status")
  cat(header, "\n")
  sep <- paste(rep("-", nchar(header)), collapse = "")
  cat("   ", sep, "\n")

  for (info in metrics) {
    vals <- sapply(reps, function(x) quantile(x$duration_ms, info$q))
    cv   <- cv_pct(vals)
    line <- sprintf("    %-6s |", info$name)
    for (v in vals) line <- paste0(line, sprintf(" %9.1f  |", v))
    line <- paste0(line, sprintf(" %9.1f  | %5.2f%% | %s", mean(vals), cv, cv_label(cv)))
    cat(line, "\n")
  }

  rps_vals <- sapply(reps, function(x) {
    dur_s <- max(x$timestamp) - min(x$timestamp)
    nrow(x) / dur_s
  })
  cv_rps <- cv_pct(rps_vals)
  line <- sprintf("    %-6s |", "RPS")
  for (v in rps_vals) line <- paste0(line, sprintf(" %9.0f  |", v))
  line <- paste0(line, sprintf(" %9.0f  | %5.2f%% | %s", mean(rps_vals), cv_rps, cv_label(cv_rps)))
  cat(line, "\n\n")
}

summary_rows <- list()

results_dir <- resolve_base()

cat("==========================================================================\n")
cat("  ANALISE DE COEFICIENTE DE VARIACAO — MVC (threads) vs WebFlux\n")
cat("  Experimento: PostgreSQL / IO-bound | 3 repeticoes por cenario\n")
cat("==========================================================================\n\n")

for (cfg in CONFIGS) {
  dir_path <- file.path(results_dir, cfg$folder)
  if (!dir.exists(dir_path)) {
    cat(sprintf("AVISO: pasta nao encontrada para '%s': %s\n\n", cfg$label, dir_path))
    next
  }

  cat(sprintf("------------------------------------------------------------------\n"))
  cat(sprintf("  CENARIO: %s\n", cfg$label))
  cat(sprintf("  Pasta  : %s\n", cfg$folder))
  cat("------------------------------------------------------------------\n\n")

  reps <- read_reps(dir_path, cfg$framework, cfg$file_vus, N_REPS)

  cat("  Estatisticas por repeticao:\n")
  for (r in seq_along(reps)) {
    s <- stats_rep(reps[[r]])
    cat(sprintf("    Rep %d: n=%-7d | RPS=%-6.0f | P50=%-7.1f | P95=%-7.1f | P99=%-7.1f | P999=%-8.1f\n",
                r, s$n, s$rps, s$p50, s$p95, s$p99, s$p999))
  }
  cat("\n")

  print_cv_block(reps, "TODAS AS REPETICOES")

  if (SKIP_REP1 && length(reps) >= 3) {
    print_cv_block(reps[-1], "SEM REP1 (descarte de warmup)")
  }

  reps_used <- if (SKIP_REP1 && length(reps) >= 3) reps[-1] else reps
  metrics_q <- list(P50 = 0.500, P95 = 0.950, P99 = 0.990, P999 = 0.999)
  row <- list(cenario = cfg$label)
  for (nm in names(metrics_q)) {
    vals <- sapply(reps_used, function(x) quantile(x$duration_ms, metrics_q[[nm]]))
    row[[paste0(nm, "_media")]] <- round(mean(vals), 1)
    row[[paste0(nm, "_cv")]]    <- round(cv_pct(vals), 2)
  }
  rps_v <- sapply(reps_used, function(x) nrow(x) / (max(x$timestamp) - min(x$timestamp)))
  row[["RPS_media"]] <- round(mean(rps_v), 0)
  row[["RPS_cv"]]    <- round(cv_pct(rps_v), 2)
  summary_rows[[length(summary_rows) + 1]] <- row
}

cat("==========================================================================\n")
cat("  RESUMO CONSOLIDADO (reps 2+3, sem Rep1)\n")
cat("==========================================================================\n\n")

cat(sprintf("  %-10s | %8s | %5s | %8s | %5s | %8s | %5s | %8s | %5s | %7s | %5s\n",
            "Cenario", "P50(ms)", "CV%", "P95(ms)", "CV%", "P99(ms)", "CV%", "P999(ms)", "CV%", "RPS", "CV%"))
cat(sprintf("  %s\n", paste(rep("-", 110), collapse = "")))

for (row in summary_rows) {
  cat(sprintf("  %-10s | %8.1f | %5.2f | %8.1f | %5.2f | %8.1f | %5.2f | %8.1f | %5.2f | %7.0f | %5.2f\n",
              row$cenario,
              row$P50_media,  row$P50_cv,
              row$P95_media,  row$P95_cv,
              row$P99_media,  row$P99_cv,
              row$P999_media, row$P999_cv,
              row$RPS_media,  row$RPS_cv))
}

cat("\n")
cat("  Legenda CV%%: < 1%% = OK | 1-5%% = ALERTA | > 5%% = RUIM\n")
cat("==========================================================================\n")
