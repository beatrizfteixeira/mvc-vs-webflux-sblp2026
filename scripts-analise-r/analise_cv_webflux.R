#!/usr/bin/env Rscript

suppressMessages({
  library(data.table)
})

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) {
  stop("Uso: Rscript analise_cv_webflux.R <pasta_resultado> <vus>")
}

dir_path <- args[1]
vus <- as.integer(args[2])
n_reps <- if (length(args) >= 3) as.integer(args[3]) else 2

if (!dir.exists(dir_path)) {
  stop("Pasta nao encontrada: ", dir_path)
}

read_reps <- function(dir_path, framework, vus, n_reps) {
  reps <- list()
  for (r in 1:n_reps) {
    f <- file.path(dir_path, paste0("io_", vus, "_", framework, "_", r, ".csv"))
    if (!file.exists(f)) {
      stop("Arquivo nao encontrado: ", f)
    }
    reps[[r]] <- fread(f)
  }
  reps
}

stats_rep <- function(dt) {
  duracao_s <- max(dt$timestamp) - min(dt$timestamp)
  list(
    n = nrow(dt),
    p50 = quantile(dt$duration_ms, 0.50),
    p95 = quantile(dt$duration_ms, 0.95),
    p99 = quantile(dt$duration_ms, 0.99),
    p999 = quantile(dt$duration_ms, 0.999),
    mean = mean(dt$duration_ms),
    sd = sd(dt$duration_ms),
    max = max(dt$duration_ms),
    rps = nrow(dt) / duracao_s
  )
}

cv_pct <- function(values) {
  m <- mean(values)
  if (m == 0) return(0)
  sd(values) / m * 100
}

cv_label <- function(cv) {
  if (cv < 1) "OK"
  else if (cv < 5) "ALERTA"
  else "RUIM"
}

cat("==========================================================\n")
cat(sprintf("ANALISE DE CV - WebFlux %d VUs\n", vus))
cat(sprintf("Pasta: %s\n", basename(dir_path)))
cat(sprintf("Repeticoes: %d\n", n_reps))
cat("Criterio Fase A: CV%% < 1%% entre reps\n")
cat("==========================================================\n\n")

reps <- read_reps(dir_path, "webflux", vus, n_reps)

for (r in seq_along(reps)) {
  s <- stats_rep(reps[[r]])
  cat(sprintf("Rep %d: n=%-7d | rps=%-6.0f | P50=%-7.1f | P95=%-7.1f | P99=%-7.1f | P999=%-8.1f | max=%-8.1f\n",
              r, s$n, s$rps, s$p50, s$p95, s$p99, s$p999, s$max))
}

cat("\n")
cat(sprintf("%-10s | %10s | %10s | %8s | %-8s\n", "Metrica", "Rep1", "Rep2", "CV%", "Veredito"))
cat(paste(rep("-", 56), collapse = ""), "\n")

for (info in list(
  list(name = "P50", q = 0.50),
  list(name = "P95", q = 0.95),
  list(name = "P99", q = 0.99),
  list(name = "P999", q = 0.999)
)) {
  vals <- sapply(reps, function(x) quantile(x$duration_ms, info$q))
  cv <- cv_pct(vals)
  cat(sprintf("%-10s | %10.1f | %10.1f | %7.2f%% | %-8s\n",
              info$name, vals[1], vals[2], cv, cv_label(cv)))
}

rps_vals <- sapply(reps, function(x) {
  duracao_s <- max(x$timestamp) - min(x$timestamp)
  nrow(x) / duracao_s
})
cv_rps <- cv_pct(rps_vals)
cat(sprintf("%-10s | %10.0f | %10.0f | %7.2f%% | %-8s\n",
            "RPS", rps_vals[1], rps_vals[2], cv_rps, cv_label(cv_rps)))

cat("\n==========================================================\n")
cat("INTERPRETACAO\n")
cat("==========================================================\n")
cat("CV%% < 1%%      = OK     (criterio da Fase A, excelente reprodutibilidade)\n")
cat("CV%% 1-5%%      = ALERTA (aceitavel mas variavel; investigar antes de usar)\n")
cat("CV%% > 5%%      = RUIM   (refazer coleta com mais reps, mais warmup ou menor VUs)\n")
