#!/usr/bin/env Rscript

suppressMessages({
  library(data.table)
})

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3) {
  stop("Uso: Rscript analise_cv_generica.R <pasta> <framework> <vus> [n_reps]")
}

dir_path <- args[1]
framework <- args[2]
vus <- as.integer(args[3])
n_reps <- if (length(args) >= 4) as.integer(args[4]) else 3

if (!dir.exists(dir_path)) {
  stop("Pasta nao encontrada: ", dir_path)
}

read_reps <- function(dir_path, framework, vus, n_reps) {
  reps <- list()
  for (r in 1:n_reps) {
    f <- file.path(dir_path, sprintf("io_%d_%s_%d.csv", vus, framework, r))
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
cat(sprintf("ANALISE DE CV - %s %d VUs\n", toupper(framework), vus))
cat(sprintf("Pasta: %s\n", basename(dir_path)))
cat(sprintf("Repeticoes: %d\n", n_reps))
cat("Criterio Fase A: CV%% < 1%% entre reps\n")
cat("==========================================================\n\n")

reps <- read_reps(dir_path, framework, vus, n_reps)

cat("Estatisticas por repeticao:\n")
for (r in seq_along(reps)) {
  s <- stats_rep(reps[[r]])
  cat(sprintf("  Rep %d: n=%-7d | rps=%-6.0f | P50=%-7.1f | P95=%-7.1f | P99=%-7.1f | P999=%-8.1f | max=%-8.1f\n",
              r, s$n, s$rps, s$p50, s$p95, s$p99, s$p999, s$max))
}
cat("\n")

print_cv_table <- function(reps_subset, label) {
  cat(sprintf("=== %s ===\n", label))
  header <- sprintf("%-8s |", "Metrica")
  for (i in seq_along(reps_subset)) header <- paste0(header, sprintf(" %10s |", paste0("Rep", i)))
  header <- paste0(header, sprintf(" %8s | %8s | %-8s", "media", "CV%", "Veredito"))
  cat(header, "\n")
  cat(paste(rep("-", nchar(header)), collapse = ""), "\n")

  metrics <- list(
    list(name = "P50",  q = 0.50),
    list(name = "P95",  q = 0.95),
    list(name = "P99",  q = 0.99),
    list(name = "P999", q = 0.999)
  )

  for (info in metrics) {
    vals <- sapply(reps_subset, function(x) quantile(x$duration_ms, info$q))
    cv <- cv_pct(vals)
    line <- sprintf("%-8s |", info$name)
    for (v in vals) line <- paste0(line, sprintf(" %10.1f |", v))
    line <- paste0(line, sprintf(" %8.1f | %7.2f%% | %-8s", mean(vals), cv, cv_label(cv)))
    cat(line, "\n")
  }

  rps_vals <- sapply(reps_subset, function(x) {
    duracao_s <- max(x$timestamp) - min(x$timestamp)
    nrow(x) / duracao_s
  })
  cv_rps <- cv_pct(rps_vals)
  line <- sprintf("%-8s |", "RPS")
  for (v in rps_vals) line <- paste0(line, sprintf(" %10.0f |", v))
  line <- paste0(line, sprintf(" %8.0f | %7.2f%% | %-8s", mean(rps_vals), cv_rps, cv_label(cv_rps)))
  cat(line, "\n\n")
}

print_cv_table(reps, "TODAS AS REPETICOES")

if (length(reps) >= 2) {
  print_cv_table(reps[-1], "DESCARTANDO REP 1 (regra: rep 1 = warmup adicional)")
}

cat("==========================================================\n")
cat("INTERPRETACAO\n")
cat("==========================================================\n")
cat("CV% < 1%      = OK     (criterio da Fase A, excelente reprodutibilidade)\n")
cat("CV% 1-5%      = ALERTA (aceitavel mas variavel; investigar antes de usar)\n")
cat("CV% > 5%      = RUIM   (refazer coleta com mais reps, mais warmup ou menor VUs)\n")
