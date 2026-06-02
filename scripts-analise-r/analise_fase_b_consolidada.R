#!/usr/bin/env Rscript

suppressMessages({
  library(data.table)
  if (!requireNamespace("effsize", quietly = TRUE)) install.packages("effsize", repos = "http://cran.r-project.org")
  library(effsize)
  library(ggplot2)
})

base_dir <- "./results"
out_dir <- file.path(base_dir, "graficos_fase_b")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

dir_wf <- list.files(base_dir, pattern = "^webflux_io_http_downstream_", full.names = TRUE)[1]
if (is.na(dir_wf)) {
  stop("Pasta de WebFlux ancora HTTP downstream nao encontrada em ", base_dir)
}

dir_mvc_200 <- list.files(base_dir, pattern = "^mvc_io_http_downstream_", full.names = TRUE)[1]
if (is.na(dir_mvc_200)) {
  stop("Pasta de MVC ancora HTTP downstream (threads=200) nao encontrada em ", base_dir)
}

dirs_b <- list.files(base_dir, pattern = "^mvc_io_fase_b_threads", full.names = TRUE)
if (length(dirs_b) == 0) {
  stop("Nenhuma pasta de Fase B encontrada (mvc_io_fase_b_threads*)")
}

read_reps <- function(dir_path, framework, vus = 1500, n_reps = 2) {
  reps <- list()
  for (r in 1:n_reps) {
    f <- file.path(dir_path, paste0("io_", vus, "_", framework, "_", r, "_min.csv"))
    if (file.exists(f)) {
      reps[[length(reps) + 1]] <- fread(f)
    }
  }
  reps
}

stats_quantis <- function(reps) {
  all_dt <- rbindlist(reps)
  duracao_s <- max(all_dt$timestamp) - min(all_dt$timestamp)
  list(
    n = nrow(all_dt),
    p50 = quantile(all_dt$duration_ms, 0.50),
    p95 = quantile(all_dt$duration_ms, 0.95),
    p99 = quantile(all_dt$duration_ms, 0.99),
    p999 = quantile(all_dt$duration_ms, 0.999),
    mean = mean(all_dt$duration_ms),
    sd = sd(all_dt$duration_ms),
    rps = nrow(all_dt) / duracao_s
  )
}

read_metricas <- function(dir_path, framework, vus = 1500, n_reps = 2) {
  ms <- list()
  for (r in 1:n_reps) {
    f <- file.path(dir_path, paste0("metricas_", vus, "_", framework, "_", r, ".csv"))
    if (file.exists(f)) {
      m <- fread(f)
      m$rep <- r
      ms[[length(ms) + 1]] <- m
    }
  }
  if (length(ms) == 0) return(NULL)
  rbindlist(ms, fill = TRUE)
}

mediana_safe <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  v <- v[!is.na(v) & v > 0]
  if (length(v) == 0) NA_real_ else median(v)
}

max_safe <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  v <- v[!is.na(v)]
  if (length(v) == 0) NA_real_ else max(v)
}

cat("=========================================================\n")
cat("ANALISE FASE B - TUNING DE THREADS DO TOMCAT (MVC)\n")
cat("=========================================================\n\n")

reps_wf <- read_reps(dir_wf, "webflux")
m_wf <- read_metricas(dir_wf, "webflux")
s_wf <- stats_quantis(reps_wf)

cat("=== WebFlux (referencia) ===\n")
cat(sprintf("Pasta: %s\n", dir_wf))
cat(sprintf("P50=%.0f | P95=%.0f | P99=%.0f | P999=%.0f | rps=%.0f\n",
            s_wf$p50, s_wf$p95, s_wf$p99, s_wf$p999, s_wf$rps * length(reps_wf)))
cat(sprintf("CPU%% mediano: %.1f | RAM RSS mediana: %.0f MB | Threads max: %.0f\n\n",
            mediana_safe(m_wf$cpu_pct),
            mediana_safe(m_wf$mem_rss_kb)/1024,
            max_safe(m_wf$threads_total)))

config_dirs <- list("200" = dir_mvc_200)
for (d in dirs_b) {
  threads_str <- gsub(".*threads([0-9]+).*", "\\1", basename(d))
  config_dirs[[threads_str]] <- d
}

config_dirs <- config_dirs[order(as.numeric(names(config_dirs)))]

cat("=== MVC com diferentes threads.max ===\n")

resultados <- data.table()

for (threads_str in names(config_dirs)) {
  dir_mvc <- config_dirs[[threads_str]]
  threads <- as.numeric(threads_str)

  reps_mvc <- read_reps(dir_mvc, "mvc")
  m_mvc <- read_metricas(dir_mvc, "mvc")

  if (length(reps_mvc) == 0) {
    cat(sprintf("AVISO: threads=%s sem dados\n", threads_str))
    next
  }

  s_mvc <- stats_quantis(reps_mvc)

  cpu_med <- mediana_safe(m_mvc$cpu_pct)
  cpu_max <- max_safe(m_mvc$cpu_pct)
  rss_med_mb <- mediana_safe(m_mvc$mem_rss_kb) / 1024
  rss_max_mb <- max_safe(m_mvc$mem_rss_kb) / 1024
  threads_max <- max_safe(m_mvc$threads_total)
  ygc_max <- if ("ygc" %in% names(m_mvc)) max_safe(m_mvc$ygc) else NA_real_
  fgc_max <- if ("fgc" %in% names(m_mvc)) max_safe(m_mvc$fgc) else NA_real_
  heap_used_max_mb <- if ("heap_used_kb" %in% names(m_mvc)) max_safe(m_mvc$heap_used_kb) / 1024 else NA_real_

  gap_p50 <- (s_mvc$p50 / s_wf$p50 - 1) * 100
  gap_p95 <- (s_mvc$p95 / s_wf$p95 - 1) * 100
  gap_p99 <- (s_mvc$p99 / s_wf$p99 - 1) * 100
  gap_p999 <- (s_mvc$p999 / s_wf$p999 - 1) * 100
  rps_ratio <- (s_mvc$rps * length(reps_mvc)) / (s_wf$rps * length(reps_wf))

  cat(sprintf("\n--- threads=%s (%s) ---\n", threads_str, basename(dir_mvc)))
  cat(sprintf("Latencia: P50=%-5.0f P95=%-5.0f P99=%-5.0f P999=%-5.0f | rps=%-5.0f\n",
              s_mvc$p50, s_mvc$p95, s_mvc$p99, s_mvc$p999, s_mvc$rps * length(reps_mvc)))
  cat(sprintf("Gap vs WF: P50 %+6.1f%% | P95 %+6.1f%% | P99 %+6.1f%% | P999 %+6.1f%% | rps %.2fx\n",
              gap_p50, gap_p95, gap_p99, gap_p999, rps_ratio))
  cat(sprintf("Recursos: CPU%% med=%.1f max=%.1f | RAM med=%.0f max=%.0f MB | Threads max=%.0f\n",
              cpu_med, cpu_max, rss_med_mb, rss_max_mb, threads_max))
  if (!is.na(ygc_max)) {
    cat(sprintf("JVM: YGC count=%.0f | FGC count=%.0f | Heap used max=%.0f MB\n",
                ygc_max, fgc_max, heap_used_max_mb))
  }

  resultados <- rbind(resultados, data.table(
    threads = threads,
    p50 = s_mvc$p50, p95 = s_mvc$p95, p99 = s_mvc$p99, p999 = s_mvc$p999,
    rps = s_mvc$rps * length(reps_mvc),
    gap_p50 = gap_p50, gap_p99 = gap_p99, gap_p999 = gap_p999,
    cpu_med = cpu_med, rss_max_mb = rss_max_mb, threads_max = threads_max,
    ygc = ygc_max, heap_used_max_mb = heap_used_max_mb
  ))
}

ref_row <- data.table(
  threads = NA_real_,
  p50 = s_wf$p50, p95 = s_wf$p95, p99 = s_wf$p99, p999 = s_wf$p999,
  rps = s_wf$rps * length(reps_wf),
  gap_p50 = 0, gap_p99 = 0, gap_p999 = 0,
  cpu_med = mediana_safe(m_wf$cpu_pct),
  rss_max_mb = max_safe(m_wf$mem_rss_kb)/1024,
  threads_max = max_safe(m_wf$threads_total),
  ygc = if ("ygc" %in% names(m_wf)) max_safe(m_wf$ygc) else NA_real_,
  heap_used_max_mb = if ("heap_used_kb" %in% names(m_wf)) max_safe(m_wf$heap_used_kb)/1024 else NA_real_
)

cat("\n=========================================================\n")
cat("TABELA CONSOLIDADA\n")
cat("=========================================================\n")
print(resultados, digits = 4)

if (nrow(resultados) > 0) {
  resultados$threads_label <- paste0("MVC ", resultados$threads, "t")

  p1 <- ggplot(resultados, aes(x = threads, y = p50)) +
    geom_line(linewidth = 1, color = "#E63946") +
    geom_point(size = 3, color = "#E63946") +
    geom_hline(yintercept = s_wf$p50, linetype = "dashed", color = "#2E86AB", linewidth = 1) +
    annotate("text", x = max(resultados$threads), y = s_wf$p50, label = "WebFlux P50",
             vjust = -0.6, hjust = 1, color = "#2E86AB") +
    geom_text(aes(label = sprintf("%.0fms", p50)), vjust = -0.7, size = 3.2) +
    scale_x_continuous(breaks = resultados$threads) +
    labs(title = "Curva de aproximacao: P50 do MVC vs WebFlux",
         subtitle = "Quanto mais threads, mais o MVC se aproxima do WebFlux na mediana",
         x = "Tomcat threads.max", y = "Latencia P50 (ms)") +
    theme_minimal(base_size = 13) +
    theme(plot.title = element_text(face = "bold"))

  ggsave(file.path(out_dir, "01_curva_aproximacao_p50.png"), p1, width = 10, height = 6, dpi = 120)

  p2 <- ggplot(resultados, aes(x = threads, y = rss_max_mb)) +
    geom_line(linewidth = 1, color = "#F4A261") +
    geom_point(size = 3, color = "#F4A261") +
    geom_text(aes(label = sprintf("%.0fMB", rss_max_mb)), vjust = -0.7, size = 3.2) +
    scale_x_continuous(breaks = resultados$threads) +
    labs(title = "Custo de memoria do MVC com tuning de threads",
         x = "Tomcat threads.max", y = "RAM RSS maxima (MB)") +
    theme_minimal(base_size = 13) +
    theme(plot.title = element_text(face = "bold"))

  ggsave(file.path(out_dir, "02_memoria_vs_threads.png"), p2, width = 10, height = 6, dpi = 120)

  resultados[, p50_norm := (p50 - s_wf$p50) / s_wf$p50 * 100]
  resultados[, mem_norm := rss_max_mb / max(rss_max_mb) * 100]

  p3 <- ggplot(resultados, aes(x = threads)) +
    geom_line(aes(y = p50_norm, color = "P50 gap (%)"), linewidth = 1) +
    geom_point(aes(y = p50_norm, color = "P50 gap (%)"), size = 3) +
    geom_line(aes(y = mem_norm, color = "RAM (%)"), linewidth = 1) +
    geom_point(aes(y = mem_norm, color = "RAM (%)"), size = 3) +
    scale_color_manual(values = c("P50 gap (%)" = "#E63946", "RAM (%)" = "#F4A261")) +
    scale_x_continuous(breaks = resultados$threads) +
    labs(title = "Trade-off latencia vs memoria - Fase B",
         subtitle = "Latencia diminui mas memoria aumenta com mais threads",
         x = "Tomcat threads.max", y = "Valor (%)", color = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "top",
          plot.title = element_text(face = "bold"))

  ggsave(file.path(out_dir, "03_tradeoff_latencia_memoria.png"), p3, width = 10, height = 6, dpi = 120)

  cat(sprintf("\nGraficos salvos em: %s\n", out_dir))
}

cat("\n=========================================================\n")
cat("CRITERIO 'MVC TUNING ACEITAVEL' (do PLANEJAMENTO)\n")
cat("=========================================================\n")
cat("Definicao:\n")
cat("  - P99 do MVC <= P99 do WebFlux + 25%%\n")
cat("  - P999 do MVC <= P999 do WebFlux + 30%%\n")
cat("  - CPU% medio < 80%%\n")
cat("  - RAM < 80%% do limite (assumindo 16GB = 12.8GB limite)\n\n")

if (nrow(resultados) > 0) {
  for (i in 1:nrow(resultados)) {
    r <- resultados[i]
    p99_ok <- r$gap_p99 <= 25
    p999_ok <- r$gap_p999 <= 30
    cpu_ok <- r$cpu_med < 80
    ram_ok <- r$rss_max_mb < 12800
    todos_ok <- p99_ok && p999_ok && cpu_ok && ram_ok

    cat(sprintf("threads=%-4d | P99 %-6s | P999 %-6s | CPU %-6s | RAM %-6s | %s\n",
                r$threads,
                if(p99_ok) "OK" else "FAIL",
                if(p999_ok) "OK" else "FAIL",
                if(cpu_ok) "OK" else "FAIL",
                if(ram_ok) "OK" else "FAIL",
                if(todos_ok) "ACEITAVEL" else "NAO ACEITAVEL"))
  }
}

cat("\n")
