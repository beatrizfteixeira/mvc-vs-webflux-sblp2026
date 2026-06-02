#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

CONFIGS_A <- list(
  list(label = "MVC 250t", fw = "mvc",
       parts = list(
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_fase_a_250t_20260523_224516",
              reps = 3:5)
       )),
  list(label = "MVC 500t", fw = "mvc",
       parts = list(
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_fase_a_500t_20260523_192740",
              reps = 3:3),
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_fase_a_500t_20260523_193745",
              reps = 1:2)
       )),
  list(label = "MVC 750t", fw = "mvc",
       parts = list(
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_750threads_20260521_030812",
              reps = 3:5)
       )),
  list(label = "MVC 1000t", fw = "mvc",
       parts = list(
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1000threads_20260521_033217",
              reps = 3:5),
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1000threads_20260521_115138",
              reps = 3:5)
       )),
  list(label = "MVC 1250t", fw = "mvc",
       parts = list(
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1250threads_20260521_034930",
              reps = 3:5),
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1250threads_20260521_134006",
              reps = 3:5)
       )),
  list(label = "MVC 1500t", fw = "mvc",
       parts = list(
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1500threads_20260521_040621",
              reps = 3:5),
         list(path = "k6-performance-files/results/mvc_io_mvc_db_pg_new_20_05_1500threads_20260521_140002",
              reps = 3:5)
       )),
  list(label = "WebFlux",  fw = "webflux",
       parts = list(
         list(path = "k6-performance-files/results/20-05/webflux/webflux_io_webflux_db_pg_new_20_05_20260521_023649",
              reps = 2:3),
         list(path = "k6-performance-files/results/webflux_io_webflux_db_pg_new_20_05_21-05_20260521_153748",
              reps = 2:4)
       ))
)

p95_per_rep <- function(cfg) {
  result <- c()
  for (part in cfg$parts) {
    for (r in part$reps) {
      io <- file.path(repo_root, part$path,
                      sprintf("io_1500_%s_%d.csv", cfg$fw, r))
      d <- read.csv(io, stringsAsFactors = FALSE)
      result <- c(result, quantile(d$duration_ms, 0.95, names = FALSE))
    }
  }
  result
}

cohens_d <- function(x, y) {
  nx <- length(x); ny <- length(y)
  sx <- sd(x); sy <- sd(y)
  s_pooled <- sqrt(((nx - 1) * sx^2 + (ny - 1) * sy^2) / (nx + ny - 2))
  (mean(x) - mean(y)) / s_pooled
}

magnitude <- function(d) {
  ad <- abs(d)
  if      (ad < 0.2) "negligenciavel"
  else if (ad < 0.5) "pequeno"
  else if (ad < 0.8) "medio"
  else               "grande"
}

wf <- CONFIGS_A[[which(sapply(CONFIGS_A, function(x) x$label) == "WebFlux")]]
p95_wf <- p95_per_rep(wf)

cat("=== FASE A - Welch/Wilcoxon sobre medias por rep ===\n\n")
cat(sprintf("WebFlux (A) P95 por rep (n=%d): %s\n\n",
            length(p95_wf), paste(sprintf("%.2f", p95_wf), collapse = ", ")))

cat(sprintf("%-15s  %4s  %9s  %10s  %12s  %s\n",
            "Comparacao", "n", "shapiro_p", "teste", "efeito", "p-valor"))
cat(strrep("-", 90), "\n", sep = "")

for (cfg in CONFIGS_A) {
  if (cfg$label == "WebFlux") next
  p95_mvc <- p95_per_rep(cfg)
  cat(sprintf("%-15s P95 por rep: %s\n",
              cfg$label, paste(sprintf("%.2f", p95_mvc), collapse = ", ")))

  sh_mvc <- if (length(p95_mvc) >= 3) shapiro.test(p95_mvc)$p.value else NA
  sh_wf  <- if (length(p95_wf)  >= 3) shapiro.test(p95_wf)$p.value  else NA
  use_t <- !is.na(sh_mvc) && !is.na(sh_wf) && (sh_mvc > 0.05) && (sh_wf > 0.05)

  if (use_t) {
    tt <- t.test(p95_mvc, p95_wf, var.equal = FALSE)
    d  <- cohens_d(p95_mvc, p95_wf)
    cat(sprintf("  -> %-12s vs WF (n=%d)  shp=%.3f  t-Welch  d=%+.3f (%s)  p=%.4f\n\n",
                cfg$label, length(p95_mvc), min(sh_mvc, sh_wf), d,
                magnitude(d), tt$p.value))
  } else {
    wt <- wilcox.test(p95_mvc, p95_wf, exact = FALSE)
    W <- as.numeric(wt$statistic)
    r <- (2 * W / (as.double(length(p95_mvc)) * as.double(length(p95_wf)))) - 1
    cat(sprintf("  -> %-12s vs WF (n=%d)  shp=%.3f  Wilcoxon  r=%+.3f (%s)  p=%.4f\n\n",
                cfg$label, length(p95_mvc), min(sh_mvc, sh_wf, na.rm = TRUE),
                r, magnitude(r), wt$p.value))
  }
}
