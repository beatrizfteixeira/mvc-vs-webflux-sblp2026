#!/usr/bin/env Rscript

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root  <- normalizePath(file.path(script_dir, ".."))

CONFIGS_B <- list(
  list(label = "MVC 250t",  fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_upgrade_250t_20260523_050135",
       reps_use = 3:5),
  list(label = "MVC 500t",  fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_upgrade_500t_20260523_180736",
       reps_use = 3:5),
  list(label = "MVC 750t",  fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_750threads_20260521_184952",
       reps_use = 3:5),
  list(label = "MVC 1000t", fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_1000threads_20260521_192716",
       reps_use = 3:5),
  list(label = "MVC 1250t", fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_upgrade_1250t_20260523_052639",
       reps_use = 3:5),
  list(label = "MVC 1500t", fw = "mvc",
       path = "k6-performance-files/results/mvc_io_mvc_db_pg_ec2_2xlarge_20_05_1500threads_20260521_195107",
       reps_use = 3:5),
  list(label = "WebFlux",   fw = "webflux",
       path = "k6-performance-files/results/webflux_io_webflux_db_pg_ec2_2xlarge-21-05_20260522_030516",
       reps_use = 3:5)
)

p95_means_per_rep <- function(cfg) {
  sapply(cfg$reps_use, function(r) {
    d <- read.csv(file.path(repo_root, cfg$path,
                            sprintf("io_1500_%s_%d.csv", cfg$fw, r)),
                  stringsAsFactors = FALSE)
    quantile(d$duration_ms, 0.95, names = FALSE)
  })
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

wf <- CONFIGS_B[[which(sapply(CONFIGS_B, function(x) x$label) == "WebFlux")]]
p95_wf <- p95_means_per_rep(wf)

cat(sprintf("WebFlux (B) P95 medias por rep: %s\n",
            paste(sprintf("%.2f", p95_wf), collapse = ", ")))
cat("\n")

cat(sprintf("%-12s  %8s  %12s  %10s  %s\n",
            "Comparacao", "shapiro_p", "teste", "d_Cohen", "p_value"))
cat(strrep("-", 80), "\n", sep = "")

for (cfg in CONFIGS_B) {
  if (cfg$label == "WebFlux") next
  p95_mvc <- p95_means_per_rep(cfg)
  sh_mvc <- shapiro.test(p95_mvc)$p.value
  sh_wf  <- shapiro.test(p95_wf)$p.value
  use_t  <- (sh_mvc > 0.05) && (sh_wf > 0.05)

  if (use_t) {
    tt <- t.test(p95_mvc, p95_wf, var.equal = FALSE)
    d  <- cohens_d(p95_mvc, p95_wf)
    cat(sprintf("%-12s vs WF  %8.3f  %12s  %+10.4f  %s  p=%.4f  %s\n",
                cfg$label, min(sh_mvc, sh_wf), "t-Welch", d,
                magnitude(d), tt$p.value,
                ifelse(p95_mvc[1] > p95_wf[1], "MVC pior", "WF pior")))
  } else {
    wt <- wilcox.test(p95_mvc, p95_wf, exact = FALSE)
    cat(sprintf("%-12s vs WF  %8.3f  %12s  %s  p=%.4f\n",
                cfg$label, min(sh_mvc, sh_wf), "Wilcoxon", "-",
                wt$p.value))
  }
}
