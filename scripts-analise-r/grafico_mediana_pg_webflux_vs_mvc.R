#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) {
  stop("Uso: Rscript grafico_mediana_pg_webflux_vs_mvc.R <pasta_webflux> <pasta_mvc> [vus]")
}

dir_wf <- args[1]
dir_mvc <- args[2]
vus <- if (length(args) >= 3) as.integer(args[3]) else 1500

if (!dir.exists(dir_wf) || !dir.exists(dir_mvc)) {
  stop("Uma das pastas nao existe.")
}

ca <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", ca[grep("^--file=", ca)][1])
script_dir <- if (nzchar(file_arg)) dirname(normalizePath(file_arg)) else getwd()
repo_root <- normalizePath(file.path(script_dir, ".."))
out_dir <- file.path(repo_root, "graficos", "db-pg")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

p50_rep <- function(dir, fw, vus, n_reps = 3) {
  v <- numeric(n_reps)
  for (r in seq_len(n_reps)) {
    f <- file.path(dir, sprintf("io_%d_%s_%d.csv", vus, fw, r))
    if (!file.exists(f)) stop("Arquivo nao encontrado: ", f)
    dt <- read.csv(f, stringsAsFactors = FALSE)
    v[r] <- as.numeric(quantile(dt$duration_ms, 0.5))
  }
  v
}

p50_wf <- p50_rep(dir_wf, "webflux", vus)
p50_mvc <- p50_rep(dir_mvc, "mvc", vus)

dt <- data.frame(
  rep = paste0("Rep ", 1:3),
  WEBFLUX = p50_wf,
  MVC = p50_mvc,
  check.names = FALSE
)

slug <- paste0(basename(dir_wf), "__vs__", basename(dir_mvc))
out_png <- file.path(out_dir, paste0("mediana_p50_", slug, ".png"))
out_csv <- file.path(out_dir, paste0("mediana_p50_", slug, ".csv"))

dt_long <- data.frame(
  rep = rep(paste0("Rep ", 1:3), each = 2),
  framework = rep(c("WEBFLUX", "MVC"), 3),
  p50_ms = c(rbind(p50_wf, p50_mvc))
)
write.csv(dt_long, out_csv, row.names = FALSE)
cat("Tabela salva:", out_csv, "\n")
print(dt)

mat <- rbind(WEBFLUX = p50_wf, MVC = p50_mvc)
colnames(mat) <- paste0("Rep ", 1:3)

png(out_png, width = 900, height = 550, res = 110)
par(mar = c(4.5, 4.5, 5, 1), mgp = c(2.5, 0.7, 0))
ylim <- c(0, max(mat) * 1.18)
bp <- barplot(
  mat,
  beside = TRUE,
  col = c("#2E86AB", "#E63946"),
  border = NA,
  ylab = "Mediana (ms)",
  xlab = "Repeticao",
  main = "Mediana da latencia (P50) por repeticao — PostgreSQL (pg_sleep)",
  sub = sprintf(
    "%d VUs | /api/io | %s vs %s",
    vus, basename(dir_wf), basename(dir_mvc)
  ),
  ylim = ylim,
  cex.names = 1.05,
  cex.lab = 1.05,
  cex.main = 1.05,
  font.main = 2
)
legend(
  "topright",
  legend = c("WebFlux", "MVC"),
  fill = c("#2E86AB", "#E63946"),
  border = NA,
  bty = "n"
)
text(
  bp,
  as.vector(mat) + max(mat) * 0.02,
  labels = sprintf("%.1f ms", as.vector(mat)),
  cex = 0.95,
  font = 2
)
mtext("Fonte: k6 CSV filtrado (fase steady)", side = 1, line = 4, cex = 0.85, col = "gray30")
dev.off()

cat("Grafico salvo:", out_png, "\n")
