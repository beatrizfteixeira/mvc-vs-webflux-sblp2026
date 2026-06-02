#!/usr/bin/env Rscript

suppressMessages({
  library(data.table)
  library(ggplot2)
})

base_dir <- Sys.getenv("RESULTS_DIR", unset = "../dados")
out_dir <- Sys.getenv("GRAPHICS_OUT_DIR", unset = "./graficos/fase-b")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

configs <- list(
  list(label = "WebFlux",   pasta = "webflux_io_webflux_1500vus_warm10s_steady40s_20260512_015417", framework = "webflux", color = "#2E86AB"),
  list(label = "MVC 200t",  pasta = "mvc_io_mvc_1500vus_warm10s_steady40s_20260512_020318",        framework = "mvc",     color = "#9D4EDD"),
  list(label = "MVC 400t",  pasta = "mvc_io_experimento_400t_20260512_022512",                     framework = "mvc",     color = "#F4A261"),
  list(label = "MVC 800t",  pasta = "mvc_io_experimento_800t_20260512_023807",                     framework = "mvc",     color = "#E63946"),
  list(label = "MVC 1500t", pasta = "mvc_io_experimento_1500t_20260512_024715",                    framework = "mvc",     color = "#264653")
)

reps_idx <- 2:3

percentil_por_rep <- function(cfg, q, vus = 1500) {
  vals <- numeric(0)
  for (r in reps_idx) {
    f <- file.path(base_dir, cfg$pasta, sprintf("io_%d_%s_%d.csv", vus, cfg$framework, r))
    if (!file.exists(f)) next
    dt <- fread(f)
    vals <- c(vals, quantile(dt$duration_ms, q))
  }
  mean(vals)
}

calcular_percentil <- function(q) {
  data.table(
    config = sapply(configs, function(c) c$label),
    valor  = sapply(configs, function(c) percentil_por_rep(c, q))
  )
}

ordem_configs <- sapply(configs, function(c) c$label)
cores <- setNames(sapply(configs, function(c) c$color), ordem_configs)

dados <- list(
  P50 = calcular_percentil(0.50),
  P95 = calcular_percentil(0.95),
  P99 = calcular_percentil(0.99)
)

cat("Tabela de latencias (media das reps 2 e 3):\n")
for (n in names(dados)) {
  cat(sprintf("\n%s:\n", n))
  print(dados[[n]])
}
cat("\n")

gerar_estilo1 <- function(dt, percentil_nome) {
  dt$config <- factor(dt$config, levels = ordem_configs)
  ggplot(dt, aes(x = config, y = valor, fill = config)) +
    geom_col(width = 0.65) +
    geom_text(aes(label = sprintf("%.0f ms", valor)),
              vjust = -0.4, size = 5, fontface = "bold") +
    scale_fill_manual(values = cores) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(
      title = sprintf("Latencia %s - WebFlux vs MVC com diferentes pools de threads", percentil_nome),
      subtitle = "1500 VUs | endpoint /api/io-http",
      x = NULL, y = "Latencia (ms)"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "none",
      plot.title = element_text(face = "bold", size = 15),
      axis.text.x = element_text(size = 13, face = "bold"),
      panel.grid.major.x = element_blank()
    )
}

gerar_estilo2 <- function(dt, percentil_nome) {
  dt$config <- factor(dt$config, levels = rev(ordem_configs))
  ggplot(dt, aes(x = valor, y = config, fill = config)) +
    geom_col(width = 0.65) +
    geom_text(aes(label = sprintf("%.0f ms", valor)),
              hjust = -0.15, size = 5, fontface = "bold") +
    scale_fill_manual(values = cores) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.18))) +
    labs(
      title = sprintf("Latencia %s - WebFlux vs MVC com diferentes pools de threads", percentil_nome),
      subtitle = "1500 VUs | endpoint /api/io-http",
      x = "Latencia (ms)", y = NULL
    ) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "none",
      plot.title = element_text(face = "bold", size = 15),
      axis.text.y = element_text(size = 13, face = "bold"),
      panel.grid.major.y = element_blank()
    )
}

gerar_estilo3 <- function(dt, percentil_nome) {
  dt$config <- factor(dt$config, levels = ordem_configs)
  ggplot(dt, aes(x = config, y = valor, color = config)) +
    geom_segment(aes(xend = config, y = 0, yend = valor), linewidth = 1.5) +
    geom_point(size = 9) +
    geom_text(aes(label = sprintf("%.0f", valor)),
              color = "white", size = 3.5, fontface = "bold") +
    geom_text(aes(label = "ms"),
              vjust = -2.2, size = 4, fontface = "plain", color = "gray30") +
    scale_color_manual(values = cores) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(
      title = sprintf("Latencia %s - WebFlux vs MVC com diferentes pools de threads", percentil_nome),
      subtitle = "1500 VUs | endpoint /api/io-http",
      x = NULL, y = "Latencia (ms)"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "none",
      plot.title = element_text(face = "bold", size = 15),
      axis.text.x = element_text(size = 13, face = "bold"),
      panel.grid.major.x = element_blank()
    )
}

estilos <- list(
  list(num = 1, fn = gerar_estilo1, nome = "barras_verticais"),
  list(num = 2, fn = gerar_estilo2, nome = "barras_horizontais"),
  list(num = 3, fn = gerar_estilo3, nome = "lollipop")
)

for (p_nome in names(dados)) {
  for (estilo in estilos) {
    arquivo <- file.path(out_dir, sprintf("%s_estilo%d_%s.png", p_nome, estilo$num, estilo$nome))
    largura <- if (estilo$num == 2) 11 else 11
    altura  <- if (estilo$num == 2) 5 else 6
    g <- estilo$fn(dados[[p_nome]], p_nome)
    ggsave(arquivo, g, width = largura, height = altura, dpi = 130)
    cat("Salvou:", basename(arquivo), "\n")
  }
}

tabela <- rbindlist(lapply(names(dados), function(p) {
  d <- copy(dados[[p]])
  d[, percentil := p]
  d
}))
tabela_wide <- dcast(tabela, config ~ percentil, value.var = "valor")
tabela_wide <- tabela_wide[match(ordem_configs, config)]

write.csv(tabela_wide, file.path(out_dir, "tabela_percentis.csv"), row.names = FALSE)
cat("\nTabela salva em: tabela_percentis.csv\n")
cat("\nGraficos em:", out_dir, "\n")
