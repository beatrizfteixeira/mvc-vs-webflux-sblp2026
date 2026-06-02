# Repositório de artefatos usados na avaliação de modelos de concorrência em Spring MVC e Spring Webflux

Esta pasta reúne os artefatos utilizados na pesquisa apresentada no
artigo *"Spring MVC vs. WebFlux: Uma Avaliação Controlada com Variação
de Pool de Threads e Capacidade Computacional"*. Estão incluídos os
códigos-fonte das aplicações, os scripts de execução e coleta, os
dados brutos das execuções e os scripts de análise estatística.

## Estrutura

```
artefatos-replicacao/
├── aplicacoes/             Código-fonte das aplicações Java/Spring Boot
│   ├── app-mvc-io-db/      Aplicação Spring MVC + Spring Data JPA/JDBC
│   └── app-webflux-io-db/  Aplicação Spring WebFlux + Spring Data R2DBC
├── scripts-carga/          Geração de carga via k6
│   ├── scriptk6.js                 Cenário k6 (warmup + steady de 1500 VUs)
│   └── run-experimento-completo.sh Orquestração das execuções
├── scripts-coleta/         Coleta de métricas do processo Java e ambiente
│   ├── coleta-metricas.sh          Coleta via SSH (CPU, memória, threads, heap, GC)
│   ├── collect_sys_metrics.sh      Coleta de métricas do sistema
│   ├── filter-csv.sh               Filtragem das janelas de regime estacionário
│   ├── docker-compose.yml          Subida do PostgreSQL 15
│   └── setup-database.sql          Inicialização do banco
├── scripts-analise-r/      Análise estatística e geração de gráficos (R 4.3)
└── dados/                  CSVs por cenário (3 reps válidas + reps descartadas)
    ├── fase-a/             4 vCPUs (c7i.xlarge)
    │   ├── mvc-250t/       Cenário MVC com server.tomcat.threads.max=250
    │   ├── mvc-500t/
    │   ├── mvc-750t/
    │   ├── mvc-1000t/      Concatena run-1 e run-2 (5 reps no total)
    │   ├── mvc-1250t/      Concatena run-1 e run-2
    │   ├── mvc-1500t/      Concatena run-1 e run-2
    │   └── webflux/        Concatena run-1 e run-2
    └── fase-b/             8 vCPUs (c7i.2xlarge)
        ├── mvc-250t/ ... mvc-1500t/
        └── webflux/
```

## Formato dos arquivos de dados

Cada subpasta de cenário contém pares de CSVs por repetição:

- `io_1500_<framework>_<n>.csv`: durações individuais das requisições
  HTTP (ms) coletadas pelo k6 durante a janela de regime estacionário.
- `metricas_1500_<framework>_<n>.csv`: métricas do processo Java
  coletadas a cada segundo:
  `timestamp,cpu_pct,mem_rss_kb,mem_vsz_kb,threads_total,ygc,ygc_time_s,fgc,fgc_time_s,heap_used_kb,heap_capacity_kb,metaspace_used_kb`.

O sufixo `_<n>` indica o número da repetição. Foram executadas 5
repetições por cenário; conforme protocolo descrito no artigo, as duas
primeiras são descartadas como aquecimento e as três últimas
são as *reps válidas* usadas na análise.

## Cenários mencionados no artigo

| Cenário     | Fase A (4 vCPUs)          | Fase B (8 vCPUs)          |
|-------------|---------------------------|---------------------------|
| MVC 250t    | `dados/fase-a/mvc-250t`   | `dados/fase-b/mvc-250t`   |
| MVC 500t    | `dados/fase-a/mvc-500t`   | `dados/fase-b/mvc-500t`   |
| MVC 750t    | `dados/fase-a/mvc-750t`   | `dados/fase-b/mvc-750t`   |
| MVC 1000t   | `dados/fase-a/mvc-1000t`  | `dados/fase-b/mvc-1000t`  |
| MVC 1250t   | `dados/fase-a/mvc-1250t`  | `dados/fase-b/mvc-1250t`  |
| MVC 1500t   | `dados/fase-a/mvc-1500t`  | `dados/fase-b/mvc-1500t`  |
| WebFlux     | `dados/fase-a/webflux`    | `dados/fase-b/webflux`    |

## Scripts de análise

Os cinco scripts em `scripts-analise-r/` correspondem diretamente aos
resultados apresentados no artigo:

- `analise_final_5reps.R` — médias, IC 95%, RPS e uso de CPU dos cenários
  da **Fase A** (linhas da Tabela 1 referentes a 4 vCPUs).
- `analise_fase_b_completa.R` — médias, IC 95%, RPS e uso de CPU dos
  cenários da **Fase B** (linhas da Tabela 1 referentes a 8 vCPUs).
- `welch_fase_a_completa.R` — Shapiro-Wilk seguido de *t* de Welch ou
  Wilcoxon (Mann-Whitney), com Cohen's *d* / *r* rank-biserial, na
  comparação MVC vs WebFlux da **Fase A** (linhas da Tabela 2).
- `welch_fase_b_completa.R` — mesmo procedimento aplicado à **Fase B**
  (linhas da Tabela 2).
- `grafico_p95_fases_linha.R` — gera a figura `fig_p95_fases_linha.pdf`
  do artigo (latência P95 do MVC vs WebFlux em função do *pool* nas
  duas fases).

## Versões

- OpenJDK 21 (LTS)
- Spring Boot 3.x
- PostgreSQL 15 em Docker (`max_connections=1500`)
- k6 (gerador de carga em instância dedicada)
- R 4.3 com pacote `ggplot2` para os gráficos
- Amazon EC2: `c7i.xlarge` (4 vCPUs / 8 GB, Fase A),
  `c7i.2xlarge` (8 vCPUs / 16 GB, Fase B e banco),
  `c7i.large` (gerador de carga k6)
