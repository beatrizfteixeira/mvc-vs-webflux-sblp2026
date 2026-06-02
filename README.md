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

## Scripts principais

- `scripts-analise-r/analise_final_5reps.R` — análise estatística da Fase A
  (P50, P95, RPS, CPU, IC 95% pela distribuição *t* de Student).
- `scripts-analise-r/analise_fase_b_completa.R` — análise estatística da
  Fase B.
- `scripts-analise-r/analise_shapiro_t_wilcoxon.R` — teste de
  Shapiro-Wilk seguido de *t* de Welch ou Wilcoxon (Mann-Whitney) para
  comparação MVC vs WebFlux.
- `scripts-analise-r/grafico_p95_fases_linha.R` — geração da figura
  `fig_p95_fases_linha.pdf` apresentada no artigo.

## Reprodução

1. **Banco de dados**: subir o PostgreSQL via
   `scripts-coleta/docker-compose.yml` e aplicar `setup-database.sql`.
2. **Aplicações**: compilar e empacotar com `mvn package` em
   `aplicacoes/app-mvc-io-db` e `aplicacoes/app-webflux-io-db`. As
   aplicações expõem o *endpoint* `GET /api/io`, que executa uma consulta
   `pg_sleep(0.1)` no PostgreSQL.
3. **Carga**: executar `scripts-carga/scriptk6.js` com k6, ajustando o
   `BASE_URL` para a instância da aplicação. O script realiza 60 s de
   *warmup* com 70 VUs seguido de 40 s de regime estacionário com 1500
   VUs.
4. **Coleta**: `scripts-coleta/coleta-metricas.sh` é executado em
   paralelo, conectando via SSH à máquina da aplicação para registrar
   métricas do processo Java a cada segundo.
5. **Análise**: rodar os scripts R em `scripts-analise-r/` para
   reproduzir as tabelas e gráficos do artigo.

## Versões utilizadas

- OpenJDK 21 (LTS)
- Spring Boot 3.x
- PostgreSQL 15 em Docker (`max_connections=1500`)
- k6 (gerador de carga em instância dedicada)
- R 4.3 com pacote `ggplot2` para os gráficos
- Amazon EC2: `c7i.xlarge` (4 vCPUs / 8 GB, Fase A),
  `c7i.2xlarge` (8 vCPUs / 16 GB, Fase B e banco),
  `c7i.large` (gerador de carga k6)
