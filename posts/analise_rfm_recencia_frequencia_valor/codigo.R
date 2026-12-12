# =============================================================================
# Quem São Seus Melhores Clientes? Análise RFM no R com o pacote {rfm}
# Blog "Meu Nome é Job" - Prof. Jobenil Júnior
#
# Inspirado no post "rfm 0.5.1", de Aravind Hebbali (Rsquared Academy Blog):
# https://blog.rsquaredacademy.com/posts/rfm-0-5-1/
# Documentação do pacote: https://rfm.rsquaredacademy.com/
# =============================================================================

library(rfm)
library(dplyr)
library(purrr)
library(ggplot2)

packageVersion("rfm")   # este script foi escrito e testado com a versão 0.5.1

# -----------------------------------------------------------------------------
# 1. Simulação: 2 anos de pedidos da loja virtual "Café do Cerrado"
# -----------------------------------------------------------------------------
set.seed(2026)

data_analise <- as.Date("2026-12-01")   # a "foto" da base é tirada neste dia
inicio       <- as.Date("2024-12-01")   # começo do histórico de pedidos

# Perfis "escondidos" de cliente (o RFM NÃO conhece esta coluna)
# ticket   = valor típico de um pedido (R$)
# intervalo = dias médios entre um pedido e outro
# ini_*    = quando começou a comprar (dias depois do início do histórico)
# fim_*    = há quantos dias parou de comprar (em relação à data de análise)
perfis <- tibble::tribble(
  ~perfil,          ~prop, ~ticket, ~intervalo, ~ini_min, ~ini_max, ~fim_min, ~fim_max,
  "Assinante fiel",  0.10,     190,         30,        0,      200,        0,       20,
  "Regular",         0.24,     120,         60,        0,      400,        0,       90,
  "Novato",          0.12,      95,         25,      640,      725,        0,        0,
  "Presenteador",    0.10,     280,        365,      370,      385,      330,      345,
  "Sumido",          0.14,     170,         40,        0,      200,      240,      420,
  "Ocasional",       0.30,      70,        150,        0,      700,        0,      500
)

n_clientes <- 1000
clientes <- tibble(
  customer_id = sprintf("C%04d", seq_len(n_clientes)),
  perfil      = sample(perfis$perfil, n_clientes, replace = TRUE, prob = perfis$prop)
) |>
  left_join(perfis, by = "perfil")

gera_pedidos <- function(id, ticket, intervalo, ini_min, ini_max, fim_min, fim_max) {
  total <- as.numeric(data_analise - inicio)
  ini   <- runif(1, ini_min, ini_max)
  fim   <- max(ini, total - runif(1, fim_min, fim_max))
  dias  <- ini
  repeat {
    proximo <- tail(dias, 1) + rexp(1, rate = 1 / intervalo)
    if (proximo > fim) break
    dias <- c(dias, proximo)
  }
  tibble(
    customer_id = id,
    order_date  = inicio + floor(dias),
    revenue     = round(rlnorm(length(dias), meanlog = log(ticket), sdlog = 0.35))
  )
}

pedidos <- clientes |>
  select(id = customer_id, ticket, intervalo, ini_min, ini_max, fim_min, fim_max) |>
  pmap_dfr(gera_pedidos)

pedidos
summarise(pedidos,
          clientes = n_distinct(customer_id), pedidos = n(),
          primeiro = min(order_date), ultimo = max(order_date),
          receita = sum(revenue))

# -----------------------------------------------------------------------------
# 2. Tabela RFM
# -----------------------------------------------------------------------------
rfm_resultado <- rfm_table_order(
  data          = pedidos,
  customer_id   = customer_id,
  order_date    = order_date,
  revenue       = revenue,
  analysis_date = data_analise
)

rfm_resultado$rfm
rfm_resultado$threshold

# -----------------------------------------------------------------------------
# 3. Gráficos exploratórios
# -----------------------------------------------------------------------------
rfm_plot_heatmap(rfm_resultado)
rfm_plot_bar_chart(rfm_resultado)
rfm_plot_histogram(rfm_resultado, metric = "recency")
rfm_plot_order_dist(rfm_resultado)

# -----------------------------------------------------------------------------
# 4. Segmentação
# -----------------------------------------------------------------------------
nomes_segmentos <- c("Campeões", "Potenciais Fiéis", "Clientes Fiéis", "Promissores",
                     "Novos Clientes", "Não Podemos Perdê-los", "Em Risco",
                     "Precisam de Atenção", "Quase Dormindo", "Perdidos")
recency_lower   <- c(5, 3, 2, 3, 4, 1, 1, 1, 2, 1)
recency_upper   <- c(5, 5, 4, 4, 5, 2, 2, 3, 3, 1)
frequency_lower <- c(5, 3, 2, 1, 1, 3, 2, 3, 1, 1)
frequency_upper <- c(5, 5, 4, 3, 3, 4, 5, 5, 3, 5)
monetary_lower  <- c(5, 2, 2, 3, 1, 4, 4, 3, 1, 1)
monetary_upper  <- c(5, 5, 4, 5, 5, 5, 5, 5, 4, 5)

segmentos <- rfm_segment(rfm_resultado, nomes_segmentos,
                         recency_lower, recency_upper,
                         frequency_lower, frequency_upper,
                         monetary_lower, monetary_upper)

resumo <- rfm_segment_summary(segmentos) |> arrange(desc(revenue))
resumo

rfm_plot_segment(resumo)
rfm_plot_segment_summary(resumo, metric = "customers", sort = TRUE)
rfm_plot_revenue_dist(resumo, legend_labels = c("Receita", "Clientes"),
                      plot_title = "Receita e clientes por segmento")
rfm_plot_median_recency(segmentos, sort = TRUE, ascending = TRUE)
rfm_plot_segment_scatter(segmentos, x = "monetary", y = "recency")

# A ordem importa: a primeira regra que servir vence
ordem_nova <- c(4, 1:3, 5:10)
segmentos_b <- rfm_segment(rfm_resultado, nomes_segmentos[ordem_nova],
                           recency_lower[ordem_nova],   recency_upper[ordem_nova],
                           frequency_lower[ordem_nova], frequency_upper[ordem_nova],
                           monetary_lower[ordem_nova],  monetary_upper[ordem_nova])
full_join(count(segmentos, segment, name = "ordem_original"),
          count(segmentos_b, segment, name = "promissores_primeiro"),
          by = "segment")

# Conferência: perfis escondidos x segmentos encontrados
segmentos |>
  left_join(select(clientes, customer_id, perfil), by = "customer_id") |>
  count(perfil, segment) |>
  tidyr::pivot_wider(names_from = perfil, values_from = n, values_fill = 0)

# -----------------------------------------------------------------------------
# 5. Onde está o dinheiro?
# -----------------------------------------------------------------------------
resumo |>
  mutate(pct_clientes = customers / sum(customers),
         pct_receita  = revenue / sum(revenue)) |>
  select(segment, customers, pct_clientes, revenue, pct_receita)

# -----------------------------------------------------------------------------
# 6. Campanha de Natal: R$ 5.000 (taxas de resposta HIPOTÉTICAS)
# -----------------------------------------------------------------------------
estrategia_a <- resumo |>
  transmute(segment, clientes = customers, ticket = aov,
            custo = 5 * clientes, taxa_incremental = 0.04)

estrategia_b <- tibble::tribble(
  ~segment,                ~custo_por_cliente, ~taxa_incremental,
  "Campeões",                              10,              0.15,
  "Não Podemos Perdê-los",                 25,              0.20,
  "Em Risco",                              25,              0.20,
  "Precisam de Atenção",                   15,              0.12,
  "Potenciais Fiéis",                       5,              0.08,
  "Novos Clientes",                         3,              0.06
) |>
  left_join(select(resumo, segment, clientes = customers, ticket = aov), by = "segment") |>
  mutate(custo = custo_por_cliente * clientes)

compara <- bind_rows(
  "A: cupom de R$ 5 para todos" = estrategia_a,
  "B: orçamento por segmento"  = estrategia_b,
  .id = "estrategia"
) |>
  mutate(receita_extra = clientes * taxa_incremental * ticket) |>
  group_by(estrategia) |>
  summarise(clientes_contatados = sum(clientes),
            investimento = sum(custo),
            receita_extra = sum(receita_extra),
            roi = (receita_extra - investimento) / investimento)
compara

# -----------------------------------------------------------------------------
# 7. Novidade da 0.5.1: número de faixas diferente para cada letra
# -----------------------------------------------------------------------------
rfm_3faixas <- rfm_table_order(pedidos, customer_id, order_date, revenue,
                               data_analise, recency_bins = 3)
rfm_3faixas$threshold
count(rfm_3faixas$rfm, recency_score)

# -----------------------------------------------------------------------------
# 8. Para praticar: dados que acompanham o pacote
# -----------------------------------------------------------------------------
# rfm_table_order(rfm_data_orders, customer_id, order_date, revenue,
#                 as.Date("2006-12-31"))
# rfm_create_report(rfm_resultado, segmentos,
#                   folder_name = "relatorio-rfm", file_name = "relatorio-rfm")
