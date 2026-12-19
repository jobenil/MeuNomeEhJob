# =============================================================================
# Quanto Vou Vender no Natal? Previsão de Vendas com ARIMA no R
# Blog "Meu Nome é Job" — Prof. Jobenil Júnior
# Script completo do post (dados simulados da loja fictícia Café do Cerrado)
# =============================================================================

library(forecast)
library(ggplot2)

packageVersion("forecast")

# -----------------------------------------------------------------------------
# 1. Simulando o faturamento mensal (R$ mil), jan/2021 a nov/2026
# -----------------------------------------------------------------------------
set.seed(2026)

n_meses <- 71
t <- 1:n_meses

# Tendência: crescimento de ~1% ao mês a partir de R$ 80 mil
tendencia <- 80 * exp(0.01 * t)

# Sazonalidade multiplicativa (jan a dez)
fator_mes <- c(jan = 0.85, fev = 0.85, mar = 0.95, abr = 0.97,
               mai = 1.10, jun = 0.98, jul = 0.97, ago = 0.98,
               set = 1.00, out = 1.03, nov = 1.20, dez = 1.35)
sazonal <- rep(fator_mes, length.out = n_meses)

# Ruído com memória: um AR(1) em escala log
ruido <- exp(arima.sim(model = list(ar = 0.5), n = n_meses, sd = 0.04))

vendas <- ts(round(tendencia * sazonal * ruido, 1),
             start = c(2021, 1), frequency = 12)
vendas

# -----------------------------------------------------------------------------
# 2. Olhando antes de modelar
# -----------------------------------------------------------------------------
autoplot(vendas) + theme_minimal(base_size = 14)
meses_br <- c("jan","fev","mar","abr","mai","jun","jul","ago","set","out","nov","dez")
ggseasonplot(vendas, year.labels = TRUE) +
  scale_x_continuous(breaks = (0:11) / 12, labels = meses_br) + theme_minimal(base_size = 14)
ggsubseriesplot(vendas) +
  scale_x_continuous(breaks = 1:12 + 0.5, labels = meses_br) + theme_minimal(base_size = 14)
autoplot(mstl(vendas, lambda = 0)) + theme_minimal(base_size = 14)

# -----------------------------------------------------------------------------
# 3. Estacionariedade e diferenciação
# -----------------------------------------------------------------------------
nsdiffs(log(vendas))
ndiffs(diff(log(vendas), lag = 12))
ggtsdisplay(diff(log(vendas), lag = 12))

# -----------------------------------------------------------------------------
# 4. Treino e teste + benchmarks ingênuos
# -----------------------------------------------------------------------------
treino <- window(vendas, end = c(2025, 11))
teste  <- window(vendas, start = c(2025, 12))
h <- length(teste)

prev_media   <- meanf(treino, h = h)
prev_ingenuo <- naive(treino, h = h)
prev_sazonal <- snaive(treino, h = h)

# -----------------------------------------------------------------------------
# 5. ARIMA automático
# -----------------------------------------------------------------------------
modelo_treino <- auto.arima(treino, lambda = 0)
summary(modelo_treino)
checkresiduals(modelo_treino)

prev_arima <- forecast(modelo_treino, h = h)

# -----------------------------------------------------------------------------
# 6. Acurácia no período de teste
# -----------------------------------------------------------------------------
metricas <- rbind(
  "Média"            = accuracy(prev_media,   teste)["Test set", c("RMSE", "MAPE", "MASE")],
  "Ingênuo"          = accuracy(prev_ingenuo, teste)["Test set", c("RMSE", "MAPE", "MASE")],
  "Ingênuo sazonal"  = accuracy(prev_sazonal, teste)["Test set", c("RMSE", "MAPE", "MASE")],
  "ARIMA"            = accuracy(prev_arima,   teste)["Test set", c("RMSE", "MAPE", "MASE")]
)
round(metricas, 2)

autoplot(window(vendas, start = c(2024, 1))) +
  autolayer(prev_sazonal, series = "Ingênuo sazonal", PI = FALSE) +
  autolayer(prev_arima,   series = "ARIMA",           PI = FALSE) +
  theme_minimal(base_size = 14)

# -----------------------------------------------------------------------------
# 7. Previsão final: dez/2026 a nov/2027
# -----------------------------------------------------------------------------
modelo_final <- auto.arima(vendas, lambda = 0)
modelo_final
checkresiduals(modelo_final)

previsao <- forecast(modelo_final, h = 12, level = c(80, 95))
previsao
autoplot(previsao) + theme_minimal(base_size = 14)

# -----------------------------------------------------------------------------
# 8. Bônus em Python: o trecho {python} do index.qmd roda via reticulate.
#    reticulate::py_require(c("pandas", "statsmodels")) cria o ambiente sozinho.
# -----------------------------------------------------------------------------
