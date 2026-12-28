# ==========================================================================
# ENTREGA FINAL: series de tiempo y pronósticos del IPC de Cusco
# Requiere haber ejecutado antes scripts/01_indicadores_figuras.R (crea `ipc`).
# ==========================================================================
serie <- ts(ipc$ipc, start = c(2022, 1), frequency = 12)

# 1. Descomposición (tendencia, estacionalidad y residuo)
desc_stl <- stl(serie, s.window = "periodic", robust = TRUE)

# 2. Modelos de pronóstico: reciben una serie y un horizonte h
tabla_t <- function(y) data.frame(y = as.numeric(y), t = seq_along(y),
                                  mes = factor(cycle(y), levels = 1:12))
futuro <- function(y, h) data.frame(t = length(y) + 1:h,
                                    mes = factor((cycle(y)[length(y)] + 0:(h - 1)) %% 12 + 1, levels = 1:12))
modelos <- list(
  "Naïve" = function(y, h) rep(as.numeric(tail(y, 1)), h),
  "Naïve estacional" = function(y, h) rep(as.numeric(tail(y, 12)), length.out = h),
  "Holt-Winters aditivo" = function(y, h) as.numeric(predict(HoltWinters(y, seasonal = "additive"), n.ahead = h)),
  "Tendencia lineal" = function(y, h) as.numeric(predict(lm(y ~ t, tabla_t(y)), futuro(y, h))),
  "Tendencia + dummies mensuales" = function(y, h) as.numeric(predict(lm(y ~ t + mes, tabla_t(y)), futuro(y, h)))
)

# 3. Backtesting: se entrena con 2022-2023 y se prueba con 2024
entreno <- window(serie, end = c(2023, 12))
prueba  <- as.numeric(window(serie, start = c(2024, 1)))
pred_bt <- sapply(modelos, function(f) f(entreno, 12))
errores <- data.frame(
  Modelo = names(modelos),
  RMSE = apply(pred_bt, 2, function(p) sqrt(mean((prueba - p)^2))),
  MAPE = apply(pred_bt, 2, function(p) mean(abs((prueba - p) / prueba)) * 100),
  Inflacion_dic2024 = (pred_bt[12, ] / as.numeric(tail(entreno, 1)) - 1) * 100,
  row.names = NULL)
errores <- errores[order(errores$RMSE), ]
mejor <- errores$Modelo[1]

# 4. Pronóstico 2025 con los 36 meses
pred_2025 <- sapply(modelos, function(f) f(serie, 12))
infl_2025 <- (pred_2025[12, ] / as.numeric(tail(serie, 1)) - 1) * 100

# Proyecciones del BCRP (inflación de Lima Metropolitana, diciembre a diciembre)
BCRP_2024 <- 2.3   # Reporte de Inflación, diciembre 2023
BCRP_2025 <- 2.0   # Reporte de Inflación, diciembre 2024

write.csv(errores, "datos_clean/errores_backtesting.csv", row.names = FALSE)
write.csv(data.frame(mes = 1:12, round(pred_2025, 2), check.names = FALSE),
          "datos_clean/pronostico_ipc_2025.csv", row.names = FALSE)
