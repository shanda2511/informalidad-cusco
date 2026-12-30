# ==========================================================================
# Ciclo del IPC (2018-2024) y comparación con las proyecciones BCRP / MEF
# Requiere scripts 01 y 02 (objetos `ipc`, `modelos`, `entreno`, `prueba`).
# ==========================================================================

# 1. Serie larga: 2018-2021 (base 2009 = 100) empalmada a base dic-2021 = 100
# Fuente: INEI, Cusco, Compendio Estadístico, cuadro 22.1
ant <- read.csv("datos_raw/ipc_cusco_2018_2021.csv")
ant_2021 <- ant$ipc_base2009 / tail(ant$ipc_base2009, 1) * 100
serie_larga <- ts(c(ant_2021, ipc$ipc), start = c(2018, 1), frequency = 12)

# 2. Filtro de Hodrick-Prescott (lambda = 14400 para datos mensuales)
filtro_hp <- function(y, lambda = 14400) {
  n <- length(y)
  D <- diff(diag(n), differences = 2)
  as.numeric(solve(diag(n) + lambda * crossprod(D), as.numeric(y)))
}

# 3. Serie = tendencia + estacionalidad + ciclo + irregular
estacional <- as.numeric(stl(serie_larga, s.window = "periodic", robust = TRUE)$time.series[, "seasonal"])
sin_estac  <- as.numeric(serie_larga) - estacional
tendencia  <- filtro_hp(sin_estac)
resto      <- sin_estac - tendencia
ciclo      <- as.numeric(stats::filter(resto, rep(1 / 7, 7)))
ciclo[is.na(ciclo)] <- resto[is.na(ciclo)]
componentes <- ts(cbind(Serie = as.numeric(serie_larga), Tendencia = tendencia,
                        Estacional = estacional, Ciclo = ciclo, Irregular = resto - ciclo),
                  start = c(2018, 1), frequency = 12)

# 4. Proyecciones oficiales (inflación dic-dic, Perú / Lima Metropolitana)
# MEF: Marco Macroeconómico Multianual, Cuadro 1 (usa la encuesta de
# expectativas del BCRP): 2024-2027 (ago. 2023) y 2025-2028 (ago. 2024)
MEF_2024 <- 3.0
MEF_2025 <- 2.5

ipc_dic23 <- as.numeric(tail(entreno, 1))
ipc_dic24 <- tail(prueba, 1)
ipc_proy  <- c(ipc_dic23 * (1 + c(BCRP_2024, MEF_2024) / 100),
               sapply(modelos, function(f) f(entreno, 12)[12]))
comparacion <- data.frame(
  Fuente = c("BCRP", "MEF", names(modelos)),
  Inflacion_2024 = (ipc_proy / ipc_dic23 - 1) * 100,
  Error_IPC = abs(ipc_proy - ipc_dic24),
  Error_pct = abs(ipc_proy / ipc_dic24 - 1) * 100,
  row.names = NULL)
comparacion <- comparacion[order(comparacion$Error_pct), ]

write.csv(comparacion, "datos_clean/comparacion_bcrp_mef.csv", row.names = FALSE)
