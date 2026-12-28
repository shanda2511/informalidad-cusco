# ==========================================================================
# ENTREGA 2 – LAS 8 FIGURAS DEL INFORME (Cusco): CÓDIGO COMPLETO
#   Figura 1. Inflación en Cusco: variación interanual y mensual del IPC, 2022–2024
#   Figura 2. Ingreso laboral promedio nominal y real por mes, Cusco 2023
#   Figura 3. Participación sectorial del empleo, Cusco 2023
#   Figura 4. Ingreso laboral promedio mensual por sexo y condición de formalidad
#   Figura 5. Tasa de empleo informal: Cusco frente al Perú
#   Figura 6. Curva de Lorenz del ingreso laboral (Gini)
#   Figura 7. Distribución del ingreso laboral por sexo y nivel educativo (cajas)
#   Figura 8. Ingreso laboral según años de educación, por sexo
#
# Colores pastel notables (tono medio con contorno más oscuro). Cada figura lleva
# una NOTA debajo, se MUESTRA al ejecutar y se GUARDA en la carpeta "salida_graficos".
#
# EL CÓDIGO YA TRAE LOS DATOS (sección 3), tomados del informe de la Entrega 2:
#   * Exactos (cuadros del informe): IPC, sectores, ingreso por sexo y formalidad,
#     informalidad, medianas por nivel educativo, Gini y participaciones.
#   * Aproximados (medidos sobre los gráficos del informe): ingreso mensual de la
#     Figura 2, curva de Lorenz (Fig. 6), cuartiles y bigotes (Fig. 7) y puntos y rectas
#     (Fig. 8). En esas figuras la fuente lo indica y no se dibujan los valores atípicos.
#
# Se ejecuta desde la carpeta raíz del proyecto. Todas las rutas son relativas.
#   datos_raw/IPC_CUSCO.sav                    IPC 2022-2024
#   datos_raw/08_Cusco_EPEN_Anual_2023.csv     microdatos EPEN (INEI), por persona
# Sin el CSV de la EPEN se usan los valores del informe de la Entrega 2.
# ==========================================================================

# install.packages(c("tidyverse", "haven", "scales"))   # solo la primera vez
library(tidyverse)
library(haven)
library(scales)

DIR_DATOS <- "datos_raw"
CARPETA_SALIDA <- file.path("reportes", "figuras")
dir.create(CARPETA_SALIDA, showWarnings = FALSE, recursive = TRUE)
dir.create("datos_clean", showWarnings = FALSE)
if (!dir.exists(DIR_DATOS)) stop("Ejecute el script desde la carpeta raíz del proyecto.")

# ==========================================================================
# 1. PALETA PASTEL NOTABLE
# ==========================================================================
AZUL     <- "#5AA0E6"; AZUL_OSC  <- "#2F6DB5"     # hombres
CORAL    <- "#F58A6E"; CORAL_OSC <- "#CC5538"     # mujeres
MENTA    <- "#5CCB9B"; MENTA_OSC <- "#2E9B6C"
LILA     <- "#A18CE0"; LILA_OSC  <- "#6C54BD"     # Perú / referencias
VERDE_SECT <- "#458B74"                           # barras de la Figura 3
GRIS_OSC <- "#6B6C7A"; TEXTO <- "#33333F"

# ==========================================================================
# 2. TEMA Y FUNCIONES
# ==========================================================================
tema <- theme_minimal(base_size = 12) +
  theme(text = element_text(colour = TEXTO),
        plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(colour = GRIS_OSC, margin = margin(b = 8)),
        plot.caption = element_text(colour = "#45454F", hjust = 0, size = 9.5,
                                    lineheight = 1.15, margin = margin(t = 12)),
        plot.caption.position = "plot", plot.title.position = "plot",
        plot.margin = margin(12, 16, 10, 12),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#E4E4EC", linewidth = .4),
        axis.text = element_text(colour = "#4F4F5E"),
        legend.position = "top", legend.title = element_blank())

num  <- function(x, d = 1) format(round(x + sign(x) * 1e-9, d), nsmall = d, decimal.mark = ",", big.mark = " ", trim = TRUE)
nota <- function(txt, fte, ancho = 108) paste0("Nota: ", str_wrap(txt, ancho, exdent = 6), "\n", str_wrap(fte, ancho, exdent = 8))

mostrar_y_guardar <- function(p, archivo, ancho = 8.2, alto = 5.4) {
  ggsave(file.path(CARPETA_SALIDA, archivo), p, width = ancho, height = alto,
         dpi = 220, bg = "white")                             # se guarda
  message("✔ Guardado: ", file.path(CARPETA_SALIDA, archivo))
  invisible(p)
}

# ==========================================================================
# 3. DATOS INCLUIDOS EN EL CÓDIGO (informe de la Entrega 2)
# ==========================================================================
# 3.1 IPC de Cusco, dic. 2021 = 100 (36 meses, ene. 2022 – dic. 2024)  [exacto]
ipc_emb <- tibble(
  anio = rep(2022:2024, each = 12), mes_num = rep(1:12, 3),
  ipc = c(100.41, 100.58, 102.28, 103.92, 104.55, 105.24, 106.52, 106.85, 107.34, 108.07, 108.70, 109.89,
          111.26, 112.48, 111.54, 111.74, 111.59, 111.46, 111.90, 112.77, 113.14, 113.16, 113.08, 112.95,
          112.77, 112.76, 113.25, 113.42, 113.33, 113.73, 113.97, 114.27, 114.62, 114.51, 114.69, 114.80),
  var_mensual = c(0.41, 0.18, 1.69, 1.60, 0.61, 0.66, 1.22, 0.30, 0.46, 0.68, 0.59, 1.09,
                  1.25, 1.09, -0.83, 0.18, -0.13, -0.12, 0.40, 0.77, 0.33, 0.02, -0.07, -0.12,
                  -0.16, -0.01, 0.43, 0.15, -0.08, 0.36, 0.21, 0.26, 0.31, -0.09, 0.15, 0.09),
  var_anual = c(6.99, 6.86, 8.69, 10.09, 10.57, 10.87, 11.27, 10.25, 9.47, 9.19, 9.26, 9.89,
                10.81, 11.82, 9.05, 7.53, 6.73, 5.91, 5.05, 5.54, 5.41, 4.72, 4.03, 2.79,
                1.36, 0.25, 1.54, 1.50, 1.55, 2.04, 1.85, 1.33, 1.30, 1.19, 1.42, 1.64))

# 3.2 Figura 2: ingreso laboral nominal promedio por mes, 2023 (S/)  [aproximado, medido en la figura]
nominal_emb <- c(1205, 1348, 1338, 1390, 1308, 1465, 1250, 1493, 1675, 1508, 1392, 1600)

# 3.3 Figura 3 (cuadro 2.3): participación sectorial  [exacto]
sect_emb <- tribble(
  ~sector,                            ~participacion, ~ocupados,
  "Agropecuario y pesca",                       39.5,   303096,
  "Comercio",                                   14.8,   113387,
  "Adm. pública, educación y salud",            13.1,   100045,
  "Otros servicios",                             7.4,    56976,
  "Alojamiento y restaurantes",                  7.3,    55854,
  "Transporte y comunicaciones",                 5.9,    45585,
  "Manufactura",                                 5.7,    43584,
  "Construcción",                                5.6,    42622,
  "Minería",                                     0.7,     5286)
TOTAL_OCUP_EMB <- 766433

# 3.4 Figura 4 (cuadro 3.1): ingreso promedio por sexo y formalidad (S/)  [exacto]
barras_emb <- tribble(~sexo, ~formal, ~ing,
                      "Hombres", "Formal", 2936, "Mujeres", "Formal", 2465,
                      "Hombres", "Informal", 1111, "Mujeres", "Informal", 828,
                      "Hombres", "Total", 1559, "Mujeres", "Total", 1223)

# 3.5 Figura 5 (cuadro 3.2): tasa de empleo informal (%)  [exacto]
inf_emb <- tribble(~grupo, ~tasa, ~tipo,
                   "Perú (nacional)", 71.1, "Perú",
                   "Cusco – total", 80.2, "Cusco total",
                   "Cusco – hombres", 78.7, "Cusco por grupo", "Cusco – mujeres", 81.9, "Cusco por grupo",
                   "Cusco – urbano", 71.9, "Cusco por grupo", "Cusco – rural", 93.7, "Cusco por grupo",
                   "Cusco – primaria o menos", 97.8, "Cusco por grupo", "Cusco – secundaria", 87.1, "Cusco por grupo",
                   "Cusco – superior no univ.", 66.7, "Cusco por grupo", "Cusco – superior univ.", 47.4, "Cusco por grupo")
INF_PERU <- 71.1

# 3.6 Figura 6 (sección 4): Gini y participaciones  [exacto]; forma de la curva [aproximada, medida en la figura]
GINI_INFORME <- 0.470
SH50_INFORME <- 17.8;  SH10_INFORME <- 32.3;  SH20_INFORME <- 50.1
lorenz_emb <- tibble(
  cw = c(seq(0, .92, by = .04), .951, .964, .977, .987, .995, 1),
  cy = c(0, .004, .006, .013, .021, .032, .044, .058, .073, .091, .112, .136, .164, .193, .226,
         .263, .301, .344, .390, .442, .499, .562, .636, .722, .80, .84, .88, .92, .96, 1))

# 3.7 Figura 7 (sección 5.1): medianas [exactas]; Q1, Q3 y bigotes [aproximados, medidos en la figura]
cajas_emb <- tribble(
  ~nivel,                      ~sexo,     ~lo,  ~q1,   ~mediana, ~q3,   ~hi,
  "Primaria o menos",          "Hombres",  87,   393,     586,   1012,   3853,
  "Primaria o menos",          "Mujeres",  30,   250,     495,    921,   5761,
  "Secundaria",                "Hombres",  85,   547,    1200,   1786,   7129,
  "Secundaria",                "Mujeres",  51,   357,     711,   1282,   6962,
  "Superior no universitaria", "Hombres", 299,  1061,    1600,   2429,   7654,
  "Superior no universitaria", "Mujeres",  83,   560,    1214,   2010,   9470,
  "Superior universitaria",    "Hombres", 195,  1112,    2153,   3547,  14161,
  "Superior universitaria",    "Mujeres", 215,  1112,    2000,   3227,  12580)

# 3.8 Figura 8: media geométrica del ingreso por año de estudio y tamaño relativo [aproximados];
#     rectas log-lineales ln(ingreso) = a + b·educ [aproximadas, medidas en la figura]
puntos_emb <- tribble(
  ~sexo, ~educ, ~gm, ~area,
  "Hombres", 0, 467, 10, "Hombres", 1, 564, 8, "Hombres", 2, 496, 22, "Hombres", 3, 580, 26, "Hombres", 4, 577, 6,
  "Hombres", 5, 780, 6, "Hombres", 6, 647, 82, "Hombres", 7, 1090, 11, "Hombres", 8, 716, 36, "Hombres", 9, 723, 38,
  "Hombres", 10, 568, 7, "Hombres", 11, 1150, 271, "Hombres", 12, 1304, 81, "Hombres", 13, 1068, 52, "Hombres", 14, 1391, 196,
  "Hombres", 15, 927, 18, "Hombres", 16, 1995, 203, "Hombres", 17, 2090, 12, "Hombres", 18, 3810, 85,
  "Mujeres", 0, 301, 61, "Mujeres", 1, 291, 19, "Mujeres", 2, 407, 28, "Mujeres", 3, 397, 21, "Mujeres", 4, 783, 12,
  "Mujeres", 5, 582, 5, "Mujeres", 6, 713, 57, "Mujeres", 7, 784, 15, "Mujeres", 8, 654, 22, "Mujeres", 9, 659, 34,
  "Mujeres", 10, 541, 16, "Mujeres", 11, 620, 273, "Mujeres", 12, 698, 52, "Mujeres", 13, 731, 44, "Mujeres", 14, 1080, 108,
  "Mujeres", 15, 641, 11, "Mujeres", 16, 1716, 190, "Mujeres", 17, 2218, 19, "Mujeres", 18, 3093, 72)
N_OBS_SEXO <- c(Hombres = 2751, Mujeres = 2602)                       # cuadro 3.1
recta_emb <- tibble(sexo = c("Hombres", "Mujeres"), a = c(5.9486, 5.6678), b = c(0.0967, 0.0960))

# ==========================================================================
# 4. IPC: se usa el archivo si está; si no, los datos incluidos arriba
# ==========================================================================
meses_abr <- c("ene","feb","mar","abr","may","jun","jul","ago","set","oct","nov","dic")
f_dta <- list.files(DIR_DATOS, pattern = "^Cusco2022-2024DATA_INEI.*\\.dta$", full.names = TRUE)
f_sav <- list.files(DIR_DATOS, pattern = "^IPC.?CUSCO.*\\.sav$", ignore.case = TRUE, full.names = TRUE)
if (length(f_dta) > 0) {
  ipc <- read_dta(f_dta[1]) %>% arrange(anio, mes_num) %>% transmute(anio, mes_num, ipc = ipc_general, var_mensual, var_anual)
} else if (length(f_sav) > 0) {
  ipc <- read_sav(f_sav[1]) %>% rename(anio_sav = 1) %>%
    transmute(anio = as.numeric(anio_sav), mes_num = match(tolower(substr(Mes, 1, 3)), meses_abr), ipc = as.numeric(IPC)) %>%
    arrange(anio, mes_num) %>%
    mutate(var_mensual = (ipc / lag(ipc, default = 100) - 1) * 100, var_calc = (ipc / lag(ipc, 12) - 1) * 100) %>%
    left_join(read_csv(file.path(DIR_DATOS, "ipc_interanual_2022.csv"), show_col_types = FALSE), by = c("anio", "mes_num")) %>%
    mutate(var_anual = coalesce(var_calc, var_anual)) %>% select(-var_calc)
} else {
  message("IPC: usando los datos incluidos en el código.")
  ipc <- ipc_emb
}
ipc <- ipc %>% mutate(t = row_number())
write_csv(ipc, "datos_clean/ipc_cusco_2022_2024.csv")
ipc2023 <- ipc %>% filter(anio == 2023) %>% select(MES = mes_num, ipc)

# ==========================================================================
# 5. EPEN POR PERSONA (opcional): si el CSV está, todo se calcula exacto
# ==========================================================================
f_csv <- list.files(DIR_DATOS, pattern = "^08_Cusco_EPEN_Anual_2023.*\\.csv$", full.names = TRUE)
usa_csv <- length(f_csv) > 0
niveles <- c("Primaria o menos", "Secundaria", "Superior no universitaria", "Superior universitaria")

if (usa_csv) {
  epen <- read_csv(f_csv[1], col_types = cols(.default = col_character())) %>%
    mutate(across(everything(), ~ na_if(str_trim(.x), ""))) %>%
    mutate(across(c(MES, AREA, OCUP300, C207, Informal_P, C366, C366_1, C366_2, C309_COD, ingtrabw, FAC300_ANUAL), as.numeric)) %>%
    mutate(across(any_of("whoraT"), as.numeric))
  stopifnot(!anyDuplicated(na.omit(epen[intersect(c("LLAVE_PANEL", "MES"), names(epen))])) || !"LLAVE_PANEL" %in% names(epen))
  ocup <- epen %>% filter(OCUP300 == 1, !is.na(FAC300_ANUAL)) %>%
    mutate(ing = ingtrabw, div = floor(C309_COD / 100),
           mujer = as.integer(C207 == 2), informal = as.integer(Informal_P == 1),
           sexo = factor(mujer, 0:1, c("Hombres", "Mujeres")), formal = factor(informal, 0:1, c("Formal", "Informal")),
           grado = coalesce(C366_1, C366_2),
           educ = case_when(C366 %in% c(1, 2) ~ 0, C366 %in% c(3, 7) ~ grado, C366 == 4 ~ 6, C366 == 5 ~ 6 + C366_1,
                            C366 == 6 ~ 11, C366 %in% 8:11 ~ 11 + C366_1, C366 == 12 ~ 16 + C366_1),
           nivel = factor(case_when(C366 %in% c(1, 2, 3, 4, 7) ~ 1, C366 %in% c(5, 6) ~ 2, C366 %in% c(8, 9) ~ 3,
                                    C366 %in% 10:12 ~ 4), 1:4, niveles),
           sector = case_when(
             div <= 3 ~ "Agropecuario y pesca", div <= 9 ~ "Minería", div <= 33 ~ "Manufactura",
             div %in% 41:43 ~ "Construcción", div %in% 45:47 ~ "Comercio",
             div %in% c(49:53, 58:63) ~ "Transporte y comunicaciones", div %in% 55:56 ~ "Alojamiento y restaurantes",
             div %in% 84:88 ~ "Adm. pública, educación y salud", TRUE ~ "Otros servicios")) %>%
    left_join(ipc2023, by = "MES") %>% mutate(ing_real = ing / ipc * 100)
  ing_df <- ocup %>% filter(ing > 0) %>% mutate(lning = log(ing))
  pw <- function(x, w) weighted.mean(x, w, na.rm = TRUE)
  
  # Figura 2
  ing_mes <- ing_df %>% group_by(MES) %>% summarise(Nominal = pw(ing, FAC300_ANUAL), Real = pw(ing_real, FAC300_ANUAL), .groups = "drop")
  # Figura 3
  sect <- ocup %>% group_by(sector) %>% summarise(ocupados = sum(FAC300_ANUAL), .groups = "drop") %>%
    mutate(participacion = ocupados / sum(ocupados) * 100)
  total_ocup <- sum(sect$ocupados)
  # Figura 4
  barras <- bind_rows(
    ing_df %>% group_by(sexo, formal) %>% summarise(ing = pw(ing, FAC300_ANUAL), .groups = "drop") %>% mutate(formal = as.character(formal)),
    ing_df %>% group_by(sexo) %>% summarise(ing = pw(ing, FAC300_ANUAL), .groups = "drop") %>% mutate(formal = "Total"))
  # Figura 5
  tasa <- function(d) pw(d$informal, d$FAC300_ANUAL) * 100
  inf_tab <- tibble(
    grupo = inf_emb$grupo,
    tasa = c(INF_PERU, tasa(ocup), tasa(filter(ocup, mujer == 0)), tasa(filter(ocup, mujer == 1)),
             tasa(filter(ocup, AREA == 1)), tasa(filter(ocup, AREA == 2)),
             map_dbl(1:4, ~ tasa(filter(ocup, nivel == niveles[.x])))),
    tipo = inf_emb$tipo)
  # Figura 6
  lor <- ing_df %>% arrange(ing) %>%
    mutate(cw = cumsum(FAC300_ANUAL) / sum(FAC300_ANUAL), cy = cumsum(FAC300_ANUAL * ing) / sum(FAC300_ANUAL * ing))
  lor <- bind_rows(tibble(cw = 0, cy = 0), lor %>% select(cw, cy))
  # Figura 7
  cuantil_w <- function(x, w, p) { o <- order(x); x <- x[o]; w <- w[o]; x[which(cumsum(w) / sum(w) >= p)[1]] }
  cajas <- ing_df %>% filter(!is.na(nivel)) %>% group_by(nivel, sexo) %>%
    summarise(q1 = cuantil_w(ing, FAC300_ANUAL, .25), mediana = cuantil_w(ing, FAC300_ANUAL, .5), q3 = cuantil_w(ing, FAC300_ANUAL, .75),
              lo = min(ing[log(ing) >= log(q1) - 1.5 * (log(q3) - log(q1))]),
              hi = max(ing[log(ing) <= log(q3) + 1.5 * (log(q3) - log(q1))]), .groups = "drop")
  atipicos <- ing_df %>% filter(!is.na(nivel)) %>% inner_join(cajas, by = c("nivel", "sexo")) %>% filter(ing < lo | ing > hi)
  # Figura 8
  d8 <- ing_df %>% filter(!is.na(educ))
  puntos <- d8 %>% group_by(sexo, educ) %>% summarise(gm = exp(pw(lning, FAC300_ANUAL)), n = n(), .groups = "drop") %>% filter(n >= 10)
  rectas <- d8 %>% group_by(sexo) %>% group_modify(~ { m <- lm(lning ~ educ, data = .x, weights = FAC300_ANUAL)
  e <- seq(0, 18, .25); tibble(educ = e, ing = exp(predict(m, newdata = tibble(educ = e))), b = coef(m)[["educ"]]) }) %>% ungroup()
  
  fte_epen  <- "Fuente: INEI – EPEN 2023, Cusco. Estimaciones ponderadas con FAC300_ANUAL."
  fte_apr   <- fte_epen
} else {
  message("\nAVISO: no encontré 08_Cusco_EPEN_Anual_2023.csv. Se usan los datos incluidos en el código ",
          "(cuadros del informe y valores medidos en sus gráficos).\n")
  ing_mes <- tibble(MES = 1:12, Nominal = nominal_emb) %>% left_join(ipc2023, by = "MES") %>% mutate(Real = Nominal / ipc * 100) %>% select(MES, Nominal, Real)
  sect <- sect_emb; total_ocup <- TOTAL_OCUP_EMB
  barras <- barras_emb
  inf_tab <- inf_emb
  lor <- tibble(cw = seq(0, 1, by = .0025)) %>%
    mutate(cy = spline(lorenz_emb$cw, lorenz_emb$cy, xout = cw, method = "hyman")$y)
  cajas <- cajas_emb %>% mutate(nivel = factor(nivel, niveles), sexo = factor(sexo, c("Hombres", "Mujeres")))
  atipicos <- tibble(nivel = factor(character(), niveles), sexo = factor(character(), c("Hombres", "Mujeres")), ing = numeric())
  puntos <- puntos_emb %>% group_by(sexo) %>% mutate(n = round(area / sum(area) * N_OBS_SEXO[[first(sexo)]])) %>% ungroup() %>% select(sexo, educ, gm, n)
  rectas <- recta_emb %>% group_by(sexo) %>% reframe(educ = seq(0, 18, .25), ing = exp(a + b * educ), b = b)
  fte_epen <- "Fuente: INEI – EPEN 2023, Cusco (cuadros del informe). Ponderado con FAC300_ANUAL."
  fte_apr  <- "Fuente: INEI – EPEN 2023, Cusco. Valores aproximados, medidos en la figura del informe."
}

# ==========================================================================
# FIGURA 1. Variación interanual y mensual del IPC
# ==========================================================================
fte_ipc <- "Fuente: INEI – IPC de Cusco (base dic. 2021 = 100)."
mx <- ipc %>% slice_max(var_anual, n = 1, with_ties = FALSE)
mn <- ipc %>% slice_min(var_anual, n = 1, with_ties = FALSE)
g_mes <- prod(1 + ipc$var_mensual / 100)^(1 / nrow(ipc)) - 1
mes_nom <- c("ene.","feb.","mar.","abr.","may.","jun.","jul.","ago.","set.","oct.","nov.","dic.")
mes_largo <- c("enero","febrero","marzo","abril","mayo","junio","julio","agosto","setiembre","octubre","noviembre","diciembre")

f1 <- ggplot(ipc, aes(t)) +
  geom_col(aes(y = var_mensual, fill = "Variación mensual"), width = .62, colour = LILA_OSC, linewidth = .3) +
  geom_hline(yintercept = 0, colour = GRIS_OSC, linewidth = .4) +
  geom_line(aes(y = var_anual, colour = "Variación interanual (12 meses)"), linewidth = 1.6, lineend = "round", na.rm = TRUE) +
  geom_point(data = bind_rows(mx, mn), aes(y = var_anual), size = 4, shape = 21, fill = CORAL, colour = CORAL_OSC, stroke = 1.2) +
  annotate("text", x = mx$t + .7, y = mx$var_anual + .5, hjust = 0, fontface = "bold", size = 3.8, colour = CORAL_OSC,
           label = paste0(num(mx$var_anual, 2), " % (", mes_nom[mx$mes_num], " ", mx$anio, ")")) +
  annotate("text", x = mn$t + .5, y = mn$var_anual - 1.0, hjust = 0, fontface = "bold", size = 3.8, colour = CORAL_OSC,
           label = paste0(num(mn$var_anual, 2), " % (", mes_nom[mn$mes_num], " ", mn$anio, ")")) +
  scale_colour_manual(values = c("Variación interanual (12 meses)" = AZUL_OSC)) +
  scale_fill_manual(values = c("Variación mensual" = LILA)) +
  guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2)) +
  scale_x_continuous(breaks = c(1, 7, 13, 19, 25, 31),
                     labels = c("Ene 2022", "Jul 2022", "Ene 2023", "Jul 2023", "Ene 2024", "Jul 2024")) +
  scale_y_continuous(breaks = seq(0, 12, 2), expand = expansion(mult = c(.06, .08))) +
  labs(title = "Inflación en Cusco: variación interanual y mensual del IPC, 2022–2024",
       subtitle = "Índice General de Precios al Consumidor, base dic. 2021 = 100", x = NULL, y = "%",
       caption = nota(paste0(
         "La inflación interanual llegó a su máximo en ", mes_largo[mx$mes_num], " de ", mx$anio, " (", num(mx$var_anual, 2),
         " %) y cayó a ", num(mn$var_anual, 2), " % en ", mes_largo[mn$mes_num], " de ", mn$anio,
         ". En los 36 meses los precios crecieron en promedio ", num(g_mes * 100, 2), " % al mes, equivalente a ",
         num(((1 + g_mes)^12 - 1) * 100, 1), " % anual. Las barras miden el cambio frente al mes anterior."), fte_ipc)) +
  tema
mostrar_y_guardar(f1, "Figura_1_inflacion_interanual.png")

# ==========================================================================
# FIGURA 2. Ingreso laboral promedio nominal y real por mes
# ==========================================================================
largo <- ing_mes %>% pivot_longer(c(Nominal, Real), names_to = "serie", values_to = "valor") %>%
  mutate(serie = recode(serie, Nominal = "Ingreso nominal", Real = "Ingreso real (precios de dic. 2021)"))
prom_nom <- mean(ing_mes$Nominal); prom_rea <- mean(ing_mes$Real)
pmax_n <- ing_mes %>% slice_max(Nominal, n = 1)
f2 <- ggplot(largo, aes(MES, valor, colour = serie, fill = serie)) +
  geom_line(linewidth = 1.6, lineend = "round") +
  geom_point(size = 3.6, shape = 21, colour = "white", stroke = 1.1) +
  scale_colour_manual(values = c(AZUL_OSC, CORAL_OSC)) + scale_fill_manual(values = c(AZUL, CORAL)) +
  scale_x_continuous(breaks = 1:12, labels = c("Ene","Feb","Mar","Abr","May","Jun","Jul","Ago","Set","Oct","Nov","Dic")) +
  scale_y_continuous(limits = c(900, 1800), breaks = seq(900, 1800, 100), labels = label_number(big.mark = " ")) +
  labs(title = "Ingreso laboral promedio nominal y real por mes, Cusco 2023",
       subtitle = "Deflactado con el IPC de Cusco de cada mes (base dic. 2021 = 100)", x = NULL, y = "Soles por mes",
       caption = nota(paste0(
         "Cada ingreso se deflacta con el IPC de Cusco del mes de la entrevista: ingreso real = nominal / IPC × 100. ",
         "El ingreso promedio de 2023 es de unos S/ ", num(prom_nom, 0), " nominales, equivalentes a unos S/ ", num(prom_rea, 0),
         " a precios de dic. 2021 (≈ ", num((1 - prom_rea / prom_nom) * 100, 0), " % menos). El punto más alto es ",
         mes_largo[pmax_n$MES], ". El eje no parte de cero."), fte_apr)) +
  tema
mostrar_y_guardar(f2, "Figura_2_ingreso_nominal_real.png")

# ==========================================================================
# FIGURA 3. Participación sectorial del empleo
# ==========================================================================
sec1 <- sect %>% slice_max(participacion, n = 1)
f3 <- ggplot(sect, aes(participacion, reorder(sector, participacion))) +
  geom_col(width = .66, fill = VERDE_SECT, colour = "#2F6352", linewidth = .4) +
  geom_text(aes(label = paste0(num(participacion, 1), "%")), hjust = -.15, size = 3.7, colour = TEXTO, fontface = "bold") +
  scale_x_continuous(limits = c(0, 45), breaks = seq(0, 45, 5), expand = c(0, 0)) +
  labs(title = "Participación sectorial del empleo, Cusco 2023",
       subtitle = paste0("Ocupados por rama de actividad (CIIU Rev. 4); total = ", format(round(total_ocup), big.mark = " ")),
       x = "% de la población ocupada", y = NULL,
       caption = nota(paste0(
         "Cuatro de cada diez ocupados de Cusco trabajan en el sector ", tolower(sec1$sector), " (", num(sec1$participacion, 1),
         " %), seguido por comercio y por administración pública, educación y salud. Las ramas se agruparon a partir del ",
         "código CIIU Rev. 4 (C309_COD). Minería emplea a menos del 1 %."), fte_epen)) +
  tema + theme(panel.grid.major.y = element_blank())
mostrar_y_guardar(f3, "Figura_3_participacion_sectorial.png")

# ==========================================================================
# FIGURA 4. Ingreso laboral promedio por sexo y condición de formalidad
# ==========================================================================
barras <- barras %>% mutate(formal = factor(formal, c("Formal", "Informal", "Total")), sexo = factor(sexo, c("Hombres", "Mujeres")))
gv <- function(s, f) barras$ing[barras$sexo == s & barras$formal == f]
f4 <- ggplot(barras, aes(formal, ing, fill = sexo, colour = sexo)) +
  geom_col(position = position_dodge(.8), width = .72, linewidth = .5) +
  geom_text(aes(label = paste("S/", format(round(ing), big.mark = " ", trim = TRUE))),
            position = position_dodge(.8), vjust = -.5, size = 3.8, colour = TEXTO, fontface = "bold") +
  scale_fill_manual(values = c(AZUL, CORAL)) + scale_colour_manual(values = c(AZUL_OSC, CORAL_OSC)) +
  scale_y_continuous(limits = c(0, 3400), breaks = seq(0, 3000, 500), labels = label_number(big.mark = " "), expand = expansion(mult = c(0, .02))) +
  labs(title = "Ingreso laboral promedio mensual por sexo y condición de formalidad",
       subtitle = "Ocupados con ingreso laboral positivo, Cusco 2023", x = NULL, y = "Soles por mes",
       caption = nota(paste0(
         "En promedio las mujeres ganan S/ ", num(gv("Hombres", "Total") - gv("Mujeres", "Total"), 0), " menos que los hombres (S/ ",
         num(gv("Mujeres", "Total"), 0), " frente a S/ ", num(gv("Hombres", "Total"), 0), "). Dentro del empleo formal ganan el ",
         num(gv("Mujeres", "Formal") / gv("Hombres", "Formal") * 100, 0), " % de lo que ganan los hombres y en el informal el ",
         num(gv("Mujeres", "Informal") / gv("Hombres", "Informal") * 100, 0), " %. La formalidad pesa más que el sexo: un hombre formal gana ",
         num(gv("Hombres", "Formal") / gv("Hombres", "Informal"), 1), " veces lo que un hombre informal."), fte_epen)) +
  tema + theme(panel.grid.major.x = element_blank())
mostrar_y_guardar(f4, "Figura_4_ingreso_sexo_formalidad.png")

# ==========================================================================
# FIGURA 5. Tasa de empleo informal: Cusco frente al Perú
# ==========================================================================
f5 <- ggplot(inf_tab, aes(tasa, factor(grupo, rev(grupo)), fill = tipo, colour = tipo)) +
  geom_col(width = .68, linewidth = .4) +
  geom_vline(xintercept = INF_PERU, linetype = "dashed", colour = LILA_OSC, linewidth = .8) +
  geom_text(aes(label = paste0(num(tasa, 1), "%")), hjust = -.15, size = 3.6, colour = TEXTO, fontface = "bold") +
  scale_fill_manual(values = c("Perú" = LILA, "Cusco total" = CORAL, "Cusco por grupo" = MENTA)) +
  scale_colour_manual(values = c("Perú" = LILA_OSC, "Cusco total" = CORAL_OSC, "Cusco por grupo" = MENTA_OSC)) +
  scale_x_continuous(limits = c(0, 112), breaks = seq(0, 100, 20), expand = c(0, 0)) +
  labs(title = "Tasa de empleo informal en Cusco y en el Perú, 2023",
       subtitle = "% de ocupados con empleo informal; la línea punteada marca el promedio nacional (71,1 %)",
       x = "% de la población ocupada con empleo informal", y = NULL,
       caption = nota(paste0(
         "Cusco tiene ", num(inf_tab$tasa[2], 1), " % de empleo informal, ", num(inf_tab$tasa[2] - INF_PERU, 1),
         " puntos porcentuales sobre el promedio nacional. La brecha se explica sobre todo por el área rural (",
         num(inf_tab$tasa[6], 1), " %); la zona urbana (", num(inf_tab$tasa[5], 1),
         " %) está casi igual al promedio nacional. A más educación, menos informalidad."),
         "Fuente: Cusco, EPEN 2023 ponderada con FAC300_ANUAL; Perú, INEI (Producción y empleo informal 2022–2023).")) +
  tema + theme(panel.grid.major.y = element_blank(), legend.position = "none")
mostrar_y_guardar(f5, "Figura_5_informalidad_cusco_peru.png", alto = 5.8)

# ==========================================================================
# FIGURA 6. Curva de Lorenz y Gini
# ==========================================================================
cy_en <- function(p) approx(lor$cw, lor$cy, xout = p)$y
if (usa_csv) {
  gini <- 1 - sum(diff(lor$cw) * (head(lor$cy, -1) + tail(lor$cy, -1)))   # trapecios
  sh50 <- cy_en(.5) * 100; sh10 <- (1 - cy_en(.9)) * 100; sh20 <- (1 - cy_en(.8)) * 100
  n_ing <- nrow(ing_df); fte6 <- fte_epen
} else {
  gini <- GINI_INFORME; sh50 <- SH50_INFORME; sh10 <- SH10_INFORME; sh20 <- SH20_INFORME
  n_ing <- 5353; fte6 <- "Fuente: INEI – EPEN 2023, Cusco. Gini y participaciones del informe; forma de la curva medida en la figura."
}
lineas <- bind_rows(lor %>% mutate(serie = "Curva de Lorenz"), tibble(cw = c(0, 1), cy = c(0, 1), serie = "Igualdad perfecta"))
f6 <- ggplot() +
  geom_ribbon(data = lor, aes(cw, ymin = cy, ymax = cw), fill = AZUL, alpha = .28) +
  geom_line(data = lineas, aes(cw, cy, colour = serie, linetype = serie, linewidth = serie)) +
  annotate("label", x = .70, y = .27, label = paste("Gini =", num(gini, 3)), fontface = "bold", size = 5,
           colour = AZUL_OSC, fill = "white", label.size = .35) +
  scale_colour_manual(values = c("Igualdad perfecta" = GRIS_OSC, "Curva de Lorenz" = AZUL_OSC), breaks = c("Igualdad perfecta", "Curva de Lorenz")) +
  scale_linetype_manual(values = c("Igualdad perfecta" = "dashed", "Curva de Lorenz" = "solid"), breaks = c("Igualdad perfecta", "Curva de Lorenz")) +
  scale_linewidth_manual(values = c("Igualdad perfecta" = .8, "Curva de Lorenz" = 1.7), breaks = c("Igualdad perfecta", "Curva de Lorenz")) +
  scale_x_continuous(labels = percent_format(accuracy = 1), expand = c(0, 0)) +
  scale_y_continuous(labels = percent_format(accuracy = 1), expand = c(0, 0)) +
  coord_equal() +
  labs(title = "Curva de Lorenz del ingreso laboral, Cusco 2023",
       subtitle = paste0("Ocupados con ingreso laboral positivo (n = ", format(n_ing, big.mark = " "), ")"),
       x = "% acumulado de ocupados (de menor a mayor ingreso)", y = "% acumulado del ingreso laboral",
       caption = nota(paste0(
         "El área sombreada entre la diagonal y la curva es la desigualdad que mide el Gini (", num(gini, 3),
         "; 0 = todos ganan igual, 1 = uno solo recibe todo). El 50 % de ocupados con menores ingresos recibe solo el ",
         num(sh50, 1), " % del ingreso total; el 20 % más rico recibe el ", num(sh20, 1), " % y el 10 % más rico concentra el ",
         num(sh10, 1), " %."), fte6, ancho = 80)) +
  tema + theme(legend.position = c(.2, .9), legend.background = element_rect(fill = "white", colour = NA))
mostrar_y_guardar(f6, "Figura_6_curva_lorenz.png", ancho = 6.8, alto = 7.2)

# ==========================================================================
# FIGURA 7. Distribución del ingreso por sexo y nivel educativo (cajas)
# ==========================================================================
med <- function(n, s) cajas$mediana[cajas$nivel == n & cajas$sexo == s]
f7 <- ggplot(cajas, aes(nivel, fill = sexo, colour = sexo)) +
  geom_point(data = atipicos, aes(y = ing), position = position_dodge(.75), size = 1.1, alpha = .45, show.legend = FALSE) +
  geom_boxplot(aes(ymin = lo, lower = q1, middle = mediana, upper = q3, ymax = hi),
               stat = "identity", position = position_dodge(.75), width = .62, alpha = .5, linewidth = .75) +
  scale_fill_manual(values = c(AZUL, CORAL)) + scale_colour_manual(values = c(AZUL_OSC, CORAL_OSC)) +
  scale_y_log10(labels = label_number(big.mark = " "), breaks = c(5, 10, 25, 50, 100, 250, 500, 1000, 2500, 5000, 10000, 20000)) +
  scale_x_discrete(labels = label_wrap(14)) +
  labs(title = "Distribución del ingreso laboral por sexo y nivel educativo, Cusco 2023",
       subtitle = "Caja: cuartiles ponderados; línea: mediana; bigotes: 1,5 × RIC del logaritmo del ingreso",
       x = NULL, y = "Soles por mes (escala logarítmica)",
       caption = nota(paste0(
         "El ingreso sube con cada nivel educativo y en todos las mujeres tienen una mediana menor. La de las mujeres equivale al ",
         num(med("Primaria o menos", "Mujeres") / med("Primaria o menos", "Hombres") * 100, 0), " % de la de los hombres en primaria, al ",
         num(med("Secundaria", "Mujeres") / med("Secundaria", "Hombres") * 100, 0), " % en secundaria y al ",
         num(med("Superior universitaria", "Mujeres") / med("Superior universitaria", "Hombres") * 100, 0),
         " % entre universitarios: la brecha es mayor en secundaria y se reduce con la educación superior.",
         if (!usa_csv) " No se dibujan los valores atípicos." else " Los puntos son valores atípicos, conservados por ser ingresos reportados."),
         if (usa_csv) fte_epen else "Fuente: INEI – EPEN 2023, Cusco. Medianas del informe; cuartiles y bigotes medidos en la figura.")) +
  tema + theme(panel.grid.major.x = element_blank())
mostrar_y_guardar(f7, "Figura_7_boxplot_sexo_educacion.png", ancho = 8.6, alto = 5.9)

# ==========================================================================
# FIGURA 8. Ingreso según años de educación, por sexo
# ==========================================================================
ret <- rectas %>% distinct(sexo, b) %>% mutate(r = (exp(b) - 1) * 100)
f8 <- ggplot() +
  geom_line(data = rectas, aes(educ, ing, colour = sexo), linewidth = 1.7, lineend = "round") +
  geom_point(data = puntos, aes(educ, gm, size = n, fill = sexo), shape = 21, colour = "white", stroke = .9, alpha = .95) +
  scale_colour_manual(values = c(AZUL_OSC, CORAL_OSC)) + scale_fill_manual(values = c(AZUL, CORAL)) +
  scale_size_area(max_size = 11, guide = "none") +
  scale_y_log10(labels = label_number(big.mark = " "), breaks = c(250, 500, 1000, 2000, 4000)) +
  scale_x_continuous(breaks = seq(0, 18, 2)) +
  guides(colour = "none", fill = guide_legend(override.aes = list(size = 5))) +
  labs(title = "Ingreso laboral según años de educación, por sexo",
       subtitle = "Cada punto: media geométrica del ingreso por año de estudio (tamaño = observaciones);\nlíneas: ajuste log-lineal",
       x = "Años de educación", y = "Ingreso mensual típico, S/ (escala log.)",
       caption = nota(paste0(
         "Cada año adicional de estudio se asocia con ", num(ret$r[ret$sexo == "Hombres"], 1), " % más ingreso en hombres y ",
         num(ret$r[ret$sexo == "Mujeres"], 1), " % en mujeres, y la línea de las mujeres queda por debajo de la de los hombres en todo el rango. ",
         if (usa_csv) "Se omiten los años de estudio con menos de 10 casos." else ""), fte_apr)) +
  tema
mostrar_y_guardar(f8, "Figura_8_dispersion_educacion.png", alto = 5.8)

message("\nListo. Las 8 figuras están en: ", normalizePath(CARPETA_SALIDA))