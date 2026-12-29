# ==========================================================================
# Horas trabajadas y brecha de género, Cusco 2023 (EPEN)
# Abrir informalidad-cusco.Rproj y ejecutar este script completo.
# ==========================================================================
source("scripts/01_indicadores_figuras.R", encoding = "UTF-8")
stopifnot(usa_csv)  # requiere los microdatos en datos_raw/

# 1. Ocupados con ingreso, educación y horas semanales conocidas
h <- ing_df %>% filter(!is.na(educ), !is.na(whoraT), whoraT > 0)

# 2. Horas por sexo (ponderadas con el factor de expansión)
horas <- h %>%
  group_by(sexo) %>%
  summarise(horas_semana = pw(whoraT, FAC300_ANUAL),
            menos_40_pct = pw(whoraT < 40, FAC300_ANUAL) * 100,
            .groups = "drop")
print(horas)

# 3. Brecha antes y después de controlar las horas
m_base  <- lm(lning ~ mujer + informal + educ, data = h, weights = FAC300_ANUAL)
m_horas <- lm(lning ~ mujer + informal + educ + log(whoraT), data = h, weights = FAC300_ANUAL)

efecto <- function(m) (exp(coef(m)[["mujer"]]) - 1) * 100
brecha <- data.frame(modelo = c("Sin horas", "Con horas"),
                     efecto_mujer_pct = c(efecto(m_base), efecto(m_horas)),
                     r2 = c(summary(m_base)$r.squared, summary(m_horas)$r.squared))
print(brecha)

# 4. Guardar resultados y gráfico
write_csv(horas, "datos_clean/horas_por_sexo.csv")
write_csv(brecha, "datos_clean/brecha_con_horas.csv")

f9 <- ggplot(horas, aes(sexo, horas_semana, fill = sexo)) +
  geom_col(width = .6) +
  geom_text(aes(label = num(horas_semana, 1)), vjust = -.4, fontface = "bold") +
  scale_fill_manual(values = c(AZUL, CORAL)) +
  scale_y_continuous(limits = c(0, 55)) +
  labs(title = "Horas trabajadas por semana según sexo, Cusco 2023",
       x = NULL, y = "Horas",
       caption = "Fuente: INEI – EPEN 2023. Ponderado con FAC300_ANUAL.") +
  tema + theme(legend.position = "none")
mostrar_y_guardar(f9, "Figura_9_horas_por_sexo.png")
