# Informalidad, ingresos e inflación en Cusco

Proyecto integrador de Análisis de Datos Económicos (UNSAAC, 2026-II).

**Grupo:** Ccalloquispe Alvarez (Yaedi Luz), Cuyo Lima (Lizbeth Maribel), Muñoz Mayhua (Shanda Melisa), Surco Quispe (Rosmery).

## Estructura
| Carpeta | Contenido |
|---|---|
| `datos_raw/` | Datos originales (no se editan) |
| `datos_clean/` | Datos y resultados generados por el código |
| `scripts/` | `01_indicadores_figuras.R`, `02_series_pronosticos.R` y `03_horas_brecha.R` |
| `reportes/` | Reporte dinámico (`.Rmd`), su versión `.html` y las figuras |

## Cómo reproducirlo
1. Copiar `08_Cusco_EPEN_Anual_2023.csv` en `datos_raw/` (si aún no está).
2. Abrir `informalidad-cusco.Rproj` en RStudio.
3. Instalar una sola vez: `install.packages(c("tidyverse","haven","scales","rmarkdown","knitr","survey"))`
4. Abrir `reportes/reporte_final.Rmd` y pulsar **Knit**.

Nota: `datos_raw/ipc_interanual_2022.csv` contiene la variación interanual de 2022, transcrita de la Entrega 1 (calcularla requiere el IPC de 2021).

Nota: el CSV de la EPEN incluido es el filtro de Cusco (CCDD = 08) del archivo original del INEI.
