# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# 1. Prepare R. Si faltan paquetes, abra instalar.R y pulse Source.
library(ggplot2)
source("funciones/formato_apa.R", local = TRUE)
source("funciones/utilidades.R", local = TRUE)
source("funciones/version.R", local = TRUE)
source("funciones/referencias_metodologicas.R", local = TRUE)
source("funciones/normalidad_reproducible.R", local = TRUE)
source("funciones/supuestos.R", local = TRUE)
referencia <- readRDS("referencia.rds")

# 2. Lea el mismo archivo con las opciones de importación de Allqucha.
source("funciones/lectura_allqucha.R", local = TRUE)
# 3. Repita las decisiones que prepararon los datos para este diagnóstico.
source("funciones/preparacion_reproducible.R", local = TRUE)
datos <- allqu_leer_proyecto_r(referencia)

# 4. Revise la cantidad de filas y el nombre de la variable.
message("Filas en la base preparada: ", nrow(datos), ". Variable: ", referencia$configuracion$nombre)

# 5. Lea Shapiro-Wilk junto con asimetría, curtosis y el gráfico Q-Q.
# La normalidad por sí sola no decide qué análisis viene después.
message("Considere en conjunto la evidencia estadística, descriptiva y gráfica.")

# 6. Calcule el diagnóstico y muestre los resultados globales y por grupo.
r <- allqu_calcular_normalidad(datos, referencia$configuracion)
print(r$descriptivos)
print(r$shapiro)
print(r$resumen_grupos)

# 7. Compare el diagnóstico numérico, incluyendo W y p sin redondear.
allqu_verificar_replica(referencia$estadisticos, allqu_referencia_normalidad(r))

# 8. Genere el Word, el histograma guiado y la gráfica Q-Q de la app.
dir.create("resultados", showWarnings = FALSE)
allqu_word_normalidad("resultados/tabla.docx", r)
allqu_word_supuestos_normalidad("resultados/diagnostico.docx", r, referencia$incluir_graficos)
allqu_guardar_png_r("resultados/histograma.png", allqu_histograma_normalidad(r), 10, 6.2)
allqu_guardar_png_r("resultados/qq.png", allqu_qq_normalidad(r), 8, 7)
