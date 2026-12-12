# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# 1. Abra instalar.R si aún no preparó las versiones de este proyecto.
library(ggplot2)
source("funciones/formato_apa.R", local = TRUE)
source("funciones/utilidades.R", local = TRUE)
source("funciones/version.R", local = TRUE)
source("funciones/referencias_metodologicas.R", local = TRUE)
source("funciones/perfiles_reproducible.R", local = TRUE)
referencia <- readRDS("referencia.rds")

# 2. Abra el archivo con el lector de Allqucha.
source("funciones/lectura_allqucha.R", local = TRUE)
# 3. Repita la preparación de los indicadores, en el mismo orden.
source("funciones/preparacion_reproducible.R", local = TRUE)
datos <- allqu_leer_proyecto_r(referencia)

# 4. Revise la distribución y los casos perdidos de cada indicador.
cfg <- referencia$configuracion
print(summary(datos[cfg$indicadores]))

# 5. Conserve la estandarización elegida y compare soluciones por BIC.
# La semilla conserva la inicialización del ajuste si Mclust requiere muestreo.
message("Estandarización: ", if (isTRUE(cfg$estandarizar)) "sí" else "no",
        ". Semilla: ", cfg$semilla)

# 6. Estime las soluciones y consulte la clasificación resultante.
r <- hatun_calcular_perfiles(datos, cfg)
print(r$comparacion)
print(r$resumen_clase)

# 7. Coteje el ajuste de cada solución, la clasificación y sus probabilidades.
allqu_verificar_replica(referencia$estadisticos, hatun_referencia_perfiles(r))

# 8. Genere el Word con la comparación, el gráfico de perfiles y el BIC.
dir.create("resultados", showWarnings = FALSE)
hatun_word_perfiles("resultados/tabla.docx", r)
allqu_guardar_png_r("resultados/figura.png", hatun_figura_perfiles(r), 10, 6.2)
allqu_guardar_png_r("resultados/bic.png", hatun_bic_perfiles(r), 8, 5.5)
