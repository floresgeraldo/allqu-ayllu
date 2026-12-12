# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# 1. Abra instalar.R si aún no preparó las versiones del proyecto.
library(ggplot2)
source("funciones/formato_apa.R", local = TRUE)
source("funciones/utilidades.R", local = TRUE)
source("funciones/supuestos.R", local = TRUE)
source("funciones/version.R", local = TRUE)
source("funciones/referencias_metodologicas.R", local = TRUE)
source("funciones/regresion_reproducible.R", local = TRUE)
referencia <- readRDS("referencia.rds")

# 2. Abra el archivo con el lector de Allqucha.
source("funciones/lectura_allqucha.R", local = TRUE)
# 3. Repita las decisiones de preparación en el mismo orden.
source("funciones/preparacion_reproducible.R", local = TRUE)
datos <- allqu_leer_proyecto_r(referencia)

# 4. Revise las variables y sus datos perdidos antes de ajustar el modelo.
cfg <- referencia$configuracion
print(summary(datos[unique(c(cfg$y, cfg$x))]))

# 5. Conserve la codificación de la respuesta y revise el diagnóstico del modelo.
# El ajuste multinomial usa la semilla 11222. Los empates de clasificación ordinal usan 11226.
message("Familia del modelo: ", cfg$tipo)
if (!is.null(cfg$orden_ordinal) && cfg$tipo == "ordinal") {
  message("Orden de la respuesta: ", paste(cfg$orden_ordinal, collapse = " < "))
}

# 6. Ajuste el modelo y examine los coeficientes y la colinealidad.
r <- allqu_calcular_regresion(datos, cfg)
print(r$coefs)
print(r$vif)
message("Casos utilizados: ", r$n, ". Valor p del modelo: ", format.pval(r$p_modelo))

# 7. Compare coeficientes, diagnósticos y medidas de ajuste con la referencia.
allqu_verificar_replica(referencia$estadisticos, allqu_referencia_regresion(r, cfg$mapa))

# 8. Genere la tabla Word y la figura tal como las exporta Allqu.
dir.create("resultados", showWarnings = FALSE)
allqu_word_regresion("resultados/tabla.docx", r, cfg$mapa)
allqu_guardar_png_r("resultados/figura.png", allqu_figura_regresion(r), 10, 6.5)

allqu_word_supuestos_regresion("resultados/diagnostico.docx", r, referencia$incluir_graficos)
graficos <- allqu_graficos_regresion(r)
for (i in seq_along(graficos)) {
  allqu_guardar_png_r(file.path("resultados", paste0("diagnostico_", i, ".png")), graficos[[i]], 8.5, 5.5)
}
