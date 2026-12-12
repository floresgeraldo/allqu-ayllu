# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# 1. Si es la primera vez, ejecute instalar.R para usar las mismas versiones.
library(ggplot2)
source("funciones/formato_apa.R", local = TRUE)
source("funciones/utilidades.R", local = TRUE)
source("funciones/supuestos.R", local = TRUE)
source("funciones/version.R", local = TRUE)
source("funciones/referencias_metodologicas.R", local = TRUE)
source("funciones/comparacion_reproducible.R", local = TRUE)
referencia <- readRDS("referencia.rds")

# 2. Importe el archivo con el lector de Allqucha.
source("funciones/lectura_allqucha.R", local = TRUE)
# 3. Repita la preparación en el mismo orden.
source("funciones/preparacion_reproducible.R", local = TRUE)
datos <- allqu_leer_proyecto_r(referencia)

# 4 y 5. Revise la descripción de grupos o mediciones y sus diagnósticos.
# El guion conserva la prueba elegida: una desviación de la normalidad no la cambia por sí sola.
r <- allqu_calcular_comparacion(datos, referencia$configuracion)
print(r$resumen)
print(r$normas)
print(r$diagnostico)
print(r$bf)

# 6. Calcule la prueba elegida y las comparaciones posteriores cuando correspondan.
resultado <- allqu_referencia_comparacion(r, referencia$prueba)
print(resultado$prueba)
print(resultado$posthoc)

# 7. Compruebe el contraste, los efectos, los diagnósticos y las comparaciones posteriores.
allqu_verificar_replica(referencia$estadisticos, resultado)

# 8. Genere la tabla Word y la figura de la aplicación.
dir.create("resultados", showWarnings = FALSE)
allqu_word_comparacion("resultados/tabla.docx", r, referencia$prueba)
allqu_guardar_png_r("resultados/figura.png", allqu_figura_comparacion(r), 10, 6.5)

allqu_word_supuestos_comparacion("resultados/diagnostico.docx", r, referencia$incluir_graficos)
qq <- allqu_qq_comparacion(r)
if (!is.null(qq)) allqu_guardar_png_r("resultados/qq.png", qq, 8.5, 5.5)
