# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# 1. Abra instalar.R si todavía no preparó las versiones de este proyecto.
library(ggplot2)
source("funciones/formato_apa.R", local = TRUE)
source("funciones/utilidades.R", local = TRUE)
source("funciones/version.R", local = TRUE)
source("funciones/referencias_metodologicas.R", local = TRUE)
source("funciones/longitudinal_reproducible.R", local = TRUE)
referencia <- readRDS("referencia.rds")

# 2. Abra el archivo con el mismo lector de Allqucha.
source("funciones/lectura_allqucha.R", local = TRUE)
# 3. Repita las decisiones de preparación en el mismo orden.
source("funciones/preparacion_reproducible.R", local = TRUE)
datos <- allqu_leer_proyecto_r(referencia)

# 4. Revise cuántas mediciones aportó cada participante.
cfg <- referencia$configuracion
print(summary(table(datos[[cfg$id]])))
print(summary(datos[[cfg$resultado]]))

# 5. Conserve la representación del tiempo y la estructura de medidas repetidas.
# Revise convergencia, singularidad y el gráfico Q-Q al interpretar el ajuste.
message("Representación de tiempo elegida: ", cfg$forma_tiempo)

# 6. Ajuste la misma trayectoria longitudinal y lea su fórmula y coeficientes.
r <- hatun_calcular_longitudinal(datos, cfg)
print(r$formula)
print(r$tabla)

# 7. Coteje coeficientes, varianzas, residuos y diagnósticos.
allqu_verificar_replica(referencia$estadisticos, hatun_referencia_longitudinal(r))

# 8. Guarde la tabla Word, las trayectorias y el Q-Q.
dir.create("resultados", showWarnings = FALSE)
hatun_word_longitudinal("resultados/tabla.docx", r)
allqu_guardar_png_r("resultados/figura.png", hatun_figura_longitudinal(r, cfg), 10, 6.2)
allqu_guardar_png_r("resultados/qq.png", hatun_qq_longitudinal(r), 8, 5.5)
