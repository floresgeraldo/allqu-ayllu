# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# 1. Abra instalar.R si todavía no preparó las versiones de este proyecto.
library(ggplot2)
source("funciones/formato_apa.R", local = TRUE)
source("funciones/utilidades.R", local = TRUE)
source("funciones/version.R", local = TRUE)
source("funciones/referencias_metodologicas.R", local = TRUE)
source("funciones/mecanismos_reproducible.R", local = TRUE)
referencia <- readRDS("referencia.rds")

# 2. Abra el mismo archivo con el lector de Allqucha.
source("funciones/lectura_allqucha.R", local = TRUE)
# 3. Repita las decisiones que prepararon los datos.
source("funciones/preparacion_reproducible.R", local = TRUE)
datos <- allqu_leer_proyecto_r(referencia)

# 4. Revise los descriptivos y los casos perdidos de las tres variables.
cfg <- referencia$configuracion
print(summary(datos[c(cfg$x, cfg$m, cfg$y)]))

# 5. Revise la forma y la variación de los residuos en las figuras Q-Q.
# En mediación se conserva cada remuestra usando la semilla 2026.
if (cfg$tipo == "mediacion") message("Bootstrap: ", cfg$boot, " remuestras; semilla ", cfg$semilla)

# 6. Ajuste el modelo y examine los efectos o las pendientes condicionales.
r <- hatun_calcular_mecanismos(datos, cfg)
print(r$tabla)
if (cfg$tipo == "moderacion") print(r$pendientes)

# 7. Coteje efectos, intervalos, pendientes, diagnósticos y remuestras.
allqu_verificar_replica(referencia$estadisticos, hatun_referencia_mecanismos(r))

# 8. Genere el Word, la figura y los diagnósticos que exporta Hatun.
dir.create("resultados", showWarnings = FALSE)
hatun_word_mecanismos("resultados/tabla.docx", r)
allqu_guardar_png_r("resultados/figura.png", hatun_figura_mecanismos(r), 10, 6.2)
if (cfg$tipo == "mediacion") {
  allqu_guardar_png_r("resultados/bootstrap.png", hatun_bootstrap_mecanismos(r), 8, 5.5)
  for (ruta in c("a", "b", "total")) {
    hatun_qq_mecanismos(file.path("resultados", paste0("qq_", ruta, ".png")), r, ruta)
  }
} else hatun_qq_mecanismos("resultados/qq_mod.png", r, "mod")
