# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# 1. Abra instalar.R si aún no preparó las versiones de este proyecto.
library(ggplot2)
source("funciones/formato_apa.R", local = TRUE)
source("funciones/utilidades.R", local = TRUE)
source("funciones/version.R", local = TRUE)
source("funciones/referencias_metodologicas.R", local = TRUE)
source("funciones/yupaq_reproducible.R", local = TRUE)
referencia <- readRDS("referencia.rds")

# 2. Abra el archivo con el lector de Allqucha.
source("funciones/lectura_allqucha.R", local = TRUE)
# 3. Repita los pasos de preparación que quedaron registrados.
source("funciones/preparacion_reproducible.R", local = TRUE)
datos <- allqu_leer_proyecto_r(referencia)

# 4. Revise la distribución de los ítems y los datos perdidos.
print(summary(datos))
cfg <- referencia$configuracion

# 5. Conserve el mapa de ítems, los grupos y el tipo de medición.
# Las simulaciones y la rotación conservan las semillas elegidas por Yupaq.
message("Procedimiento de Yupaq: ", cfg$tipo)
if (cfg$tipo %in% c("afc", "validez", "invar")) {
  message(if (any(cfg$mapa$Tipo_medicion == "Ordinal", na.rm = TRUE))
            "Se usa WLSMV con indicadores ordinales." else "Se usa MLR con datos faltantes por FIML.")
}
if (cfg$paralelo || cfg$tipo == "paralelo") message("Análisis paralelo: semilla 2026 y 50 iteraciones en un núcleo.")
if (cfg$tipo == "afe") message("Ajuste exploratorio: semilla 11225.")
if (cfg$tipo == "conf") message("Omega: semilla 11224.")

# 6. Ejecute el procedimiento elegido y muestre los resultados de referencia.
r <- switch(cfg$tipo,
  paralelo = yupaq_calcular_paralelo(datos, cfg$items),
  afe = yupaq_calcular_afe(datos, cfg),
  afc = yupaq_calcular_afc(datos, cfg$mapa),
  conf = yupaq_calcular_conf(datos, cfg$mapa),
  validez = yupaq_calcular_validez(yupaq_calcular_afc(datos, cfg$mapa)),
  invar = yupaq_calcular_invar(datos, cfg$mapa, cfg$modelo, cfg$grupo)
)
if (!is.null(r$error)) stop(r$error)
paralelo <- if (cfg$paralelo) yupaq_calcular_paralelo(datos, cfg$items)
estadisticos <- yupaq_referencia(cfg$tipo, r, paralelo)
print(estadisticos)

# 7. Compruebe las cargas, índices, coeficientes o simulaciones de este procedimiento.
allqu_verificar_replica(referencia$estadisticos, estadisticos)

# 8. Genere el mismo Word y las figuras de Yupaq.
dir.create("resultados", showWarnings = FALSE)
word <- "resultados/tabla.docx"
figura <- "resultados/figura.png"
switch(cfg$tipo,
  paralelo = {
    yupaq_word_paralelo(word, r)
    allqu_guardar_png_r(figura, yupaq_figura_paralelo(r), 9, 5.5)
  },
  afe = {
    yupaq_word_afe(word, r, cfg$citar_paralelo)
    allqu_guardar_png_r(figura, yupaq_figura_afe(r), 8, max(5, .38 * nrow(r$fit$loadings)))
    if (!is.null(paralelo) && length(paralelo$fa_values)) {
      allqu_guardar_png_r("resultados/paralelo.png", yupaq_figura_paralelo(paralelo), 9, 5.5)
    }
  },
  afc = {
    yupaq_word_afc(word, r)
    allqu_guardar_png_r(figura, yupaq_figura_afc(r), 9, max(5, .32 * nrow(r$cargas)))
  },
  conf = {
    yupaq_word_conf(word, r)
    allqu_guardar_png_r(figura, yupaq_figura_conf(r, cfg$escala),
                        9, max(5, .28 * nrow(r$diag[[cfg$escala]])))
  },
  validez = {
    yupaq_word_validez(word, r)
    allqu_guardar_png_r(figura, yupaq_figura_validez(r), 9, 5.5)
  },
  invar = {
    yupaq_word_invar(word, r)
    allqu_guardar_png_r(figura, yupaq_figura_invar(r), 9, 5.5)
  }
)
