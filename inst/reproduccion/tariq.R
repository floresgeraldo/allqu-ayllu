# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# 1. Abra instalar.R si todavía no preparó los paquetes del proyecto.
source("funciones/version.R", local = TRUE)
source("funciones/contrato_allqu_ayllu.R", local = TRUE)
source("funciones/lectores.R", local = TRUE)
source("funciones/proyecto_allqu.R", local = TRUE)
source("funciones/metadatos_tariq.R", local = TRUE)
source("funciones/preparacion_reproducible.R", local = TRUE)
source("funciones/tariq_reproducible.R", local = TRUE)
referencia <- readRDS("referencia.rds")
cfg <- referencia$configuracion

# 2. Abra de nuevo el mismo archivo con el lector de Tariq.
if (referencia$original && cfg$tipo == "exportacion") {
  clave <- Sys.getenv("ALLQU_CLAVE_PROYECTO")
  p <- leer_proyecto_allqu(referencia$archivo, clave)
  datos <- datos_exportables_allqu(p)
} else if (referencia$original) {
  lecturas <- leer_archivo_universal(referencia$archivo, cfg$nombre, permitir_r = cfg$permitir_r, permitir_zip = TRUE)
  datos <- lecturas$tablas[[cfg$tabla]]
} else {
  datos <- readRDS(referencia$archivo)
  message("Se parte de la tabla ya convertida.")
}

# 3. Recupere los metadatos y aplique el diccionario usado en Tariq.
meta <- capturar_metadata_allqu(datos, origen = cfg$nombre)
if (!is.null(cfg$diccionario)) {
  meta <- tryCatch(aplicar_diccionario_tariq(meta, cfg$diccionario, datos),
                   error = function(e) { message(conditionMessage(e)); meta })
}

# 4 y 5. Revise las dimensiones y las observaciones sobre las variables.
message(nrow(datos), " filas y ", ncol(datos), " variables.")
print(meta$contrato)

# 6 y 7. Repita y compruebe los resultados de la conversión o de la exportación.
r <- tariq_resultado_reproducible(datos, meta, cfg)
allqu_verificar_replica(referencia$estadisticos, r)

# 8. Genere el informe y el gráfico de Tariq y el archivo de intercambio.
dir.create("resultados", showWarnings = FALSE)
tariq_word_reproducible("resultados/tabla.docx", r$diagnostico)
tariq_png_reproducible("resultados/figura.png", r$diagnostico)
if (!is.null(cfg$formato)) {
  exportar_datos_allqu(datos, file.path("resultados", paste0("base.", cfg$formato)), cfg$formato)
} else if (referencia$original) {
  p <- construir_proyecto_allqu(datos, cfg$nombre, cfg$proyecto, lecturas$familia,
                                  lecturas$advertencias, meta)
  if (isTRUE(cfg$protegido)) {
    clave <- Sys.getenv("ALLQU_CLAVE_NUEVA")
    if (nchar(clave) >= 10L) allqu_encrypt_project(p, clave, "resultados/proyecto.allqu")
    else message("Para escribir el proyecto cifrado, indique ALLQU_CLAVE_NUEVA en su entorno local.")
  } else saveRDS(p, "resultados/proyecto.allqu", compress = "xz")
}
