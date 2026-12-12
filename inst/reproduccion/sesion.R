# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Ejecute cada análisis en su turno. El caché evita volver a importar y preparar
# la base cuando se usan el mismo archivo y las mismas decisiones.
orden <- readLines("orden.txt", encoding = "UTF-8")
raiz_resultados <- normalizePath(".", mustWork = TRUE)
cache <- new.env(parent = emptyenv())
for (ruta in orden) {
  nombre <- basename(ruta)
  message("
── ", nombre, " ──")
  entorno <- new.env(parent = globalenv())
  entorno$.allqu_datos_cache <- cache
  tryCatch(sys.source(file.path(ruta, "analisis.R"), envir = entorno, chdir = TRUE),
           error = function(e) stop("Falló el análisis ", nombre, ": ", conditionMessage(e), call. = FALSE))
  origen <- file.path(ruta, "resultados")
  destino <- file.path(raiz_resultados, "resultados", nombre)
  dir.create(destino, recursive = TRUE, showWarnings = FALSE)
  salidas <- list.files(origen, full.names = TRUE)
  if (!all(file.copy(salidas, destino, overwrite = TRUE))) stop("No se pudieron copiar las salidas de ", nombre)
}
message("Sesión reproducida. Abra la carpeta resultados para revisar los análisis numerados.")
