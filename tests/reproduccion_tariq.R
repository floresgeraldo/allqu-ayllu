# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
app <- shiny::shinyAppDir(".")
leer_xml <- function(ruta) {
  conexion <- unz(ruta, "word/document.xml", open = "rt")
  on.exit(close(conexion))
  readLines(conexion, warn = FALSE)
}
shiny::testServer(app$serverFuncSource(), {
  carpeta <- tempfile("tariq_")
  dir.create(carpeta)
  d <- data.frame(puntaje = c(4, 8, 9), grupo = c("A", "B", "C"))
  f <- file.path(carpeta, "ejemplo.xlsx")
  openxlsx::write.xlsx(d, f)
  session$setInputs(`tariq-archivo` = list(name = "ejemplo.xlsx", datapath = f, size = file.info(f)$size))
  session$setInputs(`tariq-procesar` = 1L, `tariq-nombre_proyecto` = "Ejemplo")
  session$setInputs(`tariq-confirmar` = TRUE)
  stopifnot(length(replicas()) == 1L)
  p <- session$getOutput("tariq-descargar_allqu")
  doc <- session$getOutput("tariq-tariq_word")
  imagen <- session$getOutput("tariq-tariq_png")
  conversion <- session$getOutput("tariq-reproducir_conversion")
  session$setInputs(`tariq-allqu_exportar` = list(name = "ejemplo.allqu", datapath = p))
  lectores <- environment(app$serverFuncSource())$tariq
  escenario <- c("conversion", "csv", "xlsx", "sav", "dta", "rds", "xpt")
  for (modo in escenario) {
    if (modo != "conversion") {
      session$setInputs(`tariq-formato_exportacion` = modo)
      exportacion <- session$getOutput("tariq-reproducir_exportacion")
      antes <- length(replicas())
      exportado_app <- session$getOutput("tariq-descargar_exportacion")
      stopifnot(length(replicas()) == antes + 1L)
      doc_exportado <- session$getOutput("tariq-tariq_exportacion_word")
      png_exportado <- session$getOutput("tariq-tariq_exportacion_png")
    }
    dir <- file.path(carpeta, modo); dir.create(dir)
    unzip(if (modo == "conversion") conversion else exportacion, exdir = dir)
    anterior <- setwd(dir)
    tryCatch({
      ref <- readRDS("referencia.rds")
      fuente <- if (modo == "conversion") f else p
      stopifnot(ref$original, tools::md5sum(fuente)[[1]] == tools::md5sum(ref$archivo)[[1]])
      salida <- system2(file.path(R.home("bin"), "exec", "R"),
                        c("--vanilla", "--slave", "-f", "analisis.R"), stdout = TRUE, stderr = TRUE)
      if (!is.null(attr(salida, "status"))) cat(salida, sep = "\n")
      stopifnot(is.null(attr(salida, "status")), any(grepl("✔ coincide", salida, fixed = TRUE)))
      if (modo == "conversion") {
        stopifnot(identical(leer_xml(doc), leer_xml("resultados/tabla.docx")),
                  identical(dim(png::readPNG(imagen)), dim(png::readPNG("resultados/figura.png"))))
        stopifnot(identical(readRDS(p)$datos_activos, readRDS("resultados/proyecto.allqu")$datos_activos))
      } else {
        stopifnot(identical(leer_xml(doc_exportado), leer_xml("resultados/tabla.docx")),
                  identical(dim(png::readPNG(png_exportado)), dim(png::readPNG("resultados/figura.png"))),
                  file.exists(file.path("resultados", paste0("base.", modo))))
        nombre <- paste0("base.", modo)
        contenido <- function(path) {
          lectores$leer_archivo_universal(path, nombre, permitir_r = TRUE)$tablas[[1]]
        }
        stopifnot(isTRUE(all.equal(contenido(exportado_app), contenido(file.path("resultados", nombre)),
                                  tolerance = 1e-10)))
      }
      cat("Tariq", modo, "- ✔ coincide\n")
    }, finally = setwd(anterior))
  }
  unlink(carpeta, recursive = TRUE)
})
