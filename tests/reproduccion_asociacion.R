# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Desde la raíz de la suite, con las dependencias de renv ya disponibles.
invisible(lapply(list.files("R", full.names = TRUE), source))
source("app.R")

leer_xml <- function(ruta) {
  conexion <- unz(ruta, "word/document.xml", open = "rt")
  on.exit(close(conexion))
  readLines(conexion, warn = FALSE)
}

probar_asociacion <- function(recuentos, fisher, simulado = FALSE) {
  carpeta <- tempfile("asociacion_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  cruces <- expand.grid(filas = letters[seq_len(nrow(recuentos))],
                        columnas = LETTERS[seq_len(ncol(recuentos))], stringsAsFactors = FALSE)
  datos <- cruces[rep(seq_len(nrow(cruces)), as.vector(recuentos)), , drop = FALSE]
  rownames(datos) <- NULL
  archivo <- file.path(carpeta, "tesis.xlsx")
  openxlsx::write.xlsx(datos, archivo)
  fuente <- list(nombre = basename(archivo), ruta = archivo, pasos = list())
  shiny::testServer(apps$allqu$env$mod_asociaciones_server, args = list(
    datos_compartidos = shiny::reactive(datos), nombres_reportes = NULL,
    archivo_fuente = shiny::reactive(fuente)
  ), {
    registro_prueba <- allqu_conectar_registro_r(session$rootScope())
    session$setInputs(filas = "filas", columnas = "columnas")
    session$setInputs(analizar = 1L)
    stopifnot(length(registro_prueba()) == 1L)
    r <- resultado()
    stopifnot(identical(r$usar_fisher, fisher), identical(!is.null(r$fisher), fisher))
    if (simulado) stopifnot(grepl("simulated", r$fisher$method))
    doc <- output$exportar_word
    imagen <- output$exportar_png
    zip <- output$descargar_paquete_r
    unzip(zip, exdir = carpeta)
    anterior <- setwd(carpeta)
    tryCatch({
      ref <- readRDS("referencia.rds")
      stopifnot(ref$original, tools::md5sum(archivo)[[1]] == tools::md5sum(ref$archivo)[[1]])
      salida <- system2(file.path(R.home("bin"), "exec", "R"),
                        c("--vanilla", "--slave", "-f", "analisis.R"), stdout = TRUE, stderr = TRUE)
      if (!is.null(attr(salida, "status"))) cat(salida, sep = "\n")
      stopifnot(is.null(attr(salida, "status")), any(grepl("✔ coincide", salida, fixed = TRUE)))
      stopifnot(identical(leer_xml(doc), leer_xml("resultados/tabla.docx")))
      a <- png::readPNG(imagen)
      b <- png::readPNG("resultados/mosaico.png")
      stopifnot(identical(dim(a), dim(b)))
      cat(if (simulado) "Fisher Monte Carlo" else if (fisher) "Fisher exacto" else "Chi-cuadrado",
          "- ✔ coincide; PNG píxel a píxel:", identical(a, b), "\n")
    }, finally = setwd(anterior))
  })
}

probar_asociacion(matrix(c(15, 20, 12, 24), nrow = 2), FALSE)
probar_asociacion(matrix(c(1, 15, 0, 20), nrow = 2), TRUE)
probar_asociacion(matrix(c(1, 18, 0, 15, 0, 12), nrow = 2), TRUE, TRUE)
