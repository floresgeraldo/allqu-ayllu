# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Desde la raíz de la suite, en un proceso de R sin perfiles de usuario.
raiz_prueba <- getwd()
source("tests/huella_grafica.R")
invisible(lapply(list.files("R", full.names = TRUE), source))
source("app.R")
scratch <- tempfile("normalidad_")
dir.create(scratch)
datos <- data.frame(puntaje = c(1:11, NA_real_),
                    categoria = rep(c("Bajo", "Alto", NA_character_), 4),
                    grupo = rep(c("G1", "G2"), each = 6))
# Mantener los niveles de texto que espera el importador de Excel.
archivo <- file.path(scratch, "tesis.xlsx")
openxlsx::write.xlsx(datos, archivo)
fuente <- list(nombre = basename(archivo), ruta = archivo, pasos = list())
modulo <- apps$allqu$env$mod_normalidad_server
leer_xml <- function(ruta) {
  conexion <- unz(ruta, "word/document.xml", open = "rt")
  on.exit(close(conexion))
  readLines(conexion, warn = FALSE)
}
for (variable in "puntaje") {
  for (grupo in c("", "grupo")) {
    shiny::testServer(modulo, args = list(datos_compartidos = shiny::reactive(datos),
      nombres_reportes = NULL, archivo_fuente = shiny::reactive(fuente)), {
      registro_prueba <- allqu_conectar_registro_r(session$rootScope())
      session$setInputs(variable = variable, grupo = grupo)
      session$setInputs(analizar = 1L)
      stopifnot(length(registro_prueba()) == 1L)
      huella <- allqu_huella_grafica(list(histograma_obj(), qqplot_obj()))
      doc <- output$exportar_word
      diagnostico <- output$descargar_detalle_supuestos
      png <- output$exportar_histograma_png
      caja <- output$exportar_qq_png
      descarga <- output$descargar_paquete_r
      dir <- tempfile(tmpdir = scratch)
      dir.create(dir)
      unzip(descarga, exdir = dir)
      anterior <- setwd(dir)
      tryCatch({
        ref <- readRDS("referencia.rds")
        stopifnot(ref$original, tools::md5sum(archivo)[[1]] == tools::md5sum(ref$archivo)[[1]])
        guion <- allqu_guion_prueba_grafica("list(allqu_histograma_normalidad(r), allqu_qq_normalidad(r))", raiz_prueba)
        salida <- system2(file.path(R.home("bin"), "exec", "R"),
                          c("--vanilla", "--slave", "-f", guion), stdout = TRUE, stderr = TRUE)
        if (!is.null(attr(salida, "status"))) cat(salida, sep = "\n")
        stopifnot(is.null(attr(salida, "status")), any(grepl("✔ coincide", salida, fixed = TRUE)))
        allqu_comprobar_huella(huella)
        stopifnot(identical(leer_xml(doc), leer_xml("resultados/tabla.docx")),
                  identical(leer_xml(diagnostico), leer_xml("resultados/diagnostico.docx")))
        comparar_png <- function(a, b) {
          x <- png::readPNG(a)
          y <- png::readPNG(b)
          stopifnot(identical(dim(x), dim(y)))
          identical(x, y)
        }
        identicos <- comparar_png(png, "resultados/histograma.png")
        if (!is.null(caja)) identicos <- comparar_png(caja, "resultados/qq.png") && identicos
        cat(variable, if (nzchar(grupo)) "agrupado" else "general",
            "- ✔ coincide; PNG píxel a píxel:", identicos, "\n")
      }, finally = setwd(anterior))
    })
  }
}
unlink(scratch, recursive = TRUE)
