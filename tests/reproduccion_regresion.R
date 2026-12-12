# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Desde la raíz de la suite, con las dependencias de renv ya disponibles.
raiz_prueba <- getwd()
source("tests/huella_grafica.R")
invisible(lapply(list.files("R", full.names = TRUE), source))
source("app.R")

leer_xml <- function(ruta) {
  conexion <- unz(ruta, "word/document.xml", open = "rt")
  on.exit(close(conexion))
  readLines(conexion, warn = FALSE)
}

probar_regresion <- function(tipo) {
  carpeta <- tempfile("regresion_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  set.seed(2190)
  n <- 180L
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  continuo <- 0.6 * x1 + 0.3 * x2 + rnorm(n)
  y <- switch(tipo, lineal = continuo, logistica = ifelse(continuo > 0, "Sí", "No"),
              ordinal = as.character(cut(continuo, c(-Inf, -.4, .4, Inf), labels = c("Bajo", "Medio", "Alto"))),
              multinomial = ifelse(continuo > .4, "A", ifelse(x2 > 0, "B", "C")))
  datos <- data.frame(y = y, x1 = x1, x2 = x2)
  archivo <- file.path(carpeta, "tesis.xlsx")
  openxlsx::write.xlsx(datos, archivo)
  datos <- read_allqucha_data(archivo, basename(archivo))
  fuente <- list(nombre = basename(archivo), ruta = archivo, pasos = list())
  shiny::testServer(apps$allqu$env$mod_regresion_server, args = list(
    datos_compartidos = shiny::reactive(datos), nombres_reportes = NULL,
    archivo_fuente = shiny::reactive(fuente)
  ), {
    registro_prueba <- allqu_conectar_registro_r(session$rootScope())
    session$setInputs(modelo = tipo, y = "y", x = c("x1", "x2"), evento_logistico = "Sí",
                      orden_ordinal = c("Bajo", "Medio", "Alto"), confirmar_orden_ordinal = TRUE,
                      referencia_multinomial = "C")
    session$setInputs(analizar = 1L)
    stopifnot(length(registro_prueba()) == 1L)
    r <- resultado()
    stopifnot(identical(r$tipo, tipo))
    huella <- allqu_huella_grafica(list(grafico_obj()))
    doc <- output$exportar_word
    diagnostico <- output$descargar_detalle_supuestos
    imagen <- output$exportar_png
    zip <- output$descargar_paquete_r
    unzip(zip, exdir = carpeta)
    anterior <- setwd(carpeta)
    tryCatch({
      ref <- readRDS("referencia.rds")
      stopifnot(ref$original, tools::md5sum(archivo)[[1]] == tools::md5sum(ref$archivo)[[1]])
      guion <- allqu_guion_prueba_grafica("list(allqu_figura_regresion(r))", raiz_prueba)
      salida <- system2(file.path(R.home("bin"), "exec", "R"),
                        c("--vanilla", "--slave", "-f", guion), stdout = TRUE, stderr = TRUE)
      if (!is.null(attr(salida, "status"))) cat(salida, sep = "\n")
      stopifnot(is.null(attr(salida, "status")), any(grepl("✔ coincide", salida, fixed = TRUE)))
      allqu_comprobar_huella(huella)
      stopifnot(identical(leer_xml(doc), leer_xml("resultados/tabla.docx")))
      stopifnot(identical(leer_xml(diagnostico), leer_xml("resultados/diagnostico.docx")))
      a <- png::readPNG(imagen)
      b <- png::readPNG("resultados/figura.png")
      stopifnot(identical(dim(a), dim(b)))
      cat(tipo,
          "- ✔ coincide; PNG píxel a píxel:", identical(a, b), "\n")
    }, finally = setwd(anterior))
  })
}

for (tipo in c("lineal", "logistica", "ordinal", "multinomial")) probar_regresion(tipo)
