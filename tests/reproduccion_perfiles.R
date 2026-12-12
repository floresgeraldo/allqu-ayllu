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

probar_perfiles <- function(tipo) {
  carpeta <- tempfile("longitudinal_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  set.seed(2191)
  n <- if (tipo == "estandarizado") 2200L else 160L
  clase <- rep(0:1, each = n / 2)
  datos <- data.frame(x = 3 * clase + rnorm(n, sd = .5),
                      y = 4 * clase + rnorm(n, sd = .8))
  archivo <- file.path(carpeta, "tesis.xlsx")
  openxlsx::write.xlsx(datos, archivo)
  datos <- read_allqucha_data(archivo, basename(archivo))
  fuente <- list(nombre = basename(archivo), ruta = archivo, pasos = list())
  shiny::testServer(apps$hatun$env$mod_perfiles_server, args = list(
    datos = shiny::reactive(datos),
    archivo_fuente = shiny::reactive(fuente)
  ), {
    registro_prueba <- allqu_conectar_registro_r(session$rootScope())
    session$setInputs(indicadores = c("x", "y"), min_k = 2L, max_k = if (n > 2000L) 2L else 3L,
                      estandarizar = tipo == "estandarizado")
    session$setInputs(ejecutar = 1L)
    stopifnot(length(registro_prueba()) == 1L)
    stopifnot(!is.null(resultado()$mejor_k))
    huella <- allqu_huella_grafica(list(grafico_obj(), grafico_bic_obj()))
    doc <- output$exportar_word
    imagen <- output$exportar_png
    qq <- output$bic_png
    zip <- output$descargar_paquete_r
    unzip(zip, exdir = carpeta)
    anterior <- setwd(carpeta)
    tryCatch({
      ref <- readRDS("referencia.rds")
      stopifnot(ref$original, tools::md5sum(archivo)[[1]] == tools::md5sum(ref$archivo)[[1]])
      guion <- allqu_guion_prueba_grafica("list(hatun_figura_perfiles(r), hatun_bic_perfiles(r))", raiz_prueba)
      salida <- system2(file.path(R.home("bin"), "exec", "R"),
                        c("--vanilla", "--slave", "-f", guion), stdout = TRUE, stderr = TRUE)
      if (!is.null(attr(salida, "status"))) cat(salida, sep = "\n")
      stopifnot(is.null(attr(salida, "status")), any(grepl("✔ coincide", salida, fixed = TRUE)))
      allqu_comprobar_huella(huella)
      stopifnot(identical(leer_xml(doc), leer_xml("resultados/tabla.docx")))
      a <- png::readPNG(imagen)
      b <- png::readPNG("resultados/figura.png")
      stopifnot(identical(dim(a), dim(b)), identical(dim(png::readPNG(qq)), dim(png::readPNG("resultados/bic.png"))))
      cat(tipo,
          "- ✔ coincide; PNG píxel a píxel:", identical(a, b), "\n")
    }, finally = setwd(anterior))
  })
}

for (tipo in c("original", "estandarizado")) probar_perfiles(tipo)
