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

probar_longitudinal <- function(tipo) {
  carpeta <- tempfile("longitudinal_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  set.seed(2191)
  datos <- expand.grid(tiempo = 0:3, id = seq_len(25))
  datos$grupo <- ifelse(datos$id %% 2, "A", "B")
  datos$puntaje <- 18 + rnorm(25)[datos$id] +
    (0.6 + rnorm(25, sd = .3)[datos$id]) * datos$tiempo +
    .4 * (datos$grupo == "B") * datos$tiempo + rnorm(nrow(datos), sd = .45)
  archivo <- file.path(carpeta, "tesis.xlsx")
  openxlsx::write.xlsx(datos, archivo)
  datos <- read_allqucha_data(archivo, basename(archivo))
  fuente <- list(nombre = basename(archivo), ruta = archivo, pasos = list())
  shiny::testServer(apps$hatun$env$mod_longitudinal_server, args = list(
    datos = shiny::reactive(datos),
    archivo_fuente = shiny::reactive(fuente)
  ), {
    registro_prueba <- allqu_conectar_registro_r(session$rootScope())
    session$setInputs(id = "id", tiempo = "tiempo", resultado = "puntaje",
                      grupo = if (tipo == "continuo") "grupo" else "", forma_tiempo = tipo,
                      pendiente = tipo == "continuo")
    session$setInputs(ejecutar = 1L)
    stopifnot(length(registro_prueba()) == 1L)
    r <- resultado()
    stopifnot(identical(r$tiempo_num, tipo == "continuo"))
    huella <- allqu_huella_grafica(list(grafico_obj(), apps$hatun$env$hatun_qq_longitudinal(r)))
    doc <- output$exportar_word
    imagen <- output$exportar_png
    qq <- output$qq_png
    zip <- output$descargar_paquete_r
    unzip(zip, exdir = carpeta)
    anterior <- setwd(carpeta)
    tryCatch({
      ref <- readRDS("referencia.rds")
      stopifnot(ref$original, tools::md5sum(archivo)[[1]] == tools::md5sum(ref$archivo)[[1]])
      guion <- allqu_guion_prueba_grafica("list(hatun_figura_longitudinal(r, cfg), hatun_qq_longitudinal(r))", raiz_prueba)
      salida <- system2(file.path(R.home("bin"), "exec", "R"),
                        c("--vanilla", "--slave", "-f", guion), stdout = TRUE, stderr = TRUE)
      if (!is.null(attr(salida, "status"))) cat(salida, sep = "\n")
      stopifnot(is.null(attr(salida, "status")), any(grepl("✔ coincide", salida, fixed = TRUE)))
      allqu_comprobar_huella(huella)
      stopifnot(identical(leer_xml(doc), leer_xml("resultados/tabla.docx")))
      a <- png::readPNG(imagen)
      b <- png::readPNG("resultados/figura.png")
      stopifnot(identical(dim(a), dim(b)), identical(dim(png::readPNG(qq)), dim(png::readPNG("resultados/qq.png"))))
      cat(tipo,
          "- ✔ coincide; PNG píxel a píxel:", identical(a, b), "\n")
    }, finally = setwd(anterior))
  })
}

for (tipo in c("continuo", "momentos")) probar_longitudinal(tipo)
