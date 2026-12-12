# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Ejecutar desde la raíz de la suite en un proceso de R sin perfiles de usuario.
raiz_prueba <- getwd()
source("tests/huella_grafica.R")
invisible(lapply(list.files("R", full.names = TRUE), source))
source("app.R")

probar_correlacion <- function(metodo, formato = "xlsx", modo = "dos") {
  set.seed(127)
  datos <- data.frame(autoeficacia = round(rnorm(60, 50, 10), 1))
  datos$comprension <- round(45 + .65 * datos$autoeficacia + rnorm(60, 0, 9), 1)
  datos$autoeficacia_dimension <- datos$autoeficacia + rnorm(nrow(datos))
  datos$comprension_dimension <- datos$comprension + rnorm(nrow(datos))
  metadata <- data.frame(
    Variable = names(datos), Tipo = "Numérica continua",
    Constructo = rep(c("Autoeficacia", "Comprensión"), 2),
    Representa = rep(c("Constructo/puntaje", "Dimensión/puntaje"), each = 2),
    Dimension = rep(c("", "Dimensión"), each = 2)
  )
  original <- datos
  original$comprension[c(3, 20)] <- -99
  pasos <- list(list(accion = "limpieza", descripcion = "Recodificar -99 como perdido.",
                     codigos = "-99", vacias = FALSE, umbral = NULL, duplicados = FALSE))
  carpeta <- tempfile("prueba_correlacion_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  archivo <- if (!is.null(formato)) file.path(carpeta, paste0("tesis.", formato))
  if (!is.null(archivo)) {
    switch(formato, xlsx = openxlsx::write.xlsx(original, archivo),
           csv = utils::write.csv(original, archivo, row.names = FALSE),
           sav = haven::write_sav(original, archivo))
    original <- read_allqucha_data(archivo, basename(archivo))
  }
  datos <- allqu_aplicar_preparacion(original, pasos)
  fuente <- if (!is.null(archivo)) list(nombre = basename(archivo), ruta = archivo, pasos = pasos)
  app_correlacion <- apps$allqu$env$mod_correlaciones_server
  shiny::testServer(app_correlacion, args = list(
    datos_compartidos = shiny::reactive(datos), nombres_reportes = NULL,
    archivo_fuente = shiny::reactive(fuente), metadatos_variables = shiny::reactive(metadata)
  ), {
    registro_prueba <- allqu_conectar_registro_r(session$rootScope())
    session$setInputs(modo = modo, x = "autoeficacia", y = "comprension",
                      variables = names(datos), constructos = c("Autoeficacia", "Comprensión"),
                      nivel_estructurado = "ambos", estrategia_manual = metodo)
    session$setInputs(analizar = 1L)
    stopifnot(length(registro_prueba()) == 1L)
    stopifnot(resultado()$n == 58L, resultado()$excluidos == 2L)
    huella <- allqu_huella_grafica(list(grafico_obj()))
    doc <- output$exportar_word
    diagnostico <- output$descargar_detalle_supuestos
    figura <- output$exportar_png
    zip <- output$descargar_paquete_r
    utils::unzip(zip, exdir = carpeta)
    anterior <- setwd(carpeta)
    tryCatch({
      referencia <- readRDS("referencia.rds")
      stopifnot(identical(referencia$original, !is.null(formato)), file.exists("Correlacion.Rproj"),
                file.exists("instalar.R"), file.exists("renv.lock"))
      if (!is.null(formato)) {
        stopifnot(tools::md5sum(archivo)[[1]] == tools::md5sum(referencia$archivo)[[1]])
      }
      # Usa exactamente la instalación que está ejecutando este archivo.
      guion <- allqu_guion_prueba_grafica("list(allqu_figura_correlaciones(r, referencia$ecuacion))", raiz_prueba)
      salida <- system2(file.path(R.home("bin"), "exec", "R"),
                        c("--vanilla", "--slave", "-f", guion),
                        stdout = TRUE, stderr = TRUE)
      stopifnot(is.null(attr(salida, "status")), any(grepl("✔ coincide", salida, fixed = TRUE)))
      allqu_comprobar_huella(huella)
      xml_tabla <- function(ruta) {
        conexion <- unz(ruta, "word/document.xml", open = "rt")
        on.exit(close(conexion))
        readLines(conexion, warn = FALSE)
      }
      stopifnot(identical(xml_tabla(doc), xml_tabla("resultados/tabla.docx")))
      stopifnot(identical(xml_tabla(diagnostico), xml_tabla("resultados/diagnostico.docx")))
      dimensiones <- function(ruta) {
        encabezado <- readBin(ruta, "raw", 24)
        stopifnot(identical(as.integer(encabezado[1:8]), c(137L, 80L, 78L, 71L, 13L, 10L, 26L, 10L)))
        readBin(encabezado[17:24], "integer", 2L, size = 4L, endian = "big")
      }
      stopifnot(identical(dimensiones(figura), dimensiones("resultados/figura.png")))
      cat("Réplica:", modo, metodo, "n =", referencia$estadisticos[["n"]],
          "coeficiente =", referencia$estadisticos[["coeficiente"]],
          "p =", referencia$estadisticos[["p"]], "\n")
    }, finally = setwd(anterior))
  })
}

probar_correlacion("pearson")
probar_correlacion("spearman", formato = NULL)
probar_correlacion("pearson", formato = "csv")
probar_correlacion("spearman", formato = "sav")
probar_correlacion("pearson", modo = "matriz")
probar_correlacion("spearman", modo = "estructurada")

# Verifica que la traza salga realmente del importador y de los controles de Allqucha.
app <- shiny::shinyAppDir(".")
shiny::testServer(app$serverFuncSource(), {
  temporal <- tempfile(fileext = ".xlsx")
  base <- data.frame(x = 1:10, y = c(10, 20, 25, -99, 60, 70, 75, 90, 92, 99))
  openxlsx::write.xlsx(base, temporal)
  session$setInputs(`allqucha-archivo` = list(
    name = "datos.xlsx", datapath = temporal, size = file.info(temporal)$size
  ))
  session$setInputs(`allqucha-missing_codes` = "-99", `allqucha-apply_clean` = 1L)
  stopifnot(length(shared$archivo_fuente_r$pasos) == 1L)
  stopifnot(is.na(shared$datos_activos$y[4L]))
  session$setInputs(`allqu-correlaciones-modo` = "dos", `allqu-correlaciones-x` = "x",
                    `allqu-correlaciones-y` = "y", `allqu-correlaciones-estrategia_manual` = "pearson")
  session$setInputs(`allqu-correlaciones-analizar` = 1L)
  descarga <- session$getOutput("allqu-correlaciones-descargar_paquete_r")
  carpeta <- tempfile("traza_")
  dir.create(carpeta)
  unzip(descarga, exdir = carpeta)
  referencia <- readRDS(file.path(carpeta, "referencia.rds"))
  stopifnot(referencia$original, length(referencia$pasos) == 1L, referencia$estadisticos[["n"]] == 9L)
  unlink(c(carpeta, temporal), recursive = TRUE)
})
