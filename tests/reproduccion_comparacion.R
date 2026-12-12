# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Desde la raíz de la suite.
raiz_prueba <- getwd()
source("tests/huella_grafica.R")
invisible(lapply(list.files("R", full.names = TRUE), source))
source("app.R")
leer_xml <- function(ruta) {
  conexion <- unz(ruta, "word/document.xml", open = "rt")
  on.exit(close(conexion))
  readLines(conexion, warn = FALSE)
}
probar_comparacion <- function(diseno, pruebas, n_grupos = 2L, n_medidas = 2L) {
  set.seed(5781)
  grupo <- rep(LETTERS[seq_len(n_grupos)], each = 15)
  puntaje <- 10 * match(grupo, LETTERS) + rnorm(length(grupo))
  datos <- data.frame(grupo = grupo, puntaje = puntaje, m1 = puntaje,
                      m2 = puntaje * 1.5 + rnorm(length(grupo)),
                      m3 = puntaje * 2 + rnorm(length(grupo)))
  carpeta <- tempfile("comparaciones_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  archivo <- file.path(carpeta, "tesis.xlsx")
  openxlsx::write.xlsx(datos, archivo)
  fuente <- list(nombre = basename(archivo), ruta = archivo, pasos = list())
  shiny::testServer(apps$allqu$env$mod_comparaciones_server, args = list(
    datos_compartidos = shiny::reactive(datos), nombres_reportes = NULL,
    archivo_fuente = shiny::reactive(fuente)
  ), {
    registro_prueba <- allqu_conectar_registro_r(session$rootScope())
    session$setInputs(tipo_comparacion = diseno, resultado = "puntaje", grupo = "grupo",
                      grupo_mixto = "grupo", mediciones = paste0("m", seq_len(n_medidas)))
    session$setInputs(analizar = 1L)
    stopifnot(length(registro_prueba()) == 1L)
    stopifnot(!is.null(resultado()))
    for (prueba in pruebas) {
      session$setInputs(prueba_elegida = prueba)
      stopifnot(identical(prueba_actual(), prueba))
      huella <- allqu_huella_grafica(list(grafico_obj()))
      doc <- output$exportar_word
      diagnostico <- output$descargar_detalle_supuestos
      imagen <- output$exportar_png
      zip <- output$descargar_paquete_r
      dir <- file.path(carpeta, prueba)
      dir.create(dir)
      unzip(zip, exdir = dir)
      anterior <- setwd(dir)
      tryCatch({
        ref <- readRDS("referencia.rds")
        stopifnot(ref$original, tools::md5sum(archivo)[[1]] == tools::md5sum(ref$archivo)[[1]])
        if (prueba %in% c("anova", "welch_anova", "kruskal", "anova_rm", "friedman", "anova_mixta")) {
          stopifnot(nrow(ref$estadisticos$posthoc) > 0L)
        }
        guion <- allqu_guion_prueba_grafica("list(allqu_figura_comparacion(r))", raiz_prueba)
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
        cat(prueba, "- ✔ coincide; PNG píxel a píxel:", identical(a, b), "\n")
      }, finally = setwd(anterior))
    }
  })
}
probar_comparacion("independientes", c("student", "welch", "mann"))
probar_comparacion("independientes", c("anova", "welch_anova", "kruskal"), 3L)
probar_comparacion("relacionadas", c("t_pareada", "wilcoxon"))
probar_comparacion("relacionadas", c("anova_rm", "friedman"), n_medidas = 3L)
probar_comparacion("mixto", "anova_mixta", n_medidas = 3L)
