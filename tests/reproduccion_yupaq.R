# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Desde la raíz de la suite.
raiz_prueba <- getwd()
source("tests/huella_grafica.R")
leer_xml <- function(ruta) {
  conexion <- unz(ruta, "word/document.xml", open = "rt")
  on.exit(close(conexion))
  readLines(conexion, warn = FALSE)
}

probar_yupaq <- function(ordinal = FALSE) {
  carpeta <- tempfile("yupaq_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  set.seed(431)
  n <- 360L
  f1 <- rnorm(n)
  f2 <- .35 * f1 + rnorm(n)
  d <- as.data.frame(lapply(rep(list(f1, f2), each = 4), function(f) .75 * f + rnorm(n, sd = .6)))
  names(d) <- paste0("item", 1:8)
  items <- names(d)
  if (ordinal) d[] <- lapply(d, function(x) as.numeric(cut(x, c(-Inf, -.6, 0, .6, Inf))))
  d$grupo <- rep(c("A", "B"), each = n / 2)
  archivo <- file.path(carpeta, "items.xlsx")
  openxlsx::write.xlsx(d, archivo)
  d <- as.data.frame(readxl::read_excel(archivo))
  met <- data.frame(Variable = items, Representa = "Ítem", Constructo = "Instrumento",
                    Dimension = rep(c("Dimensión A", "Dimensión B"), each = 4),
                    Tipo = if (ordinal) "Ordinal" else "Numérica continua")
  app <- shiny::shinyAppDir(".")
  funciones <- environment(app$serverFuncSource())$apps$yupaq$env
  shiny::testServer(app$serverFuncSource(), {
    shared$datos_activos <- d
    shared$metadatos_variables <- met
    shared$archivo_fuente_r <- list(nombre = basename(archivo), ruta = archivo, pasos = list())
    session$flushReact()
    session$setInputs(`yupaq-instrumento_afe` = "Instrumento", `yupaq-items_afe` = items,
                      `yupaq-n_factores` = 2L, `yupaq-rotacion` = "oblimin",
                      `yupaq-instrumento_afc` = "Instrumento", `yupaq-instrumento_conf` = "Instrumento",
                      `yupaq-grupo_invar` = "grupo", `yupaq-escala_diag` = "Dimensión A")
    if (!ordinal) {
      session$setInputs(`yupaq-analisis_paralelo` = 1L)
      session$setInputs(`yupaq-calcular_afe` = 1L)
      session$setInputs(`yupaq-calcular_conf` = 1L)
    }
    session$setInputs(`yupaq-calcular_afc` = 1L)
    session$setInputs(`yupaq-calcular_validez_cd` = 1L)
    session$setInputs(`yupaq-calcular_invar` = 1L)
    sufijos <- c(paralelo = "afe_paralelo", afe = "afe_cargas", afc = "afc",
                 conf = "conf", validez = "validez", invar = "invar")
    tipos <- if (ordinal) c("afc", "validez", "invar") else names(sufijos)
    registrados <- vapply(replicas(), `[[`, character(1), "nombre")
    stopifnot(all(paste0("Yupaq_", tipos) %in% registrados))
    for (tipo in tipos) {
      zip <- session$getOutput(paste0("yupaq-bundle_r_", tipo))
      doc <- session$getOutput(paste0("yupaq-exportar_", tipo, "_word"))
      png <- session$getOutput(paste0("yupaq-png_", sufijos[[tipo]]))
      estado <- shared$yupaq_state
      par <- Filter(function(x) identical(x$nombre, "Yupaq_paralelo"), replicas())
      figura <- switch(tipo,
        paralelo = funciones$yupaq_figura_paralelo(par[[1]]$referencia$estadisticos),
        afe = funciones$yupaq_figura_afe(estado$res_afe),
        afc = funciones$yupaq_figura_afc(estado$res_afc),
        conf = funciones$yupaq_figura_conf(estado$res_conf, "Dimensión A"),
        validez = funciones$yupaq_figura_validez(estado$res_validez_cd),
        invar = funciones$yupaq_figura_invar(estado$res_invar)
      )
      huella <- allqu_huella_grafica(list(figura))
      dir <- file.path(carpeta, tipo)
      dir.create(dir)
      unzip(zip, exdir = dir)
      anterior <- setwd(dir)
      tryCatch({
        ref <- readRDS("referencia.rds")
        stopifnot(ref$original, tools::md5sum(archivo)[[1]] == tools::md5sum(ref$archivo)[[1]])
        objeto <- switch(tipo, paralelo = "yupaq_figura_paralelo(r)", afe = "yupaq_figura_afe(r)",
                         afc = "yupaq_figura_afc(r)", conf = "yupaq_figura_conf(r, cfg$escala)",
                         validez = "yupaq_figura_validez(r)", invar = "yupaq_figura_invar(r)")
        guion <- allqu_guion_prueba_grafica(paste0("list(", objeto, ")"), raiz_prueba)
        salida <- system2(file.path(R.home("bin"), "exec", "R"),
                          c("--vanilla", "--slave", "-f", guion), stdout = TRUE, stderr = TRUE)
        if (!is.null(attr(salida, "status"))) cat(salida, sep = "\n")
        stopifnot(is.null(attr(salida, "status")), any(grepl("✔ coincide", salida, fixed = TRUE)))
        stopifnot(identical(leer_xml(doc), leer_xml("resultados/tabla.docx")))
        allqu_comprobar_huella(huella)
        a <- png::readPNG(png)
        b <- png::readPNG("resultados/figura.png")
        stopifnot(identical(dim(a), dim(b)))
        cat(tipo, if (ordinal) "ordinal" else "continuo",
            "- ✔ coincide; PNG píxel a píxel:", identical(a, b), "\n")
      }, finally = setwd(anterior))
    }
  })
}
probar_yupaq()
probar_yupaq(ordinal = TRUE)
