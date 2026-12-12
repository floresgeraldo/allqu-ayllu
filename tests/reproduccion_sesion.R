# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
app <- shiny::shinyAppDir(".")
shiny::testServer(app$serverFuncSource(), {
  carpeta <- tempfile("allqu_sesion_")
  dir.create(carpeta)
  set.seed(72)
  id <- rep(seq_len(25), each = 4)
  tiempo <- rep(0:3, times = 25)
  x <- rnorm(length(id))
  y <- .7 * tiempo + rnorm(25)[id] + rnorm(length(id), sd = .65)
  d <- data.frame(x = x, y = y, id = id, tiempo = tiempo)
  d$y[2] <- -99
  archivo <- file.path(carpeta, "tesis.xlsx")
  openxlsx::write.xlsx(d, archivo)
  session$setInputs(`allqucha-archivo` = list(name = "tesis.xlsx", datapath = archivo, size = file.info(archivo)$size))
  session$setInputs(`allqucha-missing_codes` = "-99", `allqucha-apply_clean` = 1L)
  session$setInputs(`allqu-descriptivos-variable` = "y", `allqu-descriptivos-grupo` = "")
  session$setInputs(`allqu-descriptivos-analizar` = 1L)
  session$setInputs(`allqu-correlaciones-modo` = "dos", `allqu-correlaciones-x` = "x",
                    `allqu-correlaciones-y` = "y", `allqu-correlaciones-estrategia_manual` = "pearson")
  session$setInputs(`allqu-correlaciones-analizar` = 1L)
  session$setInputs(`hatun-longitudinal-id` = "id", `hatun-longitudinal-tiempo` = "tiempo",
                    `hatun-longitudinal-resultado` = "y", `hatun-longitudinal-grupo` = "",
                    `hatun-longitudinal-forma_tiempo` = "continuo", `hatun-longitudinal-pendiente` = FALSE)
  session$setInputs(`hatun-longitudinal-ejecutar` = 1L)
  stopifnot(file.exists(session$getOutput("hatun-longitudinal-descargar_paquete_r")))
  zip <- session$getOutput("suite_reproducir_sesion")
  dir <- file.path(carpeta, "sesion"); dir.create(dir)
  unzip(zip, exdir = dir)
  anterior <- setwd(dir)
  tryCatch({
    orden <- readLines("orden.txt")
    stopifnot(identical(basename(orden), c("01_Descriptivos", "02_Correlacion", "03_Longitudinal")))
    stopifnot(length(list.files("fuentes")) == 1L)
    stopifnot(length(list.files(".", "\\.Rproj$", recursive = TRUE)) == 1L)
    stopifnot(tools::md5sum(archivo)[[1]] == tools::md5sum(list.files("fuentes", full.names = TRUE))[[1]])
    salida <- system2(file.path(R.home("bin"), "exec", "R"),
                      c("--vanilla", "--slave", "-f", "analisis.R"), stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(salida, "status"))) cat(salida, sep = "\n")
    stopifnot(is.null(attr(salida, "status")), sum(grepl("✔ coincide", salida, fixed = TRUE)) == 3L,
              sum(grepl("Se reutiliza la base", salida, fixed = TRUE)) == 2L,
              sum(grepl("Aplicar códigos perdidos", salida, fixed = TRUE)) == 1L)
    stopifnot(all(file.exists(file.path("resultados", basename(orden), "tabla.docx"))))
    cat("Sesión: tres análisis de Allqu y Hatun en orden, una sola fuente y una sola preparación. ✔ coincide\n")
  }, finally = setwd(anterior))
  unlink(carpeta, recursive = TRUE)
})
