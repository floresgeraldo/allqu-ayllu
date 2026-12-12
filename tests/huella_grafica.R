# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
allqu_huella_grafica <- function(figuras) {
  lapply(figuras, function(figura) {
    if (is.null(figura)) return(NULL)
    construido <- ggplot2::ggplot_build(figura)
    list(etiquetas = ggplot2::get_labs(figura), capas = construido$data,
         geometrias = vapply(figura$layers, function(capa) class(capa$geom)[1], character(1)))
  })
}

allqu_guion_prueba_grafica <- function(expresion, raiz) {
  auxiliar <- file.path(raiz, "tests", "huella_grafica.R")
  writeLines(c('source("analisis.R")', paste0("source(", deparse(auxiliar), ")"),
               paste0("saveRDS(allqu_huella_grafica(", expresion, '), "huella-prueba.rds")')),
             "prueba-grafica.R")
  "prueba-grafica.R"
}

allqu_comprobar_huella <- function(esperado) {
  obtenido <- readRDS("huella-prueba.rds")
  diferencias <- all.equal(esperado, obtenido, tolerance = 1e-10)
  if (!isTRUE(diferencias)) stop(paste(diferencias, collapse = "\n"))
}
