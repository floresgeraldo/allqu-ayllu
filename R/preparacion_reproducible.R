# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Aplica las decisiones de preparación en el orden en que se tomaron.
allqu_aplicar_preparacion <- function(original, pasos, narrar = FALSE) {
  datos <- original
  referencia_atipicos <- NULL
  for (paso in pasos) {
    if (narrar) message(paso$descripcion)
    switch(paso$accion,
      limpieza = {
        datos <- original
        for (j in seq_along(datos)) {
          datos[[j]][as.character(datos[[j]]) %in% paso$codigos] <- NA
        }
        if (paso$vacias) datos <- datos[rowSums(!is.na(datos)) > 0, , drop = FALSE]
        if (!is.null(paso$umbral)) {
          datos <- datos[rowMeans(is.na(datos)) <= paso$umbral, , drop = FALSE]
        }
        if (paso$duplicados) datos <- datos[!duplicated(datos), , drop = FALSE]
        referencia_atipicos <- NULL
      },
      reiniciar = {
        datos <- original
        referencia_atipicos <- NULL
      },
      puntajes = {
        items <- datos[paso$variables]
        for (j in seq_len(nrow(paso$inversiones))) {
          variable <- paso$inversiones$Variable[j]
          items[[variable]] <- paso$inversiones$Minimo[j] +
            paso$inversiones$Maximo[j] - items[[variable]]
        }
        for (puntaje in paso$puntajes) {
          respuestas <- items[puntaje$items]
          disponibles <- rowSums(!is.na(respuestas))
          valores <- if (puntaje$method == "sum") {
            rowSums(respuestas, na.rm = TRUE)
          } else {
            rowMeans(respuestas, na.rm = TRUE)
          }
          valores[disponibles < puntaje$min_n] <- NA_real_
          datos[[puntaje$variable]] <- valores
        }
      },
      atipicos = {
        if (is.null(referencia_atipicos)) referencia_atipicos <- datos
        mantener <- setdiff(seq_len(nrow(referencia_atipicos)), paso$excluidos)
        datos <- referencia_atipicos[mantener, , drop = FALSE]
      },
      stop("Decisión de preparación no reconocida: ", paso$accion)
    )
    rownames(datos) <- NULL
    if (narrar) message("Filas disponibles: ", nrow(datos))
  }
  datos
}

# Lee la fuente archivada y repite la preparación en el proyecto descargado.
allqu_leer_proyecto_r <- function(referencia) {
  cache <- get0(".allqu_datos_cache", inherits = TRUE)
  clave <- referencia$clave_datos
  if (!is.null(cache) && !is.null(clave) && exists(clave, cache, inherits = FALSE)) {
    message("Se reutiliza la base ya importada y preparada para esta sesión.")
    return(get(clave, cache, inherits = FALSE))
  }
  if (referencia$original) {
    original <- read_allqucha_data(referencia$archivo, referencia$archivo)
    message("Filas del archivo original: ", nrow(original))
  } else {
    original <- readRDS(referencia$archivo)
    message("Se parte de los datos analíticos. La preparación anterior queda fuera.")
  }
  preparados <- allqu_aplicar_preparacion(original, referencia$pasos, narrar = TRUE)
  if (!is.null(cache) && !is.null(clave)) assign(clave, preparados, cache)
  preparados
}

allqu_verificar_replica <- function(esperado, obtenido, tolerancia = 1e-10) {
  diferencias <- all.equal(esperado, obtenido, tolerance = tolerancia)
  if (!isTRUE(diferencias)) {
    print(diferencias)
    stop("La réplica difiere. Revise el archivo fuente y los pasos de preparación.")
  }
  message("✔ coincide")
}

allqu_guardar_png_r <- function(file, figura, ancho, alto) {
  figura <- if (exists("allqu_figura_publicable", mode = "function")) allqu_figura_publicable(figura) else figura
  ggplot2::ggsave(file, plot = figura, device = ragg::agg_png, width = ancho,
                  height = alto, dpi = 300, bg = "white")  # v1.2.0: 300 ppp para revistas
}
