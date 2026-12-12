# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ==========================================================
# UTILIDADES GENERALES
# ==========================================================

leer_archivo <- function(ruta, nombre_archivo) {

  extension <- tolower(tools::file_ext(nombre_archivo))

  datos <- tryCatch(
    switch(
      extension,

    "xlsx" = readxl::read_excel(ruta),
    "xls"  = readxl::read_excel(ruta),

      "csv" = vroom::vroom(
      ruta,
      delim = ",",
      show_col_types = FALSE,
      progress = FALSE,
      na = c("", "NA", "N/A", ".", "-", "NULL")
    ),

    "txt" = vroom::vroom(
      ruta,
      delim = NULL,
      show_col_types = FALSE,
      progress = FALSE,
      na = c("", "NA", "N/A", ".", "-", "NULL")
    ),

    "tsv" = vroom::vroom(
      ruta,
      delim = "\t",
      show_col_types = FALSE,
      progress = FALSE,
      na = c("", "NA", "N/A", ".", "-", "NULL")
    ),

    "sav"  = haven::read_sav(ruta),
    "zsav" = haven::read_sav(ruta),
    "por"  = haven::read_por(ruta),
    "dta"  = haven::read_dta(ruta),

      stop(
        paste0(
          "Formato no compatible: .", extension,
          ". Usa Excel, CSV, TXT, TSV, SPSS o Stata."
        )
      )
    ),
    error = function(e) {
      stop(
        paste0(
          "No se pudo leer el archivo '", nombre_archivo,
          "'. Verifique que el formato corresponda a su extensión y que el archivo no esté dañado."
        ),
        call. = FALSE
      )
    }
  )

  datos <- as.data.frame(datos)
  names(datos) <- make.names(names(datos), unique = TRUE)

  datos
}


es_numerica_analizable <- function(x) {
  is.numeric(x) || inherits(x, "haven_labelled")
}


convertir_numerica <- function(x) {
  if (inherits(x, "haven_labelled")) {
    return(as.numeric(x))
  }
  x
}


clasificar_tipo_variable <- function(x) {

  x <- convertir_numerica(x)
  x <- x[!is.na(x) & is.finite(x)]

  n_unicos <- length(unique(x))

  if (n_unicos <= 5) {
    return(list(
      clase = "alert-danger",
      mensaje = paste0(
        "La variable tiene solo ", n_unicos,
        " valores distintos. Es muy probable que sea categórica ",
        "u ordinal codificada numéricamente."
      )
    ))
  }

  if (n_unicos <= 10) {
    return(list(
      clase = "alert-warning",
      mensaje = paste0(
        "La variable tiene ", n_unicos,
        " valores distintos. Verifica que sea un puntaje o una ",
        "medida cuantitativa y no una variable categórica."
      )
    ))
  }

  list(
    clase = "alert-success alerta-compacta",
    mensaje = paste0(
      "Variable cuantitativa detectada · ",
      n_unicos,
      " valores distintos."
    )
  )
}


diagnostico_normalidad <- function(variable, descriptivos, shapiro) {

  n <- length(variable)
  p <- shapiro$p.value
  asimetria <- unname(descriptivos$skew)
  curtosis <- unname(descriptivos$kurtosis)

  cuantiles_teoricos <- qnorm(ppoints(n))
  valores_ordenados <- sort(variable)
  correlacion_qq <- cor(cuantiles_teoricos, valores_ordenados)

  q1 <- unname(quantile(variable, 0.25))
  q3 <- unname(quantile(variable, 0.75))
  iqr <- IQR(variable)

  limite_inferior <- q1 - 1.5 * iqr
  limite_superior <- q3 + 1.5 * iqr

  atipicos <- sum(
    variable < limite_inferior |
      variable > limite_superior
  )

  criterios <- c(
    shapiro = p >= 0.05,
    asimetria = abs(asimetria) <= 1,
    curtosis = abs(curtosis) <= 1,
    qq = correlacion_qq >= 0.98
  )

  total <- sum(criterios)

  if (total == 4) {
    categoria <- "compatible"
    conclusion <- paste0(
      "La distribución es compatible con una normalidad aproximada. ",
      "Shapiro-Wilk no detectó una desviación significativa (W = ",
      round(unname(shapiro$statistic), 3),
      ", ", p_texto_apa(p),
      "). La asimetría (", round(asimetria, 2),
      ") y la curtosis (", round(curtosis, 2),
      ") son reducidas. La correlación Q-Q fue ",
      allqu_num_apa(correlacion_qq, 3, sin_cero = TRUE), "."
    )

    recomendacion <- paste0(
      "Puede considerarse Pearson si la otra variable también presenta ",
      "una distribución razonablemente normal, la relación es lineal ",
      "y no existen valores atípicos influyentes."
    )

  } else if (
    total >= 2 &&
      abs(asimetria) <= 1.5 &&
      abs(curtosis) <= 1.5
  ) {
    categoria <- "razonable"
    conclusion <- paste0(
      "La variable presenta algunas desviaciones, pero podría considerarse ",
      "razonablemente próxima a la normalidad. Shapiro-Wilk produjo W = ",
      round(unname(shapiro$statistic), 3),
      " y ", p_texto_apa(p),
      ". La asimetría fue ", round(asimetria, 2),
      ", la curtosis fue ", round(curtosis, 2),
      " y la correlación Q-Q fue ", allqu_num_apa(correlacion_qq, 3, sin_cero = TRUE), "."
    )

    recomendacion <- paste0(
      "No es necesario descartar automáticamente los métodos paramétricos. ",
      "Pearson puede ser defendible si la desviación es leve; Spearman es ",
      "una alternativa cuando la relación es monotónica o las desviaciones ",
      "son más marcadas."
    )

  } else {
    categoria <- "no_compatible"
    conclusion <- paste0(
      "La distribución muestra una desviación relevante respecto de la ",
      "normalidad. Shapiro-Wilk produjo W = ",
      round(unname(shapiro$statistic), 3),
      " y ", p_texto_apa(p),
      ". La asimetría fue ", round(asimetria, 2),
      ", la curtosis fue ", round(curtosis, 2),
      " y la correlación Q-Q fue ", allqu_num_apa(correlacion_qq, 3, sin_cero = TRUE), "."
    )

    recomendacion <- paste0(
      "Para estudiar la relación con otra variable puede considerarse ",
      "Spearman. Revisa además errores, valores atípicos y el nivel de ",
      "medición. En regresión y ANOVA, el supuesto se evalúa principalmente ",
      "en los residuos."
    )
  }

  list(
    categoria = categoria,
    conclusion = conclusion,
    recomendacion = recomendacion,
    correlacion_qq = correlacion_qq,
    atipicos = atipicos
  )
}


# ==========================================================
# DETECCIÓN DE IDENTIFICADORES Y EVIDENCIAS
# ==========================================================

es_probable_identificador <- function(nombre, x) {

  nombre_limpio <- tolower(iconv(nombre, from = "", to = "ASCII//TRANSLIT"))

  patrones_id <- c(
    "^id$", "identificador", "^codigo$", "^cod$", "^dni$",
    "^documento$", "^nro$", "^numero$", "participante",
    "estudiante_id", "alumno_id", "registro", "expediente"
  )

  coincide_nombre <- any(vapply(
    patrones_id,
    function(p) grepl(p, nombre_limpio),
    logical(1)
  ))

  x_sin_na <- x[!is.na(x)]
  secuencia_simple <- FALSE

  if (is.numeric(x_sin_na) && length(x_sin_na) >= 10) {
    ordenados <- sort(unique(x_sin_na))
    secuencia_simple <- (
      length(ordenados) == length(x_sin_na) &&
      all(diff(ordenados) == 1)
    )
  }

  coincide_nombre || secuencia_simple
}


variables_cuantitativas_analizables <- function(datos) {

  nombres <- names(datos)

  es_numerica <- vapply(
    datos,
    es_numerica_analizable,
    logical(1)
  )

  es_id <- vapply(
    seq_along(datos),
    function(i) es_probable_identificador(nombres[i], datos[[i]]),
    logical(1)
  )

  nombres[es_numerica & !es_id]
}


crear_evidencias_normalidad <- function(variable, descriptivos, shapiro) {

  n <- length(variable)
  p <- shapiro$p.value
  asimetria <- unname(descriptivos$skew)
  curtosis <- unname(descriptivos$kurtosis)

  correlacion_qq <- cor(qnorm(ppoints(n)), sort(variable))

  q1 <- unname(quantile(variable, 0.25))
  q3 <- unname(quantile(variable, 0.75))
  iqr <- IQR(variable)

  atipicos <- sum(
    variable < q1 - 1.5 * iqr |
      variable > q3 + 1.5 * iqr
  )

  shapiro_ok <- p >= 0.05
  asimetria_ok <- abs(asimetria) <= 1
  curtosis_ok <- abs(curtosis) <= 1
  qq_ok <- correlacion_qq >= 0.98
  atipicos_ok <- atipicos == 0

  total_ok <- sum(
    shapiro_ok,
    asimetria_ok,
    curtosis_ok,
    qq_ok,
    atipicos_ok
  )

  nivel <- if (total_ok >= 4) {
    "Alta compatibilidad con normalidad"
  } else if (total_ok >= 3) {
    "Compatibilidad moderada; revisar los gráficos"
  } else {
    "Baja compatibilidad con normalidad"
  }

  recomendaciones <- if (total_ok >= 4) {
    c(
      "Puede considerarse el uso de procedimientos paramétricos.",
      "Para una correlación, revisa también la segunda variable.",
      "Comprueba la linealidad y los valores atípicos influyentes.",
      "Si ambas variables cumplen razonablemente los supuestos, puede emplearse Pearson."
    )
  } else if (total_ok >= 3) {
    c(
      "No descartes automáticamente los métodos paramétricos.",
      "Revisa cuidadosamente el histograma y el gráfico Q-Q.",
      "Pearson puede ser defendible si las desviaciones son leves y la relación es lineal.",
      "Spearman es una alternativa cuando las desviaciones son más marcadas."
    )
  } else {
    c(
      "Revisa errores de digitación y valores extremos.",
      "Para correlaciones, considera Spearman.",
      "No decidas únicamente por el p-valor de Shapiro-Wilk.",
      "En ANOVA o regresión, evalúa principalmente los residuos."
    )
  }

  list(
    shapiro_ok = shapiro_ok,
    asimetria_ok = asimetria_ok,
    curtosis_ok = curtosis_ok,
    qq_ok = qq_ok,
    atipicos_ok = atipicos_ok,
    total_ok = total_ok,
    nivel = nivel,
    correlacion_qq = correlacion_qq,
    atipicos = atipicos,
    bullets = c(
      paste0(
        "Shapiro-Wilk: W = ",
        round(unname(shapiro$statistic), 3),
        ", ", p_texto_apa(p),
        "."
      ),
      paste0("Asimetría: ", round(asimetria, 2), "."),
      paste0("Curtosis: ", round(curtosis, 2), "."),
      paste0("Correlación Q-Q: ", allqu_num_apa(correlacion_qq, 3, sin_cero = TRUE), "."),
      paste0("Valores atípicos según 1.5 IQR: ", atipicos, ".")
    ),
    recomendaciones = recomendaciones
  )
}


# ==========================================================
# VARIABLES CATEGÓRICAS Y FORMATOS
# ==========================================================

es_categorica_analizable <- function(x) {

  if (is.factor(x) || is.character(x) || is.logical(x)) {
    return(TRUE)
  }

  if (inherits(x, "haven_labelled")) {
    return(length(unique(x[!is.na(x)])) <= 10)
  }

  if (is.numeric(x)) {
    return(length(unique(x[!is.na(x)])) <= 10)
  }

  FALSE
}


variables_categoricas_analizables <- function(datos) {

  nombres <- names(datos)

  es_cat <- vapply(
    datos,
    es_categorica_analizable,
    logical(1)
  )

  es_id <- vapply(
    seq_along(datos),
    function(i) es_probable_identificador(nombres[i], datos[[i]]),
    logical(1)
  )

  nombres[es_cat & !es_id]
}


convertir_factor <- function(x) {

  if (inherits(x, "haven_labelled")) {
    return(haven::as_factor(x))
  }

  factor(x)
}


# v1.2.0: estilo APA (".023", "< .001"), definido en R/formato_apa.R.
formatear_p <- function(p) {
  allqu_p_apa(p)
}

asteriscos_p <- function(p) {
  if (length(p) == 0 || is.na(p) || !is.finite(p)) return("")
  if (p < .001) return("***")
  if (p < .01) return("**")
  if (p < .05) return("*")
  ""
}

formatear_p_tabla <- function(p) {
  if (length(p) == 0 || is.na(p) || !is.finite(p)) return("")
  # v1.2.0: APA no combina el p exacto con asteriscos.
  formatear_p(p)
}


magnitud_correlacion <- function(r) {

  a <- abs(r)

  if (a < 0.10) return("prácticamente nula")
  if (a < 0.30) return("pequeña")
  if (a < 0.50) return("moderada")
  if (a < 0.70) return("grande")
  return("muy grande")
}


direccion_correlacion <- function(r) {
  if (r > 0) "positiva" else if (r < 0) "negativa" else "nula"
}


normalidad_simple <- function(x) {

  x <- x[!is.na(x) & is.finite(x)]

  if (length(x) < 3 || length(unique(x)) < 2) {
    return(list(ok = FALSE, W = NA_real_, p = NA_real_, skew = NA_real_, kurtosis = NA_real_))
  }

  d <- psych::describe(x)

  prueba_shapiro <- if (length(x) <= 5000) shapiro.test(x) else NULL
  W <- if (is.null(prueba_shapiro)) NA_real_ else unname(prueba_shapiro$statistic)
  p <- if (is.null(prueba_shapiro)) NA_real_ else prueba_shapiro$p.value

  ok <- (
    abs(d$skew) <= 1 &&
    abs(d$kurtosis) <= 1 &&
    (is.na(p) || p >= 0.05)
  )

  list(
    ok = ok,
    W = W,
    p = p,
    skew = unname(d$skew),
    kurtosis = unname(d$kurtosis)
  )
}


# ==========================================================
# VENTANA EDUCATIVA PARA INTERPRETAR GRÁFICOS
# ==========================================================

modal_guia_visual <- function(
    titulo,
    introduccion,
    pasos,
    evidencia = NULL,
    precauciones = NULL
) {

  modalDialog(
    title = titulo,
    size = "l",
    easyClose = TRUE,

    div(
      class = "guia-visual-modal",

      p(
        class = "guia-introduccion",
        introduccion
      ),

      h4("1. Observa"),
      tags$ol(
        lapply(
          pasos,
          function(x) tags$li(x)
        )
      ),

      if (!is.null(evidencia)) {
        tagList(
          h4("2. Contrasta con los resultados"),
          div(
            class = "guia-evidencia",
            tags$ul(
              lapply(
                evidencia,
                function(x) tags$li(x)
              )
            )
          )
        )
      },

      if (!is.null(precauciones)) {
        tagList(
          h4("3. Antes de concluir"),
          div(
            class = "guia-precaucion",
            tags$ul(
              lapply(
                precauciones,
                function(x) tags$li(x)
              )
            )
          )
        )
      }
    ),

    footer = modalButton("Cerrar")
  )
}

# ==========================================================
# NOMBRES PARA REPORTES Y EXPORTACIÓN
# ==========================================================

nombre_para_reporte <- function(variable, nombres_reportes = NULL) {
  if (is.null(variable) || length(variable) == 0) return("")
  if (is.null(nombres_reportes)) return(as.character(variable))

  mapa <- if (is.function(nombres_reportes)) nombres_reportes() else nombres_reportes
  if (is.null(mapa) || length(mapa) == 0) return(as.character(variable))

  salida <- vapply(as.character(variable), function(v) {
    valor <- unname(mapa[v])
    if (length(valor) == 0 || is.na(valor) || !nzchar(trimws(valor))) v else valor
  }, character(1))

  unname(salida)
}

choices_para_reporte <- function(variables, nombres_reportes = NULL) {
  etiquetas <- nombre_para_reporte(variables, nombres_reportes)
  stats::setNames(variables, etiquetas)
}

formato_num_apa <- function(x, digitos = 2, omitir_cero = TRUE) {
  ifelse(
    is.na(x),
    "",
    vapply(x, function(valor) {
      z <- formatC(valor, format = "f", digits = digitos)
      if (omitir_cero && abs(valor) < 1) {
        z <- sub("^0", "", z)
        z <- sub("^-0", "-", z)
      }
      z
    }, character(1))
  )
}

exportar_tabla_word <- function(tabla, titulo, nota, archivo, referencias = character(), paquetes = character()) {
  if (!requireNamespace("officer", quietly = TRUE) ||
      !requireNamespace("flextable", quietly = TRUE)) {
    stop("Para exportar a Word instala officer y flextable.")
  }

  # v1.2.0: formato APA común (R/formato_apa.R).
  tabla <- as.data.frame(tabla, check.names = FALSE, stringsAsFactors = FALSE)
  names(tabla) <- allqu_columnas_apa(names(tabla))
  for (j in seq_along(tabla)) {
    x <- tabla[[j]]
    if (is.numeric(x)) {
      conteo <- names(tabla)[j] %in% c("n", "N", "gl", "Atípicos", "Frecuencia", "Casos", "k", "Perfiles")
      tabla[[j]] <- if (conteo && all(is.na(x) | abs(x - round(x)) < 1e-9)) ifelse(is.na(x), "", format(round(x), trim = TRUE))
        else if (names(tabla)[j] %in% c("W", "r", "rs", "V", "β")) allqu_num_apa(x, 2, sin_cero = TRUE)
        else allqu_num_apa(x, 2)
    }
  }
  doc <- officer::read_docx()
  doc <- allqu_word_tabla_apa(doc, tabla, numero = 1, titulo = titulo, nota = nota %||% "")
  if (exists("allqu_agregar_referencias_word", mode = "function")) {
    doc <- allqu_agregar_referencias_word(doc, referencias, paquetes)
  }
  print(doc, target = archivo)
}

exportar_tabla_excel <- function(tabla_principal, archivo,
                                  tabla_tecnica = NULL,
                                  diagnosticos = NULL) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop("Para exportar a Excel instala openxlsx.")
  }
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Tabla_APA")
  openxlsx::writeData(wb, "Tabla_APA", tabla_principal)
  openxlsx::freezePane(wb, "Tabla_APA", firstRow = TRUE)
  openxlsx::setColWidths(wb, "Tabla_APA", cols = seq_len(ncol(tabla_principal)), widths = "auto")

  if (!is.null(tabla_tecnica)) {
    openxlsx::addWorksheet(wb, "Resultados_completos")
    openxlsx::writeData(wb, "Resultados_completos", tabla_tecnica)
    openxlsx::setColWidths(wb, "Resultados_completos", cols = seq_len(ncol(tabla_tecnica)), widths = "auto")
  }

  if (!is.null(diagnosticos)) {
    openxlsx::addWorksheet(wb, "Diagnosticos")
    openxlsx::writeData(wb, "Diagnosticos", diagnosticos)
    openxlsx::setColWidths(wb, "Diagnosticos", cols = seq_len(ncol(diagnosticos)), widths = "auto")
  }

  openxlsx::saveWorkbook(wb, archivo, overwrite = TRUE)
}

botones_exportacion_ui <- function(ns) {
  div(
    class = "barra-exportacion",
    downloadButton(ns("exportar_word"), "Word", class = "btn btn-outline-primary btn-sm"),
    downloadButton(ns("exportar_excel"), "Excel", class = "btn btn-outline-primary btn-sm")
  )
}


# ==========================================================
# COMPONENTES VISUALES COMPARTIDOS. ALLQU v1.6
# ==========================================================

estadisticos_adicionales_ui <- function(ns, contenido_id) {
  tags$details(
    class = "ayuda-plegable estadisticos-adicionales",
    tags$summary("Estadísticos adicionales"),
    div(class = "ayuda-contenido", uiOutput(ns(contenido_id)))
  )
}

verificacion_final_ui <- function(ns) {
  tags$details(
    class = "ayuda-plegable verificacion-final",
    tags$summary("Verificación final"),
    div(
      class = "ayuda-contenido checklist-exportacion",
      checkboxInput(ns("verifica_preguntas"), "Las tablas responden a las preguntas de investigación", FALSE),
      checkboxInput(ns("verifica_objetivos"), "Los resultados permiten responder los objetivos planteados", FALSE),
      checkboxInput(ns("verifica_supuestos"), "Las pruebas son coherentes con los supuestos evaluados", FALSE),
      checkboxInput(ns("verifica_diseno"), "La interpretación es consistente con el diseño del estudio", FALSE),
      checkboxInput(ns("verifica_conclusiones"), "Las conclusiones no exceden la evidencia obtenida", FALSE),
      p(class = "nota-control", "Esta revisión es orientativa y no condiciona la exportación.")
    )
  )
}

# ==========================================================
# COMPONENTES COMUNES DE COMUNICACIÓN DE RESULTADOS (v1.7.2)
# ==========================================================

estado_por_p <- function(p, criterio = .05, sentido = "mayor_igual") {
  if (is.na(p) || !is.finite(p)) return("amarillo")
  cumple <- if (identical(sentido, "mayor_igual")) p >= criterio else p < criterio
  if (cumple) "verde" else "rojo"
}

estado_por_umbral <- function(valor, verde_max, amarillo_max = NULL) {
  if (is.na(valor) || !is.finite(valor)) return("amarillo")
  if (valor <= verde_max) return("verde")
  if (!is.null(amarillo_max) && valor <= amarillo_max) return("amarillo")
  "rojo"
}

etiqueta_estado <- function(estado) {
  switch(
    estado,
    verde = "En orden",
    amarillo = "Conviene revisarlo",
    rojo = "Requiere atención",
    revision = "Revíselo usted",
    "Sin clasificación"
  )
}

icono_estado <- function(estado) {
  switch(estado, verde = "●", amarillo = "●", rojo = "●", "●")
}

clase_estado <- function(estado) paste0("estado-supuesto estado-", estado)

fila_supuesto <- function(estado, supuesto, evidencia, referencia, interpretacion) {
  data.frame(
    Estado = estado,
    Supuesto = supuesto,
    Evidencia = evidencia,
    `Referencia para interpretar` = referencia,
    Interpretación = interpretacion,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

tabla_cumplimiento_ui <- function(tabla, resumen = NULL, nota = NULL) {
  if (is.null(tabla) || nrow(tabla) == 0) return(NULL)
  # v1.2.0: cada condición se muestra como una tarjeta con un indicador de
  # color y lenguaje tranquilo, en lugar de una tabla ancha que se cortaba.
  columnas <- c("Estado", "Supuesto", "Evidencia", "Referencia para interpretar", "Interpretación")
  if (!all(columnas %in% names(tabla))) {
    tabla_visible <- tabla
    tabla_visible$Estado <- vapply(tabla$Estado, etiqueta_estado, character(1))
    return(tagList(
      if (!is.null(resumen)) tags$p(class = "nota-supuestos", resumen),
      allqu_tabla_apa_ui(tabla_visible, nota = nota %||% "Los criterios son referencias para interpretar las condiciones del análisis y no reglas automáticas para seleccionar un procedimiento.")
    ))
  }
  estados <- as.character(tabla$Estado)
  n_orden <- sum(estados == "verde")
  n_usted <- sum(estados == "revision")
  n_mirar <- sum(estados %in% c("amarillo", "rojo"))
  partes <- c(
    if (n_orden) paste0(n_orden, if (n_orden == 1) " condición está en orden" else " condiciones están en orden"),
    if (n_mirar) paste0(n_mirar, if (n_mirar == 1) " conviene mirarla con calma" else " conviene mirarlas con calma"),
    if (n_usted) paste0(n_usted, if (n_usted == 1) " la revisa usted con el gráfico o su diseño" else " las revisa usted con el gráfico o su diseño")
  )
  resumen_auto <- paste0(paste(partes, collapse = "; "), ". Ninguna de estas señales invalida por sí sola su análisis: son puntos para revisar antes de concluir.")
  tarjetas <- lapply(seq_len(nrow(tabla)), function(i) {
    est <- estados[i]
    div(
      class = paste("supuesto-tarjeta", paste0("supuesto-", est)),
      div(class = "supuesto-tarjeta-cabecera",
        span(class = paste("supuesto-pastilla", paste0("pastilla-", est)), etiqueta_estado(est)),
        strong(tabla$Supuesto[i])
      ),
      p(class = "supuesto-evidencia", span(class = "supuesto-rotulo", "Evidencia: "), tabla$Evidencia[i]),
      p(class = "supuesto-que-hacer", span(class = "supuesto-rotulo", "Qué hacer: "), tabla$`Interpretación`[i]),
      tags$details(class = "supuesto-referencia",
        tags$summary("Por qué importa"),
        p(tabla$`Referencia para interpretar`[i]))
    )
  })
  tagList(
    tags$p(class = "nota-supuestos supuestos-resumen", resumen %||% resumen_auto),
    div(class = "supuestos-lista", tarjetas),
    tags$p(class = "nota-tabla-apa", nota %||% "Los criterios son referencias para interpretar las condiciones del análisis y no reglas automáticas para seleccionar un procedimiento.")
  )
}

tabla_interpretacion_ui <- function(tabla) {
  if (is.null(tabla) || nrow(tabla) == 0) return(NULL)
  filas <- lapply(seq_len(nrow(tabla)), function(i) {
    valores <- as.character(tabla[i, , drop = TRUE])
    nombres <- names(tabla)
    titulo <- if (length(valores) && nzchar(valores[[1]])) valores[[1]] else paste0("Lectura ", i)
    cuerpo_idx <- seq_along(valores)
    if (length(cuerpo_idx) > 1) cuerpo_idx <- cuerpo_idx[-1]
    piezas <- lapply(cuerpo_idx, function(j) {
      if (!nzchar(valores[[j]])) return(NULL)
      tags$p(tags$strong(paste0(nombres[[j]], ". ")), valores[[j]])
    })
    div(
      class = "interpretacion-bloque interpretacion-evidencia",
      tags$h5(titulo),
      piezas
    )
  })
  div(class = "interpretacion-guiada", filas)
}

magnitud_cramer <- function(v) {
  if (is.na(v)) return("no disponible")
  if (v < .10) return("muy pequeña")
  if (v < .30) return("pequeña")
  if (v < .50) return("moderada")
  "alta"
}



# ==========================================================
# v1.0.0. FALLBACK DE ELEGIBILIDAD Y BANCO VISIBLE
# ==========================================================
fallback_variables_allqu <- function(datos, analisis, rol = NULL) {
  if (is.null(datos) || !ncol(datos)) return(character(0))
  vars <- names(datos)
  no_id <- vars[!vapply(vars, function(v) es_probable_identificador(v, datos[[v]]), logical(1))]
  numericas <- no_id[vapply(datos[no_id], function(x) {
    if (!(is.numeric(x) || is.integer(x) || inherits(x,"haven_labelled"))) return(FALSE)
    z <- suppressWarnings(as.numeric(x)); z <- z[is.finite(z)]
    length(z) >= 3 && length(unique(z)) >= 2
  }, logical(1))]
  categoricas <- no_id[vapply(datos[no_id], function(x) {
    z <- x[!is.na(x)]
    if (length(z) < 3 || length(unique(z)) < 2) return(FALSE)
    is.factor(x) || is.character(x) || is.logical(x) ||
      ((is.numeric(x) || is.integer(x)) && length(unique(z)) <= 12)
  }, logical(1))]
  dicotomicas <- categoricas[vapply(datos[categoricas], function(x) length(unique(x[!is.na(x)])) == 2, logical(1))]

  if (analisis %in% c("normalidad","correlacion","regresion_lineal","medidas_repetidas")) return(numericas)
  if (analisis == "asociacion") return(categoricas)
  if (analisis == "comparacion" && identical(rol,"grupo")) return(categoricas)
  if (analisis == "comparacion" && identical(rol,"resultado")) return(numericas)
  if (analisis == "regresion_logistica" && identical(rol,"dependiente")) return(dicotomicas)
  if (analisis == "descriptivos") return(no_id)
  numericas
}

banco_variables_allqu_ui <- function(datos, variables = NULL, metadatos = NULL, titulo = "Variables disponibles") {
  if (is.null(datos) || !ncol(datos)) {
    return(shiny::div(class="alert alert-warning","No hay una base activa."))
  }
  vars <- variables %||% names(datos)
  vars <- intersect(vars, names(datos))
  if (!length(vars)) {
    return(shiny::div(class="alert alert-warning",
      "La base está activa, pero este proceso no encontró variables compatibles. Revise el tipo declarado en Allqucha."))
  }
  meta <- tryCatch(normalizar_metadata(metadatos, datos), error=function(e) NULL)
  shiny::div(
    class="aq24-variable-bank",
    shiny::div(class="aq24-variable-bank-head",
      shiny::strong(titulo),
      shiny::span(class="aq24-count", paste(length(vars),"variable(s)"))
    ),
    shiny::div(class="aq24-variable-scroll",
      lapply(vars, function(v) {
        tipo <- ""
        rol <- ""
        if (!is.null(meta) && nrow(meta)) {
          f <- meta[meta$Variable==v,,drop=FALSE]
          if (nrow(f)) {
            tipo <- as.character(f$Tipo[1] %||% "")
            rol <- as.character(f$Rol[1] %||% "")
          }
        }
        shiny::div(class="aq24-variable-row",
          shiny::span(class="aq24-variable-name", v),
          if(nzchar(tipo)) shiny::span(class="aq24-variable-type", tipo) else NULL,
          if(nzchar(rol) && rol!="Variable del estudio") shiny::span(class="aq24-variable-role", rol) else NULL
        )
      })
    )
  )
}

# ==========================================================
# MOTOR DE ELEGIBILIDAD DE VARIABLES. ALLQU v1.8
# ==========================================================

normalizar_metadata <- function(metadatos, datos = NULL) {
  # v1.0.0: defensa ante reactivos pasados por error.
  # Los módulos deben usar metadatos_variables(), pero esta barrera evita
  # que una función reactiva termine tratándose como data.frame.
  if (is.function(metadatos)) {
    metadatos <- tryCatch(metadatos(), error = function(e) NULL)
  }
  normalizar_contrato_allqu_ayllu(metadatos, datos)
}

tipo_declarado_variable <- function(meta, variable) {
  if (is.null(meta) || !nrow(meta)) return("")
  f <- meta[meta$Variable == variable, , drop = FALSE]
  if (!nrow(f)) return("")
  trimws(as.character(if (is.null(f$Tipo_medicion[1]) || length(f$Tipo_medicion[1]) == 0) "" else f$Tipo_medicion[1]))
}

tipo_es_cuantitativo <- function(tipo) tipo_es_cuantitativo_ayllu(tipo)
tipo_es_ordinal <- function(tipo) tipo_es_ordinal_ayllu(tipo)
tipo_es_categorico <- function(tipo) tipo_es_categorico_ayllu(tipo)
tipo_es_dicotomico <- function(tipo) tipo_es_dicotomico_ayllu(tipo)

variable_sin_variacion <- function(x) {
  z <- x[!is.na(x)]
  length(z) == 0 || length(unique(z)) <= 1
}

variable_texto_libre <- function(x, tipo_detectado = "") {
  tipo_detectado <- trimws(as.character(tipo_detectado))
  if (identical(tipo_detectado, "Texto")) return(TRUE)
  is.character(x) && length(unique(x[!is.na(x)])) > 20
}

variables_elegibles <- function(datos, metadatos = NULL,
                                analisis = c("descriptivos", "normalidad", "correlacion",
                                             "comparacion", "asociacion", "regresion_lineal",
                                             "regresion_logistica", "medidas_repetidas"),
                                rol = NULL) {
  analisis <- match.arg(analisis)
  if (is.null(datos) || ncol(datos) == 0) return(character(0))
  meta <- normalizar_metadata(metadatos, datos)
  vars <- names(datos)

  incluir <- rep(TRUE, length(vars)); names(incluir) <- vars
  if (!is.null(meta)) {
    mapa_inc <- stats::setNames(meta$Incluir, meta$Variable)
    mapa_rol <- stats::setNames(meta$Rol, meta$Variable)
    incluir[intersect(names(mapa_inc), vars)] <- mapa_inc[intersect(names(mapa_inc), vars)]
    incluir[names(mapa_rol)[mapa_rol == "Identificador"]] <- FALSE
  }
  for (v in vars) {
    fila <- if (!is.null(meta)) meta[meta$Variable == v, , drop = FALSE] else NULL
    tipo <- if (!is.null(fila) && nrow(fila)) fila$Tipo_medicion[1] else ""
    rolv <- if (!is.null(fila) && nrow(fila)) fila$Rol[1] else ""
    x <- datos[[v]]
    # Si el usuario ya declaró el rol/tipo, esa declaración tiene prioridad.
    # La heurística solo protege variables no caracterizadas o claramente inválidas.
    if (variable_sin_variacion(x) || identical(rolv, "Identificador") || identical(tipo, "Texto")) incluir[v] <- FALSE
    if (!nzchar(tipo) && es_probable_identificador(v, x)) incluir[v] <- FALSE
  }
  candidatas <- vars[incluir]
  if (!length(candidatas)) return(character(0))

  tipo <- stats::setNames(rep("", length(candidatas)), candidatas)
  if (!is.null(meta)) {
    mm <- meta[match(candidatas, meta$Variable), , drop=FALSE]
    tipo <- stats::setNames(as.character(mm$Tipo_medicion), candidatas)
    tipo[is.na(tipo)] <- ""
  }
  # Fallback solo cuando Allqucha no declaró el tipo.
  for (v in candidatas[!nzchar(tipo)]) {
    x <- datos[[v]]; nu <- length(unique(x[!is.na(x)]))
    tipo[v] <- if (es_numerica_analizable(x)) {
      if (nu == 2) "Categórica dicotómica" else "Numérica continua"
    } else if (es_categorica_analizable(x)) {
      if (nu == 2) "Categórica dicotómica" else "Categórica nominal"
    } else "Texto"
  }

  keep <- rep(TRUE, length(candidatas)); names(keep) <- candidatas
  if (analisis == "descriptivos") {
    keep <- tipo != "Texto"
  } else if (analisis == "normalidad") {
    keep <- vapply(tipo, tipo_es_cuantitativo, logical(1))
  } else if (analisis == "correlacion") {
    keep <- vapply(tipo, function(t) tipo_es_cuantitativo(t) || tipo_es_ordinal(t), logical(1))
  } else if (analisis == "asociacion") {
    keep <- vapply(tipo, tipo_es_categorico, logical(1))
  } else if (analisis == "comparacion" && identical(rol, "grupo")) {
    keep <- vapply(tipo, tipo_es_categorico, logical(1))
  } else if (analisis == "comparacion" && identical(rol, "resultado")) {
    keep <- vapply(tipo, function(t) tipo_es_cuantitativo(t) || tipo_es_ordinal(t), logical(1))
  } else if (analisis == "regresion_logistica" && identical(rol, "dependiente")) {
    keep <- vapply(tipo, tipo_es_dicotomico, logical(1))
  } else if (analisis == "regresion_lineal") {
    keep <- vapply(tipo, tipo_es_cuantitativo, logical(1))
  } else if (analisis == "medidas_repetidas") {
    keep <- vapply(tipo, function(t) tipo_es_cuantitativo(t) || tipo_es_ordinal(t), logical(1))
  }
  candidatas <- candidatas[keep]

  # Por defecto, los ítems individuales no dominan las listas analíticas generales.
  # Se conservan para descriptivos/asociación y para procedimientos que explícitamente los requieran.
  if (!is.null(meta) && analisis %in% c("normalidad", "correlacion", "regresion_lineal", "medidas_repetidas")) {
    rmap <- stats::setNames(meta$Rol, meta$Variable)
    conocidas <- intersect(candidatas, names(rmap))
    candidatas <- c(conocidas[rmap[conocidas] != "Ítem"], setdiff(candidatas, conocidas))
  }
  # v1.0.0: la metadata orienta, pero nunca deja muda la interfaz.
  # Si el filtrado semántico devuelve muy pocas variables, se completa con
  # variables compatibles por su clase real en la base.
  minimo <- if (analisis %in% c("correlacion","asociacion")) 2L else 1L
  if (length(candidatas) < minimo) {
    fb <- fallback_variables_allqu(datos, analisis, rol)
    candidatas <- unique(c(candidatas, fb))
  }
  unique(candidatas)
}

orden_medicion <- function(nombre) {
  z <- tolower(iconv(nombre, from = "", to = "ASCII//TRANSLIT"))
  if (grepl("pretest|(^|[_. -])pre($|[_. -])|antes|baseline|(^|[_. -])t0($|[_. -])|(^|[_. -])t1($|[_. -])", z)) return(1)
  if (grepl("postest|posttest|(^|[_. -])post($|[_. -])|despues|(^|[_. -])t2($|[_. -])", z)) return(2)
  if (grepl("seguimiento|follow.?up|followup|(^|[_. -])t3($|[_. -])", z)) return(3)
  99
}

detectar_mediciones_repetidas <- function(datos, metadatos = NULL) {
  vars <- variables_elegibles(datos, metadatos, analisis = "medidas_repetidas")
  if (length(vars) == 0) return(character(0))
  ord <- vapply(vars, orden_medicion, numeric(1))
  detectadas <- vars[ord < 99]
  detectadas[order(ord[ord < 99], match(detectadas, vars))]
}

resultados_medidos_sugeridos <- function(metadatos, variables = character(0)) {
  meta <- normalizar_metadata(metadatos)
  if (is.null(meta)) return(character(0))
  base <- meta[meta$Rol %in% c("Dimensión", "Puntaje total", "Variable del estudio", "Rendimiento académico"), , drop = FALSE]
  sugerencias <- unique(c(
    base$Constructo[nzchar(base$Constructo)],
    base$Etiqueta[base$Rol %in% c("Dimensión", "Variable del estudio", "Rendimiento académico") & nzchar(base$Etiqueta)]
  ))
  if (length(variables)) {
    filas <- meta[meta$Variable %in% variables, , drop = FALSE]
    prioridad <- unique(c(
      filas$Constructo[nzchar(filas$Constructo)],
      filas$Etiqueta[filas$Rol %in% c("Dimensión", "Variable del estudio", "Rendimiento académico")]
    ))
    sugerencias <- unique(c(prioridad, sugerencias))
  }
  sugerencias[nzchar(trimws(sugerencias))]
}

procedimiento_r_ui <- function(codigo, decision = NULL) {
  allqu_reproducir_r_ui(codigo, decision)
}


# ==========================================================
# v1.0.0. Trazabilidad de casos usados
# ==========================================================
resumen_uso_datos_ui <- function(n_total, n_usado, etiqueta = "Casos completos") {
  n_total <- suppressWarnings(as.integer(n_total))
  n_usado <- suppressWarnings(as.integer(n_usado))
  if (!is.finite(n_total) || n_total <= 0 || !is.finite(n_usado)) return(NULL)
  excluidos <- max(0L, n_total - n_usado)
  pct <- 100 * excluidos / n_total
  clase <- if (pct >= 20) "alert alert-warning" else "alert alert-light"
  shiny::div(
    class = clase,
    shiny::strong("Datos usados en este análisis"),
    shiny::p(
      paste0("Base activa: ", n_total,
             " · ", etiqueta, ": ", n_usado,
             " · Excluidos: ", excluidos,
             " (", sprintf("%.1f", pct), "%).")
    ),
    if (pct >= 20)
      shiny::p(class="mb-0",
               "Se excluyó al menos 20% de los casos. Revise la política de datos perdidos y la posible repercusión sobre la interpretación.")
  )
}


# ==========================================================
# v1.0.0. Outputs de rutas integradas
# ==========================================================
mantener_outputs_allqu_activos <- function(session, output, ids) {
  session$onFlushed(function() {
    for (id in unique(ids)) {
      try(shiny::outputOptions(output, id, suspendWhenHidden = FALSE), silent = TRUE)
    }
  }, once = FALSE)
}



# ==========================================================
# v1.0.37. identidad gráfica oficial de Allqu Ayllu
# ==========================================================
COLORES_ALLQU_AYLLU <- c(
  azul_muy_claro = "#EAF3F7",
  turquesa_muy_claro = "#E4F7F3",
  azul_claro = "#BFD7E2",
  turquesa_claro = "#A7E5D9",
  azul_medio = "#6FA0B8",
  turquesa_medio = "#59CDB8",
  azul = "#315C7D",
  turquesa = "#20B89A",
  azul_oscuro = "#203F59",
  turquesa_oscuro = "#147D6B"
)

paleta_allqu <- function(n = 6L) {
  n <- max(1L, as.integer(n))
  base <- unname(c(
    COLORES_ALLQU_AYLLU[["azul_muy_claro"]],
    COLORES_ALLQU_AYLLU[["turquesa_muy_claro"]],
    COLORES_ALLQU_AYLLU[["azul_claro"]],
    COLORES_ALLQU_AYLLU[["turquesa_claro"]],
    COLORES_ALLQU_AYLLU[["azul_medio"]],
    COLORES_ALLQU_AYLLU[["turquesa_medio"]],
    COLORES_ALLQU_AYLLU[["azul"]],
    COLORES_ALLQU_AYLLU[["turquesa"]],
    COLORES_ALLQU_AYLLU[["azul_oscuro"]],
    COLORES_ALLQU_AYLLU[["turquesa_oscuro"]]
  ))
  if (n <= length(base)) return(base[seq_len(n)])
  grDevices::colorRampPalette(base)(n)
}

paleta_allqu_azul <- function(n = 6L) {
  grDevices::colorRampPalette(c(
    COLORES_ALLQU_AYLLU[["azul_muy_claro"]],
    COLORES_ALLQU_AYLLU[["azul_claro"]],
    COLORES_ALLQU_AYLLU[["azul_medio"]],
    COLORES_ALLQU_AYLLU[["azul"]],
    COLORES_ALLQU_AYLLU[["azul_oscuro"]]
  ))(max(1L, as.integer(n)))
}

paleta_allqu_turquesa <- function(n = 6L) {
  grDevices::colorRampPalette(c(
    COLORES_ALLQU_AYLLU[["turquesa_muy_claro"]],
    COLORES_ALLQU_AYLLU[["turquesa_claro"]],
    COLORES_ALLQU_AYLLU[["turquesa_medio"]],
    COLORES_ALLQU_AYLLU[["turquesa"]],
    COLORES_ALLQU_AYLLU[["turquesa_oscuro"]]
  ))(max(1L, as.integer(n)))
}

# Paletas de uso visual. Contexto claro, datos medios, énfasis oscuro y turquesa como contraste.
paleta_allqu_categorias <- function(n = 6L) {
  n <- max(1L, as.integer(n))
  base <- unname(c(
    COLORES_ALLQU_AYLLU[["azul_claro"]],
    COLORES_ALLQU_AYLLU[["turquesa_claro"]],
    COLORES_ALLQU_AYLLU[["azul_medio"]],
    COLORES_ALLQU_AYLLU[["turquesa_medio"]],
    COLORES_ALLQU_AYLLU[["azul"]],
    COLORES_ALLQU_AYLLU[["turquesa"]],
    COLORES_ALLQU_AYLLU[["azul_oscuro"]],
    COLORES_ALLQU_AYLLU[["turquesa_oscuro"]]
  ))
  if (n <= length(base)) return(base[seq_len(n)])
  grDevices::colorRampPalette(base)(n)
}

paleta_allqu_series <- function(n = 6L) {
  n <- max(1L, as.integer(n))
  base <- unname(c(
    COLORES_ALLQU_AYLLU[["azul"]],
    COLORES_ALLQU_AYLLU[["turquesa"]],
    COLORES_ALLQU_AYLLU[["azul_oscuro"]],
    COLORES_ALLQU_AYLLU[["turquesa_oscuro"]],
    COLORES_ALLQU_AYLLU[["azul_medio"]],
    COLORES_ALLQU_AYLLU[["turquesa_medio"]]
  ))
  if (n <= length(base)) return(base[seq_len(n)])
  grDevices::colorRampPalette(base)(n)
}

escala_color_series_allqu <- function(n = 8L, ...) {
  ggplot2::scale_color_manual(values = paleta_allqu_series(n), ...)
}

escala_color_allqu <- function(n = 12L, ...) {
  ggplot2::scale_color_manual(values = paleta_allqu_series(n), ...)
}

escala_fill_allqu <- function(n = 12L, ...) {
  ggplot2::scale_fill_manual(values = paleta_allqu_categorias(n), ...)
}

escala_fill_continua_allqu <- function(...) {
  ggplot2::scale_fill_gradientn(
    colours = c(
      COLORES_ALLQU_AYLLU[["azul_muy_claro"]],
      COLORES_ALLQU_AYLLU[["azul_claro"]],
      COLORES_ALLQU_AYLLU[["turquesa_claro"]],
      COLORES_ALLQU_AYLLU[["turquesa"]],
      COLORES_ALLQU_AYLLU[["azul_oscuro"]]
    ),
    ...
  )
}

# Defaults defensivos: cualquier geom sin color explícito hereda la identidad Allqu Ayllu.
try(ggplot2::update_geom_defaults("point", list(colour = COLORES_ALLQU_AYLLU[["azul_medio"]])), silent = TRUE)
try(ggplot2::update_geom_defaults("line", list(colour = COLORES_ALLQU_AYLLU[["azul"]])), silent = TRUE)
try(ggplot2::update_geom_defaults("smooth", list(colour = COLORES_ALLQU_AYLLU[["azul_oscuro"]], fill = COLORES_ALLQU_AYLLU[["azul_claro"]])), silent = TRUE)
try(ggplot2::update_geom_defaults("histogram", list(fill = COLORES_ALLQU_AYLLU[["azul_claro"]], colour = COLORES_ALLQU_AYLLU[["azul_medio"]])), silent = TRUE)
try(ggplot2::update_geom_defaults("bar", list(fill = COLORES_ALLQU_AYLLU[["azul_claro"]], colour = COLORES_ALLQU_AYLLU[["azul_medio"]])), silent = TRUE)
try(ggplot2::update_geom_defaults("col", list(fill = COLORES_ALLQU_AYLLU[["azul_claro"]], colour = COLORES_ALLQU_AYLLU[["azul_medio"]])), silent = TRUE)
try(ggplot2::update_geom_defaults("boxplot", list(fill = COLORES_ALLQU_AYLLU[["azul_claro"]], colour = COLORES_ALLQU_AYLLU[["azul"]])), silent = TRUE)
try(ggplot2::update_geom_defaults("qq", list(colour = COLORES_ALLQU_AYLLU[["azul"]])), silent = TRUE)
try(ggplot2::update_geom_defaults("qq_line", list(colour = COLORES_ALLQU_AYLLU[["azul_oscuro"]])), silent = TRUE)
try(ggplot2::update_geom_defaults("hline", list(colour = COLORES_ALLQU_AYLLU[["azul_oscuro"]])), silent = TRUE)
try(ggplot2::update_geom_defaults("vline", list(colour = COLORES_ALLQU_AYLLU[["azul_oscuro"]])), silent = TRUE)
try(ggplot2::update_geom_defaults("errorbar", list(colour = COLORES_ALLQU_AYLLU[["azul"]])), silent = TRUE)

# ==========================================================
# v1.0.0. tema gráfico común para lectura en pantalla/web
# ==========================================================
tema_allqu_grafico <- function(base_size = 13) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.title = ggplot2::element_text(
        face = "bold", colour = COLORES_ALLQU_AYLLU[["azul_oscuro"]],
        size = base_size + 2, lineheight = 1.05, margin = ggplot2::margin(b = 7)
      ),
      plot.subtitle = ggplot2::element_text(
        colour = "#6B7780", size = base_size - 1,
        lineheight = 1.12, margin = ggplot2::margin(b = 13)
      ),
      plot.caption = ggplot2::element_text(
        colour = "#7A8790", size = base_size - 2, hjust = 0,
        margin = ggplot2::margin(t = 10)
      ),
      axis.title = ggplot2::element_text(size = base_size + 2.8, colour = "#315C7D", face = "bold"),
      axis.text = ggplot2::element_text(size = base_size + 1.8, colour = "#4A5560"),
      axis.text.x = ggplot2::element_text(margin = ggplot2::margin(t = 5)),
      axis.text.y = ggplot2::element_text(margin = ggplot2::margin(r = 5)),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "#E7EDF1", linewidth = .35),
      panel.grid.minor = ggplot2::element_blank(),
      panel.spacing = grid::unit(1.15, "lines"),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = ggplot2::element_text(face = "bold", colour = "#465863", size = base_size - 2),
      legend.text = ggplot2::element_text(colour = "#52636F", size = base_size - 2),
      legend.margin = ggplot2::margin(t = 8),
      plot.margin = ggplot2::margin(22, 30, 22, 22)
    )
}

# Patrón oro para barras: misma respiración, ancho y jerarquía en toda la suite.
tema_barras_allqu <- function(base_size = 13) {
  tema_allqu_grafico(base_size = base_size) +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank()
    )
}


# ----------------------------------------------------------
# CAPA PEDAGÓGICA CONTEXTUAL: INVESTIGACIÓN DE AULA (v1.1.0)
# No modifica el motor estadístico. Solo traduce cada procedimiento
# a un caso educativo y hace visibles alcance, límites y crecimiento.
# ----------------------------------------------------------
allqu_aula_ui <- function(procedimiento) {
  casos <- list(
    descriptivos = list(
      caso="Quiere describir cómo se distribuyen los resultados de una evaluación o una escala en su aula antes de plantear comparaciones.",
      pregunta="¿Cómo son los puntajes de este grupo y qué tan variables son?",
      base="Una fila por estudiante y al menos una variable que represente el resultado que desea describir.",
      aporta="Resume el centro, la dispersión, la forma de la distribución y posibles observaciones inusuales.",
      limite="Describe lo observado en el grupo. Por sí solo no demuestra efectos de una intervención ni relaciones causales.",
      crecer="Puede comparar subgrupos, momentos o relacionar el resultado con otras variables cuando su pregunta lo justifique."
    ),
    normalidad = list(
      caso="Antes de comparar o modelar resultados de su aula, quiere conocer la forma de los datos y detectar desviaciones relevantes.",
      pregunta="¿Qué características de la distribución debo considerar antes de elegir e interpretar un análisis?",
      base="La variable cuantitativa que analizará y, si corresponde, el grupo al que pertenece cada estudiante.",
      aporta="Integra evidencia gráfica y numérica sobre forma, asimetría, colas y casos extremos.",
      limite="Un valor p de Shapiro-Wilk no decide automáticamente qué prueba debe usar ni convierte los datos en 'buenos' o 'malos'.",
      crecer="Use esta revisión para justificar la elección del procedimiento y para examinar los supuestos específicos del análisis posterior."
    ),
    correlaciones = list(
      caso="Quiere estudiar si participación, autoeficacia, motivación u otra característica tienden a variar junto con un resultado educativo.",
      pregunta="¿Estas dos variables presentan una relación y qué forma tiene?",
      base="Una fila por estudiante y dos variables medidas en las mismas unidades de análisis.",
      aporta="Pearson resume relación lineal; Spearman resume asociación monotónica basada en rangos. La elección responde a la pregunta y estructura de los datos, no solo a normalidad.",
      limite="Una asociación no demuestra que aumentar una variable produzca cambios en la otra. Si hay mediciones repetidas, cambiar Pearson por Spearman no resuelve la dependencia.",
      crecer="Puede incorporar predictores adicionales mediante regresión o utilizar Hatun si existen mediciones repetidas o agrupamientos."
    ),
    comparaciones = list(
      caso="Aplicó una estrategia y quiere comparar grupos o las mediciones antes y después de los mismos estudiantes.",
      pregunta="¿Los grupos o momentos presentan diferencias y cuál es la magnitud observada?",
      base="Para antes/después: identificador y dos mediciones de las mismas personas. Para grupos independientes: resultado y variable de grupo.",
      aporta="Permite estimar diferencias, incertidumbre y, cuando corresponde, tamaño del efecto. La elección de Student, Welch o pruebas por rangos depende de condiciones concretas.",
      limite="Una diferencia antes/después sin grupo de comparación no permite atribuir el cambio exclusivamente a la intervención. Una prueba por rangos no es automáticamente una prueba de medianas.",
      crecer="Puede añadir un grupo de comparación, más momentos o varias aulas; esos diseños conducen a ANOVA mixto o modelos longitudinales/mixtos."
    ),
    asociaciones = list(
      caso="Quiere saber si dos características categóricas, por ejemplo participación alta/baja y aprobación/no aprobación, aparecen asociadas en su grupo.",
      pregunta="¿La distribución de una categoría cambia según la otra?",
      base="Una fila por estudiante y dos variables categóricas bien definidas.",
      aporta="χ² o Fisher permiten evaluar asociación; los residuos ayudan a localizar qué combinaciones contribuyen al patrón y V de Cramér resume magnitud.",
      limite="La asociación entre categorías no demuestra causalidad y puede depender de cómo se definieron las categorías.",
      crecer="Puede mejorar la medición, ampliar la muestra o modelar un resultado categórico con regresión si necesita considerar otros predictores."
    ),
    regresion = list(
      caso="Quiere estudiar conjuntamente qué relación presentan horas de estudio, autoeficacia, asistencia u otros predictores con un resultado de aprendizaje.",
      pregunta="¿Qué relación presenta cada predictor con el resultado teniendo en cuenta los demás predictores incluidos?",
      base="Una fila por unidad de análisis, un resultado y predictores con codificación y categorías de referencia claramente definidas.",
      aporta="Permite estimar asociaciones ajustadas, incertidumbre y capacidad explicativa/predictiva del modelo según su tipo.",
      limite="En diseños observacionales, un predictor estadístico no constituye necesariamente una causa. Los coeficientes dependen de la especificación del modelo.",
      crecer="Puede mejorar temporalidad y control del diseño, replicar en otras aulas o utilizar modelos mixtos cuando existan medidas repetidas o agrupamientos."
    )
  )
  z <- casos[[procedimiento]]
  if (is.null(z)) return(NULL)
  tags$details(
    class="aula-ayuda-plegable",
    tags$summary(strong("Ver un ejemplo de investigación de aula")),
    div(class="aula-ayuda-contenido",
      p(strong("Un caso posible. "), z$caso),
      p(strong("La pregunta. "), z$pregunta),
      p(strong("Qué necesitaría en mi base. "), z$base),
      p(strong("Qué podría averiguar. "), z$aporta),
      p(strong("Qué no podría afirmar. "), z$limite),
      p(strong("¿Cómo podría crecer este estudio? "), z$crecer),
      div(class="aula-dos-caminos",
        span(strong("Crecer metodológicamente:"), " fortalecer diseño, medición o estructura del estudio."),
        br(),
        span(strong("Crecer en autonomía con R:"), " después del análisis, use “Reproducir en R” si desea continuar directamente en R.")
      )
    )
  )
}


# ==========================================================
# v1.2.0. Resultado principal visible y frase APA lista para copiar
# ==========================================================

# p_texto_apa() vive ahora en R/formato_apa.R (común a toda la suite).

# Tarjeta destacada que abre la pestaña Resumen de Relaciones.
resultado_principal_correlacion_ui <- function(r) {
  if (is.null(r) || is.null(r$matriz)) return(NULL)
  simbolo <- if (identical(r$metodo, "pearson")) "r" else "rs"
  if (identical(r$modo %||% "dos", "dos")) {
    coef <- r$matriz[1, 2]
    pval <- r$pmat[1, 2]
    gl <- r$n - 2
    etiquetas <- if (length(r$etiquetas)) r$etiquetas else r$variables
    ic_txt <- ""
    if (identical(r$metodo, "pearson") && is.finite(coef) && r$n > 3) {
      z <- atanh(coef); se <- 1 / sqrt(r$n - 3)
      ic_txt <- paste0(", IC 95 % [", formato_num_apa(tanh(z - 1.96 * se), 2), ", ",
                       formato_num_apa(tanh(z + 1.96 * se), 2), "]")
    }
    significativa <- is.finite(pval) && pval < .05
    descripcion <- paste0("Relación ", direccion_correlacion(coef), " de magnitud ", magnitud_correlacion(coef))
    frase <- paste0(
      if (significativa) "Se encontró una correlación " else "No se encontró evidencia suficiente de una correlación distinta de cero; la correlación observada fue ",
      direccion_correlacion(coef), " y ", magnitud_correlacion(coef),
      " entre ", etiquetas[1], " y ", etiquetas[2], ", ",
      simbolo, "(", gl, ") = ", formato_num_apa(coef, 2), ", ", p_texto_apa(pval), ic_txt, "."
    )
    return(htmltools::div(
      class = "resultado-principal",
      htmltools::div(class = "resultado-principal-cifras",
        htmltools::div(class = "resultado-cifra", htmltools::span(class = "resultado-cifra-valor", paste0(simbolo, " = ", formato_num_apa(coef, 2))), htmltools::span(class = "resultado-cifra-nombre", "Coeficiente")),
        htmltools::div(class = "resultado-cifra", htmltools::span(class = "resultado-cifra-valor", p_texto_apa(pval)), htmltools::span(class = "resultado-cifra-nombre", "Significación")),
        htmltools::div(class = "resultado-cifra", htmltools::span(class = "resultado-cifra-valor", paste0("n = ", r$n)), htmltools::span(class = "resultado-cifra-nombre", "Casos analizados"))
      ),
      htmltools::p(class = "resultado-principal-lectura", htmltools::strong(paste0(descripcion, ".")),
                   if (significativa) " Es estadísticamente significativa (p < .05)." else " No es estadísticamente significativa (p ≥ .05)."),
      frase_apa_ui(frase)
    ))
  }
  m <- r$matriz; diag(m) <- NA_real_
  pm <- r$pmat
  sup <- upper.tri(m)
  n_pares <- sum(sup)
  n_sig <- sum(is.finite(pm[sup]) & pm[sup] < .05)
  idx <- which(abs(m) == max(abs(m[sup]), na.rm = TRUE) & sup, arr.ind = TRUE)
  fuerte <- if (nrow(idx)) paste0(rownames(m)[idx[1, 1]], " con ", colnames(m)[idx[1, 2]], " (", simbolo, " = ", formato_num_apa(m[idx[1, 1], idx[1, 2]], 2), ")") else "sin datos"
  htmltools::div(
    class = "resultado-principal",
    htmltools::div(class = "resultado-principal-cifras",
      htmltools::div(class = "resultado-cifra", htmltools::span(class = "resultado-cifra-valor", n_pares), htmltools::span(class = "resultado-cifra-nombre", "Pares de variables")),
      htmltools::div(class = "resultado-cifra", htmltools::span(class = "resultado-cifra-valor", n_sig), htmltools::span(class = "resultado-cifra-nombre", "Significativos (p < .05)")),
      htmltools::div(class = "resultado-cifra", htmltools::span(class = "resultado-cifra-valor", paste0("n = ", r$n)), htmltools::span(class = "resultado-cifra-nombre", "Casos analizados"))
    ),
    htmltools::p(class = "resultado-principal-lectura", htmltools::strong("Relación más fuerte: "), fuerte, ". Revise la pestaña Tabla para ver todas las correlaciones.")
  )
}

# Frase APA con botón para copiar al portapapeles.
frase_apa_ui <- function(frase) {
  htmltools::div(
    class = "frase-apa",
    htmltools::div(class = "frase-apa-cabecera",
      htmltools::strong("Frase para su informe (APA)"),
      htmltools::tags$button(type = "button", class = "btn btn-outline-primary btn-sm frase-apa-copiar",
        onclick = "var t=this.closest('.frase-apa').querySelector('.frase-apa-texto').innerText;navigator.clipboard&&navigator.clipboard.writeText(t);this.innerText='Copiada';var b=this;setTimeout(function(){b.innerText='Copiar';},1800);",
        "Copiar")),
    htmltools::p(class = "frase-apa-texto", frase),
    htmltools::tags$small(class = "text-muted", "Revísela y adáptela a su redacción. Ponga en cursiva r, p y n según APA.")
  )
}
