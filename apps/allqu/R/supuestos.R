# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ==========================================================
# SUBSISTEMA TRANSVERSAL: DIAGNÓSTICO METODOLÓGICO
# Allqu v1.9
# Recibe resultados ya calculados por los módulos y los
# organiza para consulta y exportación. No recalcula pruebas.
# ==========================================================

crear_fila_detalle_supuesto <- function(
  supuesto,
  prueba = "",
  evidencia = "",
  criterio = "",
  estado = "No evaluable",
  interpretacion = "",
  efecto = "",
  datos_complementarios = NULL
) {
  list(
    supuesto = supuesto,
    prueba = prueba,
    evidencia = evidencia,
    criterio = criterio,
    estado = estado,
    interpretacion = interpretacion,
    efecto = efecto,
    datos_complementarios = datos_complementarios
  )
}

estado_texto_supuesto <- function(estado) {
  switch(
    as.character(estado),
    verde = "Dentro del criterio esperado",
    amarillo = "Requiere revisión",
    rojo = "Fuera del criterio esperado",
    "No evaluable"
  )
}

acciones_detalle_supuestos_ui <- function(ns) {
  tags$details(
    class = "detalle-supuestos-panel",
    tags$summary("Comprender los supuestos"),
    div(
      class = "detalle-supuestos-contenido",
      uiOutput(ns("detalle_supuestos")),
      div(
        class = "opciones-informe-diagnostico",
        checkboxInput(
          ns("incluir_graficos_diagnosticos"),
          "Incluir gráficos diagnósticos en el Word",
          value = FALSE
        ),
        downloadButton(
          ns("descargar_detalle_supuestos"),
          "📄 Descargar informe de diagnóstico metodológico",
          class = "btn btn-outline-primary boton-detalle-supuesto"
        )
      )
    )
  )
}

detalle_supuestos_ui <- function(detalles, nota = NULL) {
  if (is.null(detalles) || length(detalles) == 0) {
    return(div(class = "alert alert-secondary", "No hay detalles disponibles para este análisis."))
  }

  principal <- data.frame(
    Supuesto = vapply(detalles, function(d) d$supuesto %||% "", character(1)),
    `Prueba o evidencia` = vapply(detalles, function(d) paste0(d$prueba %||% "", if (nzchar(d$prueba %||% "") && nzchar(d$evidencia %||% "")) ": " else "", d$evidencia %||% ""), character(1)),
    `Referencia para interpretar` = vapply(detalles, function(d) d$criterio %||% "", character(1)),
    Estado = vapply(detalles, function(d) estado_texto_supuesto(d$estado), character(1)),
    `Qué significa` = vapply(detalles, function(d) d$interpretacion %||% "", character(1)),
    `Posible efecto en el análisis` = vapply(detalles, function(d) d$efecto %||% "", character(1)),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  complementos <- list()
  for (i in seq_along(detalles)) {
    d <- detalles[[i]]
    if (!is.null(d$datos_complementarios) && nrow(d$datos_complementarios) > 0) {
      complementos[[length(complementos) + 1L]] <- tagList(
        h5(paste0("Datos complementarios · ", d$supuesto)),
        allqu_tabla_apa_ui(
          as.data.frame(d$datos_complementarios, check.names = FALSE),
          nota = "Estos datos complementan el diagnóstico y deben interpretarse junto con el supuesto correspondiente."
        )
      )
    }
  }

  tagList(
    allqu_tabla_apa_ui(
      principal,
      nota = nota %||% "Los criterios son referencias para interpretar las condiciones del análisis. No constituyen reglas automáticas de selección o descarte."
    ),
    complementos
  )
}

agregar_tabla_apa_docx <- function(doc, tabla, numero, titulo) {
  doc <- officer::body_add_fpar(
    doc,
    officer::fpar(officer::ftext(paste0("Tabla ", numero), officer::fp_text(bold = TRUE)))
  )
  doc <- officer::body_add_fpar(
    doc,
    officer::fpar(officer::ftext(titulo, officer::fp_text(italic = TRUE)))
  )
  ft <- flextable::flextable(tabla)
  ft <- flextable::theme_booktabs(ft)
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::align(ft, align = "center", part = "header")
  ft <- flextable::autofit(ft)
  flextable::body_add_flextable(doc, ft)
}

agregar_figura_docx <- function(doc, grafico, numero, carpeta_temporal) {
  if (is.null(grafico$plot)) return(doc)
  ruta <- file.path(carpeta_temporal, paste0("figura_", numero, ".png"))
  ggplot2::ggsave(ruta, plot = grafico$plot, width = 7.2, height = 5.0, dpi = 300)
  doc <- officer::body_add_fpar(
    doc,
    officer::fpar(officer::ftext(paste0("Figura ", numero), officer::fp_text(bold = TRUE)))
  )
  doc <- officer::body_add_fpar(
    doc,
    officer::fpar(officer::ftext(grafico$titulo, officer::fp_text(italic = TRUE)))
  )
  officer::body_add_img(doc, src = ruta, width = 6.8, height = 4.7)
}

exportar_informe_diagnostico_word <- function(
  detalles,
  archivo,
  titulo = "Informe de diagnóstico metodológico",
  analisis = "Análisis estadístico",
  variables = "",
  decision = NULL,
  graficos = list(),
  incluir_graficos = FALSE
) {
  if (!requireNamespace("officer", quietly = TRUE) ||
      !requireNamespace("flextable", quietly = TRUE)) {
    stop("Para exportar a Word instala officer y flextable.")
  }

  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, titulo, style = "heading 1")
  doc <- officer::body_add_par(doc, paste0("Análisis: ", analisis), style = "Normal")
  doc <- officer::body_add_par(doc, paste0("Variables: ", variables), style = "Normal")
  doc <- officer::body_add_par(doc, paste0("Fecha: ", format(Sys.Date(), "%d/%m/%Y")), style = "Normal")
  doc <- officer::body_add_par(doc, paste0("Allqu Ayllu v", get0("ALLQU_AYLLU_VERSION", ifnotfound="1.0.35")), style = "Normal")

  resumen <- data.frame(
    Supuesto = vapply(detalles, `[[`, character(1), "supuesto"),
    Estado = vapply(detalles, function(x) estado_texto_supuesto(x$estado), character(1)),
    Evidencia = vapply(detalles, `[[`, character(1), "evidencia"),
    `Criterio esperado` = vapply(detalles, `[[`, character(1), "criterio"),
    check.names = FALSE
  )
  doc <- officer::body_add_par(doc, "Resumen del diagnóstico", style = "heading 1")
  doc <- agregar_tabla_apa_docx(doc, resumen, 1, "Resumen del cumplimiento de los supuestos del análisis")

  numero_tabla <- 2
  for (d in detalles) {
    doc <- officer::body_add_par(doc, d$supuesto, style = "heading 1")
    doc <- officer::body_add_par(doc, "¿Qué se evaluó?", style = "heading 2")
    doc <- officer::body_add_par(doc, paste0(d$prueba, "."), style = "Normal")
    doc <- officer::body_add_par(doc, "Resultado y criterio esperado", style = "heading 2")
    tabla <- data.frame(
      Elemento = c("Resultado", "Criterio esperado", "Estado"),
      Detalle = c(d$evidencia, d$criterio, estado_texto_supuesto(d$estado)),
      check.names = FALSE
    )
    doc <- agregar_tabla_apa_docx(doc, tabla, numero_tabla, paste0("Evidencia para ", tolower(d$supuesto)))
    numero_tabla <- numero_tabla + 1
    doc <- officer::body_add_par(doc, "Interpretación", style = "heading 2")
    doc <- officer::body_add_par(doc, d$interpretacion, style = "Normal")
    doc <- officer::body_add_par(doc, "Posible efecto sobre el análisis", style = "heading 2")
    doc <- officer::body_add_par(doc, d$efecto, style = "Normal")

    if (!is.null(d$datos_complementarios) && nrow(d$datos_complementarios) > 0) {
      doc <- agregar_tabla_apa_docx(
        doc,
        d$datos_complementarios,
        numero_tabla,
        paste0("Datos complementarios para ", tolower(d$supuesto))
      )
      numero_tabla <- numero_tabla + 1
    }
  }

  if (!is.null(decision) && nzchar(decision)) {
    doc <- officer::body_add_par(doc, "Decisiones metodológicas", style = "heading 1")
    doc <- officer::body_add_par(doc, decision, style = "Normal")
  }

  if (isTRUE(incluir_graficos) && length(graficos) > 0) {
    doc <- officer::body_add_par(doc, "Gráficos diagnósticos", style = "heading 1")
    carpeta_temporal <- tempfile("allqu_graficos_")
    dir.create(carpeta_temporal, recursive = TRUE)
    on.exit(unlink(carpeta_temporal, recursive = TRUE, force = TRUE), add = TRUE)
    for (i in seq_along(graficos)) {
      doc <- agregar_figura_docx(doc, graficos[[i]], i, carpeta_temporal)
    }
  }

  doc <- officer::body_add_par(doc, "Observación metodológica", style = "heading 1")
  doc <- officer::body_add_par(
    doc,
    paste(
      "Este informe documenta la evidencia utilizada para evaluar los supuestos del análisis.",
      "Una alerta no invalida automáticamente el procedimiento y debe interpretarse junto con",
      "el diseño, los gráficos, la magnitud de las desviaciones y la literatura metodológica.",
      "Allqu aporta evidencia para la toma de decisiones, pero no sustituye el juicio del investigador."
    ),
    style = "Normal"
  )
  print(doc, target = archivo)
}


opciones_allqu_supuestos_ui <- function(tipo, prueba = NULL) {
  tipo <- as.character(tipo %||% "")
  prueba <- tolower(as.character(prueba %||% ""))

  titulo <- "¿Qué puede hacer dentro de Allqu Ayllu?"
  items <- switch(
    tipo,
    normalidad = c(
      "Si la desviación de normalidad es leve, revise también el histograma, el gráfico Q-Q, los atípicos y el tamaño de la muestra antes de cambiar de análisis.",
      "En Relaciones puede usar Spearman cuando una relación monotónica sea adecuada y Pearson resulte poco defendible por la distribución o los valores extremos.",
      "En Comparaciones, Allqu puede proponer Mann-Whitney o Kruskal-Wallis para grupos independientes y Wilcoxon o Friedman para medidas relacionadas cuando la normalidad requerida no sea defendible.",
      "La normalidad no es un requisito general de chi-cuadrado, Fisher, regresión logística, regresión ordinal ni regresión multinomial. Cada uno tiene otros supuestos que Allqu revisa por separado."
    ),
    correlacion = if (grepl("spearman", prueba)) c(
      "Spearman no exige normalidad bivariada ni una relación lineal. Sí requiere que la relación que desea resumir sea monotónica y que las observaciones sean independientes.",
      "Revise el diagrama de dispersión: una forma curva no monotónica puede hacer que una correlación por rangos resulte poco informativa.",
      "Si su pregunta requiere controlar otras variables o predecir un resultado, continúe en Modelar y predecir en lugar de forzar una correlación."
    ) else c(
      "Si la normalidad o la presencia de extremos hacen poco defendible Pearson, puede volver a configurar el análisis y elegir Spearman.",
      "Si la relación no es aproximadamente lineal, revise el gráfico. Spearman puede servir cuando el patrón es monotónico, pero no corrige una relación sin forma monotónica.",
      "Si necesita controlar otros predictores, use Modelar y predecir."
    ),
    comparacion = if (grepl("welch", prueba)) c(
      "Welch no requiere igualdad de varianzas. Una alerta de homogeneidad no obliga a abandonar esta prueba.",
      "La normalidad sigue siendo relevante para la inferencia paramétrica, especialmente con muestras pequeñas o valores extremos. Allqu también dispone de rutas no paramétricas cuando corresponda al diseño.",
      "Mantenga la decisión basada en el diseño, los gráficos, el tamaño de la muestra y la magnitud de la desviación, no en un único p-valor."
    ) else if (grepl("mann|kruskal|wilcoxon|friedman", prueba)) c(
      "La prueba seleccionada no exige normalidad de la variable como una prueba paramétrica clásica. No necesita cambiarla solo porque Shapiro-Wilk sea significativo.",
      "Estas pruebas tienen sus propios requisitos, como independencia en grupos independientes y emparejamiento correcto en medidas relacionadas.",
      "Para interpretar diferencias específicamente como diferencias de medianas, revise también la forma de las distribuciones y el contexto del diseño."
    ) else c(
      "Si falla la homogeneidad de varianzas en grupos independientes, Allqu dispone de t de Welch o ANOVA de Welch, según el número de grupos.",
      "Si la normalidad relevante no es defendible, Allqu puede proponer Mann-Whitney, Kruskal-Wallis, Wilcoxon o Friedman según el diseño.",
      "No cambie de prueba por una sola alerta: revise el gráfico Q-Q, atípicos, tamaños de grupo y magnitud de la desviación."
    ),
    asociacion = if (grepl("fisher", prueba)) c(
      "Fisher no depende de la aproximación de frecuencias esperadas del chi-cuadrado. Por eso Allqu lo utiliza cuando esa aproximación no es adecuada y el cálculo es posible.",
      "Ni chi-cuadrado ni Fisher requieren normalidad de variables numéricas: trabajan con frecuencias de categorías.",
      "Si hay demasiadas categorías con muy pocos casos, considere si algunas categorías pueden reagruparse por una razón sustantiva, nunca solo para obtener significación."
    ) else c(
      "Chi-cuadrado no requiere normalidad. Su diagnóstico clave en Allqu son las frecuencias esperadas.",
      "Si las frecuencias esperadas son demasiado pequeñas, Allqu intenta calcular la prueba exacta de Fisher cuando es posible.",
      "Si persisten celdas muy escasas, revise la codificación o una posible reagrupación con fundamento teórico."
    ),
    regresion_lineal = c(
      "La normalidad relevante es la de los residuos, no la de cada predictor por separado. Revise el gráfico Q-Q junto con Shapiro-Wilk.",
      "Si hay heterocedasticidad, Allqu la señala; la versión actual no sustituye automáticamente los errores estándar por una variante robusta. Puede revisar especificación, valores extremos y la escala del resultado antes de interpretar.",
      "Si la falta de independencia proviene de mediciones repetidas o estudiantes agrupados en aulas, use Hatun Allqu y considere un modelo mixto.",
      "Si la variable resultado es realmente binaria, ordinal o nominal, cambie al modelo correspondiente en Modelar y predecir en vez de forzar una regresión lineal."
    ),
    regresion_logistica = c(
      "La regresión logística no exige normalidad ni homocedasticidad de los residuos como la regresión lineal.",
      "Si aparecen pocos casos en la categoría menos frecuente, reduzca la complejidad solo si es metodológicamente justificable y revise la amplitud de los intervalos de confianza.",
      "Si las observaciones están agrupadas o repetidas, la independencia puede no sostenerse; Hatun Allqu ofrece modelos mixtos para estructuras agrupadas cuando el resultado y el modelo sean compatibles con esa ruta.",
      "Revise colinealidad y observaciones influyentes antes de interpretar los OR."
    ),
    regresion_ordinal = c(
      "La regresión ordinal no exige normalidad de la variable dependiente. El orden de las categorías debe ser sustantivamente correcto.",
      "El supuesto específico es la proporcionalidad de odds. Si la prueba nominal alerta una posible violación, el OR común puede no resumir adecuadamente el efecto a través de todos los puntos de corte.",
      "Allqu Ayllu no ejecuta automáticamente una segunda estimación para diagnosticar odds proporcionales, porque ese paso puede ser exigente y comprometer la estabilidad de la sesión. El código R visible muestra cómo revisarlo por separado. Si existe evidencia de incumplimiento, reporte la limitación o reconsidere el modelo con apoyo metodológico.",
      "Si las categorías no tienen un orden real, use regresión multinomial."
    ),
    regresion_multinomial = c(
      "La regresión multinomial no exige normalidad ni proporcionalidad de odds.",
      "Su principal alerta práctica en Allqu es disponer de suficiente información para el número de categorías y parámetros estimados.",
      "Si algunas categorías tienen muy pocos casos, revise si la clasificación es sustantivamente necesaria. No fusione categorías únicamente para mejorar un resultado estadístico.",
      "Si las categorías sí tienen un orden real y defendible, la regresión ordinal puede ser una opción más parsimoniosa."
    ),
    c("Revise la alerta junto con el diseño, los gráficos y la prueba utilizada. Allqu Ayllu evita tratar un supuesto como una regla automática de aprobado o desaprobado.")
  )

  div(
    class = "opciones-allqu-supuestos",
    h4(titulo),
    tags$ul(lapply(items, tags$li))
  )
}


# Compatibilidad con la API experimental anterior.
exportar_detalle_supuestos_word <- function(detalles, archivo, titulo = "Detalle de los supuestos") {
  exportar_informe_diagnostico_word(detalles, archivo, titulo = titulo)
}

# Funciones nominales para mantener una API clara y extensible.
detalle_homogeneidad <- function(...) crear_fila_detalle_supuesto(...)
detalle_normalidad <- function(...) crear_fila_detalle_supuesto(...)
detalle_esfericidad <- function(...) crear_fila_detalle_supuesto(...)
detalle_linealidad <- function(...) crear_fila_detalle_supuesto(...)
detalle_colinealidad <- function(...) crear_fila_detalle_supuesto(...)
detalle_residuos <- function(...) crear_fila_detalle_supuesto(...)
detalle_homocedasticidad <- function(...) crear_fila_detalle_supuesto(...)
detalle_independencia <- function(...) crear_fila_detalle_supuesto(...)
