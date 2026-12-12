# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

leer_base_yupaq <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls")) return(as.data.frame(readxl::read_excel(path)))
  if (ext == "csv") return(as.data.frame(vroom::vroom(path, delim = ",", show_col_types = FALSE, progress = FALSE)))
  if (ext %in% c("txt", "tsv")) return(as.data.frame(vroom::vroom(path, delim = "\t", show_col_types = FALSE, progress = FALSE)))
  if (ext %in% c("sav", "zsav", "por")) return(as.data.frame(haven::read_sav(path)))
  if (ext == "dta") return(as.data.frame(haven::read_dta(path)))
  stop("Formato no compatible.")
}

num <- function(x) suppressWarnings(as.numeric(as.character(x)))

alpha_manual <- function(dat) {
  x <- as.data.frame(lapply(dat, num))
  x <- x[stats::complete.cases(x), , drop = FALSE]
  k <- ncol(x)
  if (k < 2 || nrow(x) < 3) return(NA_real_)
  vars <- vapply(x, stats::var, numeric(1), na.rm = TRUE)
  total <- rowSums(x)
  vt <- stats::var(total, na.rm = TRUE)
  if (!is.finite(vt) || vt <= 0) return(NA_real_)
  (k / (k - 1)) * (1 - sum(vars, na.rm = TRUE) / vt)
}

interpretar_coef <- function(x) {
  if (!is.finite(x)) return("No estimable")
  if (x < 0) return("Coeficiente negativo: revise codificación, estructura y correspondencia de los ítems")
  if (x < .60) return("Consistencia observada relativamente baja; requiere revisión contextual")
  if (x < .70) return("Consistencia observada moderada; interprétela junto con otras evidencias")
  if (x < .80) return("Consistencia observada relativamente alta; no demuestra unidimensionalidad ni validez")
  if (x < .90) return("Consistencia observada alta; no demuestra unidimensionalidad ni validez")
  "Consistencia observada muy alta; revise también posible redundancia entre ítems"
}

semaforo_antecedentes <- function(df) {
  if (is.null(df) || !nrow(df)) return(list(nivel="rojo", titulo="Antecedentes no registrados", detalle="Aún no se han registrado estudios psicométricos previos."))
  contenido <- any(df$contenido %in% TRUE)
  estructura <- any(df$afe %in% TRUE | df$afc %in% TRUE)
  confiab <- any(df$confiabilidad %in% TRUE)
  relaciones <- any(df$convergente %in% TRUE | df$discriminante %in% TRUE | df$criterio %in% TRUE)
  n <- sum(c(contenido, estructura, confiab, relaciones))
  if (n >= 3) return(list(nivel="verde", titulo="Antecedentes amplios", detalle=paste0(n, " de 4 fuentes centrales de evidencia están representadas en los antecedentes registrados.")))
  if (n == 2) return(list(nivel="amarillo", titulo="Antecedentes parciales", detalle="Se registraron dos fuentes centrales. La interpretación requiere cautela y debe considerar las evidencias ausentes."))
  list(nivel="rojo", titulo="Antecedentes insuficientes", detalle="Una sola fuente de evidencia, o ninguna, no permite sostener por sí sola un argumento de validez.")
}

riesgo_desarrollo <- function(input) {
  puntos <- 0
  maxp <- 12
  puntos <- puntos + ifelse((input$anos_constructo %||% 0) >= 2, 2, ifelse((input$anos_constructo %||% 0) >= 1, 1, 0))
  puntos <- puntos + 2 * isTRUE(input$formacion_especializada)
  puntos <- puntos + 2 * isTRUE(input$publicaciones_constructo)
  puntos <- puntos + 1 * isTRUE(input$proyectos_constructo)
  puntos <- puntos + 1 * isTRUE(input$experiencia_profesional)
  puntos <- puntos + 2 * isTRUE(input$especialista_equipo)
  puntos <- puntos + 1 * ((input$fuentes_especializadas %||% 0) >= 20)
  puntos <- puntos + 1 * isTRUE(input$revision_instrumentos)
  if (isTRUE(input$solo_interes) && puntos <= 2) {
    return(list(nivel="rojo", puntos=puntos, texto="El desarrollo parece apoyarse principalmente en el interés por el tema, sin suficiente especialización documentada. Las evidencias estadísticas posteriores no compensan esta debilidad."))
  }
  prop <- puntos / maxp
  if (prop >= .67) return(list(nivel="verde", puntos=puntos, texto="El proceso declarado presenta varias condiciones favorables para continuar, sin que ello sustituya la evaluación psicométrica."))
  if (prop >= .42) return(list(nivel="amarillo", puntos=puntos, texto="El proceso presenta una madurez intermedia. Conviene fortalecer los criterios no cumplidos antes de considerar consolidado el instrumento."))
  list(nivel="rojo", puntos=puntos, texto="El proceso de desarrollo presenta debilidades importantes. Se recomienda fortalecer la especialización, la fundamentación y el desarrollo antes de interpretar análisis psicométricos como evidencia suficiente.")
}

prompt_ia_yupaq <- paste(
  "Analiza exclusivamente el texto proporcionado. No infieras información que no aparezca explícitamente.",
  "Identifica y clasifica la información psicométrica reportada sobre el instrumento.",
  "Devuelve una tabla con: tipo de evidencia, indicador, valor numérico, población o muestra si se informa, y un fragmento breve que permita verificar el dato en el texto original.",
  "Considera: validez de contenido, jueces, V de Aiken, IVC, CVR, pilotaje, procesos de respuesta, AFE, KMO, Bartlett, método de extracción, rotación, número de factores, varianza explicada, comunalidades, cargas factoriales, AFC, chi-cuadrado, gl, CFI, TLI, RMSEA, intervalo de confianza del RMSEA, SRMR, AIC, BIC, alfa, omega, ICC, test-retest, evidencia convergente, discriminante, criterio e invariancia.",
  "Cuando una evidencia no aparezca, escribe: No identificada en el texto proporcionado.",
  "No concluyas que el instrumento es válido ni confiable. Solo organiza la información reportada.",
  sep="\n\n"
)


# Presentación y exportación común de resultados v1.0.39.
asteriscos_p_yupaq <- function(p) {
  if (length(p) == 0 || is.na(p) || !is.finite(p)) return("")
  if (p < .001) return("***")
  if (p < .01) return("**")
  if (p < .05) return("*")
  ""
}

p_apa_tabla_yupaq <- function(p) {
  if (length(p) == 0 || is.na(p) || !is.finite(p)) return("")
  base <- if (p < .001) "< .001" else sub("^0", "", sprintf("%.3f", p))
  paste0(base, asteriscos_p_yupaq(p))
}

es_columna_p_yupaq <- function(nm) {
  limpio <- tolower(gsub("[^a-z0-9]", "", nm))
  limpio %in% c("p", "pvalue", "pvalor", "padj", "pajustada", "pajustado")
}

yupaq_tabla_apa <- function(x) {
  z <- as.data.frame(x, check.names = FALSE)
  for (nm in names(z)) {
    if (is.numeric(z[[nm]]) && es_columna_p_yupaq(nm)) {
      z[[nm]] <- vapply(z[[nm]], p_apa_tabla_yupaq, character(1))
    } else if (is.numeric(z[[nm]])) {
      z[[nm]] <- round(z[[nm]], 3)
    }
  }
  z
}
yupaq_dt_apa <- function(x) {
  DT::datatable(
    yupaq_tabla_apa(x),
    rownames = FALSE,
    class = "display compact tabla-apa",
    width = "100%",
    options = list(
      dom = "t",
      ordering = FALSE,
      paging = FALSE,
      searching = FALSE,
      info = FALSE,
      autoWidth = FALSE,
      scrollX = FALSE
    )
  )
}
yupaq_word <- function(tabla, file, titulo, referencias = character(), paquetes = character(), tablas_extra = list()) {
  if (!requireNamespace("officer", quietly = TRUE)) stop("Para exportar a Word instale el paquete officer.")
  if (!requireNamespace("flextable", quietly = TRUE)) stop("Para exportar tablas APA a Word instale el paquete flextable.")
  agregar_tabla <- function(doc, tabla, subtitulo = NULL) {
    tab <- yupaq_tabla_apa(tabla)
    if (!is.null(subtitulo) && nzchar(subtitulo)) doc <- officer::body_add_par(doc, subtitulo, style = "heading 2")
    ft <- flextable::flextable(tab)
    ft <- flextable::border_remove(ft)
    borde <- officer::fp_border(color = "#20252B", width = 1)
    ft <- flextable::hline_top(ft, border = borde, part = "header")
    ft <- flextable::hline_bottom(ft, border = borde, part = "header")
    if (nrow(tab) > 0) ft <- flextable::hline_bottom(ft, border = borde, part = "body")
    ft <- flextable::autofit(ft)
    ft <- flextable::align(ft, j = 1, align = "left", part = "all")
    num <- which(vapply(tab, is.numeric, logical(1)))
    if (length(num)) ft <- flextable::align(ft, j = num, align = "right", part = "all")
    flextable::body_add_flextable(doc, ft)
  }
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, paste0("Allqu Ayllu v", get0("ALLQU_AYLLU_VERSION", ifnotfound="1.0.35")), style = "Normal")
  doc <- officer::body_add_par(doc, titulo, style = "heading 1")
  doc <- agregar_tabla(doc, tabla)
  if (length(tablas_extra)) {
    if (is.null(names(tablas_extra))) names(tablas_extra) <- paste("Tabla adicional", seq_along(tablas_extra))
    for (nm in names(tablas_extra)) if (!is.null(tablas_extra[[nm]])) doc <- agregar_tabla(doc, tablas_extra[[nm]], nm)
  }
  doc <- officer::body_add_par(doc, "Nota. Resultados generados por Yupaq Allqu. La interpretación final corresponde al investigador.", style = "Normal")
  if (exists("allqu_agregar_referencias_word", mode="function")) doc <- allqu_agregar_referencias_word(doc, referencias, paquetes)
  print(doc, target = file)
}
yupaq_excel <- function(tabla, file) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) stop("Para exportar a Excel instale el paquete openxlsx.")
  if (is.list(tabla) && !is.data.frame(tabla)) {
    z <- lapply(tabla, yupaq_tabla_apa)
    if (is.null(names(z))) names(z) <- paste0("Tabla_", seq_along(z))
    names(z) <- substr(make.names(names(z), unique=TRUE), 1, 31)
    openxlsx::write.xlsx(z, file, overwrite = TRUE)
  } else openxlsx::write.xlsx(yupaq_tabla_apa(tabla), file, overwrite = TRUE)
}
