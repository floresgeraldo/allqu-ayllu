# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

leer_base_hatun <- function(ruta, nombre) {
  ext <- tolower(tools::file_ext(nombre))
  tryCatch(
    switch(
      ext,
      csv = vroom::vroom(ruta, delim = ",", show_col_types = FALSE, progress = FALSE),
      xlsx = readxl::read_excel(ruta),
      xls = readxl::read_excel(ruta),
      sav = haven::read_sav(ruta),
      dta = haven::read_dta(ruta),
      stop("Formato no admitido. Use CSV, XLSX, XLS, SAV o DTA.")
    ) |>
      as.data.frame(check.names = FALSE),
    error = function(e) {
      stop(
        paste0(
          "No se pudo leer el archivo '", nombre,
          "'. Verifique que el formato corresponda a su extensión y que el archivo no esté dañado."
        ),
        call. = FALSE
      )
    }
  )
}

limpiar_nombres_hatun <- function(x) {
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_|_$", "", x)
}

es_numerica_analizable <- function(x) {
  is.numeric(x) && sum(is.finite(x)) >= 3 && length(unique(x[is.finite(x)])) >= 2
}

es_categorica_analizable <- function(x) {
  y <- x[!is.na(x)]
  length(y) >= 3 && length(unique(y)) >= 2
}

variables_numericas <- function(datos) {
  names(datos)[vapply(datos, es_numerica_analizable, logical(1))]
}

variables_categoricas <- function(datos) {
  names(datos)[vapply(datos, es_categorica_analizable, logical(1)) & !vapply(datos, es_numerica_analizable, logical(1))]
}

variables_id_candidatas <- function(datos) {
  n <- nrow(datos)
  vars <- names(datos)
  nombre_id <- grepl("(^id$|^id_|_id$|codigo|código|participante|sujeto|persona|case)", 
                     tolower(iconv(vars, to="ASCII//TRANSLIT")), perl=TRUE)
  por_clase <- vapply(datos, function(x) {
    # Un identificador inferido debe ser no numérico. Variables numéricas casi
    # únicas (Pretest, Posttest, Rendimiento) NO deben convertirse en IDs.
    if (is.numeric(x) || is.integer(x) || inherits(x,c("Date","POSIXct","POSIXt"))) return(FALSE)
    y <- x[!is.na(x)]
    length(y) > 0 && length(unique(y)) >= max(2, floor(.8 * n))
  }, logical(1))
  unique(vars[nombre_id | por_clase])
}

asimetria_hatun <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 3 || stats::sd(x) == 0) return(NA_real_)
  mean((x - mean(x))^3) / stats::sd(x)^3
}

curtosis_hatun <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 4 || stats::sd(x) == 0) return(NA_real_)
  mean((x - mean(x))^4) / stats::sd(x)^4 - 3
}

p_apa <- function(p) {
  if (is.na(p)) return("")
  if (p < .001) return("< .001")
  sub("^0", "", sprintf("%.3f", p))
}

asteriscos_p_hatun <- function(p) {
  if (length(p) == 0 || is.na(p) || !is.finite(p)) return("")
  if (p < .001) return("***")
  if (p < .01) return("**")
  if (p < .05) return("*")
  ""
}

p_apa_tabla <- function(p) {
  if (length(p) == 0 || is.na(p) || !is.finite(p)) return("")
  paste0(p_apa(p), asteriscos_p_hatun(p))
}

num_apa <- function(x, d = 3) {
  ifelse(is.na(x), "", sub("^(-?)0\\.", "\\1.", sprintf(paste0("%.", d, "f"), x)))
}

estado_supuesto <- function(ok, alerta = FALSE) {
  if (isTRUE(ok)) "🟢 Dentro de lo esperado" else if (isTRUE(alerta)) "🔴 Alerta" else "🟡 Revisar"
}

panel_supuestos <- function(tabla) {
  if (is.null(tabla) || nrow(tabla) == 0) return(shiny::p("No hay diagnósticos disponibles."))
  DT::datatable(
    tabla,
    rownames = FALSE,
    escape = FALSE,
    class = "display compact tabla-apa",
    width = "100%",
    options = list(dom = "t", ordering = FALSE, paging = FALSE, searching = FALSE, info = FALSE, autoWidth = FALSE, scrollX = TRUE)
  )
}

titulo_apa_ui <- function(numero, titulo) {
  shiny::tagList(
    shiny::div(class = "titulo-tabla-apa", shiny::strong(paste("Tabla", numero))),
    shiny::div(class = "subtitulo-tabla-apa", shiny::em(titulo))
  )
}

tabla_apa_dt <- function(tabla) {
  DT::datatable(
    tabla,
    rownames = FALSE,
    escape = FALSE,
    class = "compact tabla-apa",
    options = list(dom = "t", pageLength = 30, autoWidth = TRUE, scrollX = TRUE)
  )
}

formula_segura <- function(resultado, terminos, aleatorios = character(0)) {
  rhs <- c(terminos, aleatorios)
  stats::as.formula(paste(resultado, "~", paste(rhs, collapse = " + ")))
}

resumen_base_hatun <- function(datos) {
  data.frame(
    Indicador = c(
      "Casos", "Variables", "Variables numéricas", "Variables categóricas",
      "Datos perdidos", "Variables constantes", "Posibles identificadores"
    ),
    Valor = c(
      nrow(datos), ncol(datos), length(variables_numericas(datos)),
      length(variables_categoricas(datos)), sum(is.na(datos)),
      sum(vapply(datos, function(x) length(unique(x[!is.na(x)])) <= 1, logical(1))),
      length(variables_id_candidatas(datos))
    ),
    check.names = FALSE
  )
}

orientacion_caja <- function(titulo, texto, tipo = "info") {
  clase <- paste("orientacion", paste0("orientacion-", tipo))
  # v1.2.0: plegable; las alertas quedan abiertas para que no pasen inadvertidas.
  shiny::tags$details(class = paste(clase, "suite-plegable"), open = if (identical(tipo, "alerta")) NA else NULL,
                      shiny::tags$summary(titulo), shiny::p(texto))
}

hatun_guia_inicio_ui <- function(pasos, contenido, titulo = "Ver ejemplo y explicación") {
  shiny::tagList(
    shiny::tags$details(
      class = "hatun-guia-inicio suite-plegable",
      shiny::tags$summary("Para comenzar"),
      shiny::tags$ol(lapply(pasos, shiny::tags$li))
    ),
    shiny::tags$details(
      class = "hatun-ayuda-plegable",
      shiny::tags$summary(shiny::strong(titulo)),
      shiny::div(class = "hatun-ayuda-contenido", contenido)
    )
  )
}

codigo_r_ui <- function(codigo, decision = NULL) {
  allqu_reproducir_r_ui(codigo, decision)
}

# v1.0.0 · Lectura de la caracterización proveniente de Allqucha.
ordenar_por_rol_hatun <- function(vars, meta, roles_preferidos = character(0)) {
  if (is.null(meta) || !nrow(as.data.frame(meta)) || !"Variable" %in% names(as.data.frame(meta))) return(vars)
  m <- as.data.frame(meta, check.names=FALSE)
  m <- m[m$Variable %in% vars,,drop=FALSE]
  rol <- if ("Rol" %in% names(m)) as.character(m$Rol) else if ("Representa" %in% names(m)) as.character(m$Representa) else rep("",nrow(m))
  score <- match(rol, roles_preferidos); score[is.na(score)] <- length(roles_preferidos)+1
  pref <- m$Variable[order(score, match(m$Variable, vars))]
  unique(c(pref, vars))
}

# ============================================================
# Contrato semántico recibido desde Allqucha. v1.0.0
# La caracterización declarada tiene prioridad sobre la clase R.
# ============================================================
normalizar_meta_hatun <- function(meta, datos = NULL) {
  # v1.0.0: Hatun consume exactamente el contrato común.
  normalizar_contrato_allqu_ayllu(meta, datos)
}

fila_meta_hatun <- function(variable, meta, datos = NULL) {
  m <- normalizar_meta_hatun(meta, datos)
  if (!nrow(m)) return(NULL)
  m[m$Variable == variable, , drop = FALSE]
}

tipo_hatun <- function(variable, meta, datos = NULL) {
  f <- fila_meta_hatun(variable, meta, datos)
  if (!is.null(f) && nrow(f) && nzchar(trimws(f$Tipo_medicion[1] %||% ""))) return(trimws(as.character(f$Tipo_medicion[1])))
  if (is.null(datos) || !variable %in% names(datos)) return("")
  x <- datos[[variable]]
  if (inherits(x, c("Date","POSIXct","POSIXt"))) return("Fecha/tiempo")
  if (is.factor(x)) return(if (is.ordered(x)) "Ordinal" else if (nlevels(x)==2) "Categórica dicotómica" else "Categórica nominal")
  if (is.logical(x)) return("Categórica dicotómica")
  if (is.numeric(x) || is.integer(x)) return("Numérica continua")
  "Texto"
}

rol_hatun <- function(variable, meta, datos = NULL) {
  f <- fila_meta_hatun(variable, meta, datos)
  if (!is.null(f) && nrow(f)) return(trimws(as.character(f$Rol[1] %||% "")))
  ""
}


# v1.0.44 · Presentación por etiquetas con identidad interna estable.
etiqueta_hatun <- function(variable, meta = NULL, datos = NULL) {
  f <- fila_meta_hatun(variable, meta, datos)
  if (!is.null(f) && nrow(f)) {
    candidatos <- c(
      if ("Etiqueta" %in% names(f)) as.character(f$Etiqueta[1]) else NA_character_,
      if ("Nombre para reportes" %in% names(f)) as.character(f[["Nombre para reportes"]][1]) else NA_character_
    )
    candidatos <- trimws(candidatos[!is.na(candidatos)])
    candidatos <- candidatos[nzchar(candidatos)]
    if (length(candidatos)) return(candidatos[[1]])
  }
  as.character(variable)
}

choices_hatun <- function(vars, meta = NULL, datos = NULL) {
  vars <- unique(as.character(vars))
  if (!length(vars)) return(stats::setNames(character(), character()))
  labs <- vapply(vars, etiqueta_hatun, character(1), meta=meta, datos=datos)
  dup <- duplicated(labs) | duplicated(labs, fromLast=TRUE)
  labs[dup] <- paste0(labs[dup], " [", vars[dup], "]")
  stats::setNames(vars, labs)
}

variables_hatun_por_tipo <- function(datos, meta, tipos, excluir_roles = c("Identificador"), incluir_items = FALSE) {
  vars <- names(datos)
  m <- normalizar_meta_hatun(meta, datos)
  out <- vars[vapply(vars, function(v) tipo_hatun(v, m, datos) %in% tipos, logical(1))]
  if (nrow(m) && length(out)) {
    idx <- match(out, m$Variable)
    ok <- rep(TRUE, length(out))
    conocidos <- !is.na(idx)
    if (any(conocidos)) {
      mm <- m[idx[conocidos], , drop = FALSE]
      ok[conocidos] <- mm$Incluir
      if (length(excluir_roles)) ok[conocidos] <- ok[conocidos] & !mm$Rol %in% excluir_roles
      if (!isTRUE(incluir_items)) ok[conocidos] <- ok[conocidos] & mm$Rol != "Ítem"
    }
    out <- out[ok]
  }
  out
}

variables_continuas_hatun <- function(datos, meta, incluir_discretas = TRUE, incluir_items = FALSE) {
  tipos <- c("Numérica continua", if (isTRUE(incluir_discretas)) "Numérica discreta")
  variables_hatun_por_tipo(datos, meta, tipos, excluir_roles = c("Identificador","Temporal"), incluir_items = incluir_items)
}

variables_categoricas_hatun <- function(datos, meta, incluir_ordinal = TRUE) {
  tipos <- c("Categórica nominal", "Categórica dicotómica", if (isTRUE(incluir_ordinal)) "Ordinal")
  variables_hatun_por_tipo(datos, meta, tipos, excluir_roles = character(0), incluir_items = FALSE)
}

variables_identificador_hatun <- function(datos, meta) {
  m <- normalizar_meta_hatun(meta, datos)
  declaradas <- if (nrow(m)) m$Variable[m$Rol == "Identificador" & m$Incluir] else character(0)
  if (length(declaradas)) unique(declaradas) else variables_id_candidatas(datos)
}

variables_temporales_hatun <- function(datos, meta) {
  m <- normalizar_meta_hatun(meta, datos)
  declaradas <- if (nrow(m)) m$Variable[m$Rol == "Temporal" & m$Incluir] else character(0)
  if (length(declaradas)) unique(declaradas) else names(datos)
}

variables_perfiles_hatun <- function(datos, meta) {
  vars <- variables_continuas_hatun(datos, meta, incluir_discretas = TRUE, incluir_items = FALSE)
  m <- normalizar_meta_hatun(meta, datos)
  if (!nrow(m)) return(vars)
  f <- m[match(vars, m$Variable), , drop=FALSE]
  preferidos <- f$Rol %in% c("Dimensión","Puntaje total","Variable del estudio","Rendimiento académico")
  c(vars[preferidos], vars[!preferidos]) |> unique()
}

agregar_metadatos_hatun <- function(meta, datos, especificaciones) {
  m <- normalizar_meta_hatun(meta, datos)
  if (is.null(especificaciones) || !nrow(especificaciones)) return(m)
  e <- as.data.frame(especificaciones, check.names=FALSE, stringsAsFactors=FALSE)
  faltan <- setdiff(c("Variable","Etiqueta","Rol","Tipo_medicion","Constructo","Dimension","Caracterizada","Incluir","Origen"), names(e))
  for (nm in faltan) e[[nm]] <- switch(nm, Caracterizada=TRUE, Incluir=TRUE, Origen="Hatun Allqu", "")
  e <- e[, c("Variable","Etiqueta","Rol","Tipo_medicion","Constructo","Dimension","Caracterizada","Incluir","Origen"), drop=FALSE]
  canon <- c("Variable","Etiqueta","Rol","Tipo_medicion","Constructo","Dimension","Caracterizada","Incluir","Origen")
  if (nrow(m)) {
    for (nm in setdiff(canon, names(m))) m[[nm]] <- ""
    m <- m[!m$Variable %in% e$Variable, canon, drop=FALSE]
  } else m <- e[0, canon, drop=FALSE]
  z <- rbind(m, e[,canon,drop=FALSE])
  # Compatibilidad transitoria con módulos históricos de Allqu/Yupaq.
  z$`Tipo detectado` <- z$Tipo_medicion
  z$`Nombre para reportes` <- z$Etiqueta
  z$Representa <- ifelse(z$Rol == "Sociodemográfica", "Variable sociodemográfica", ifelse(z$Rol == "Rendimiento académico", "Variable académica", z$Rol))
  z$`Constructo o instrumento` <- z$Constructo
  z$`Dimensión del ítem` <- z$Dimension
  z$Rol_confirmado <- z$Representa
  z$Rol_sugerido <- z$Representa
  z$Tipo_reconocido <- z$Tipo_medicion
  z
}


# ============================================================
# v1.0.0. Catálogo operativo de variables Hatun
# La clase real de los datos garantiza que los selectores nunca
# dependan exclusivamente de una caracterización incompleta.
# La metadata se usa para ordenar y especializar, no para borrar
# variables que sí son analizables.
# ============================================================
catalogo_hatun <- function(datos, meta = NULL) {
  if (is.null(datos) || !ncol(datos)) {
    return(list(numericas=character(), categoricas=character(),
                identificadores=character(), temporales=character()))
  }
  d <- as.data.frame(datos, check.names = FALSE)
  m <- normalizar_meta_hatun(meta, d)

  numericas_clase <- names(d)[vapply(d, function(x) {
    if (!(is.numeric(x) || is.integer(x))) return(FALSE)
    y <- suppressWarnings(as.numeric(x))
    y <- y[is.finite(y)]
    length(y) >= 3 && length(unique(y)) >= 2
  }, logical(1))]

  categoricas_clase <- names(d)[vapply(d, function(x) {
    if (inherits(x, c("Date","POSIXct","POSIXt"))) return(FALSE)
    y <- x[!is.na(x)]
    if (length(y) < 3 || length(unique(y)) < 2) return(FALSE)
    is.factor(x) || is.character(x) || is.logical(x)
  }, logical(1))]

  # Agrega declaraciones semánticas compatibles sin quitar opciones reales.
  numericas_meta <- if (nrow(m)) m$Variable[
    m$Incluir & m$Tipo %in% c("Numérica continua","Numérica discreta")
  ] else character()
  categoricas_meta <- if (nrow(m)) m$Variable[
    m$Incluir & m$Tipo %in% c("Categórica nominal","Categórica dicotómica","Ordinal")
  ] else character()

  ids_meta <- if (nrow(m)) m$Variable[m$Incluir & m$Rol == "Identificador"] else character()
  ids_clase <- variables_id_candidatas(d)

  temporales_meta <- if (nrow(m)) m$Variable[
    m$Incluir & (m$Rol == "Temporal" | m$Tipo == "Fecha/tiempo")
  ] else character()
  temporales_clase <- names(d)[vapply(d, function(x) inherits(x, c("Date","POSIXct","POSIXt")), logical(1))]
  # Si no hay fecha/tiempo declarada, solo sugerir nombres inequívocos de tiempo;
  # nunca todas las columnas de la base.
  nombre_tiempo <- names(d)[grepl(
    "(^tiempo$|^time$|fecha|date|momento|wave|ola|visita|medicion|medición|semana|mes|dia|día)",
    tolower(iconv(names(d), to="ASCII//TRANSLIT")), perl=TRUE
  )]

  ordena <- function(vars, roles = character()) {
    vars <- unique(vars[vars %in% names(d)])
    ordenar_por_rol_hatun(vars, m, roles)
  }

  list(
    numericas = ordena(unique(c(numericas_meta, numericas_clase)),
                       c("Puntaje total","Dimensión","Variable del estudio","Rendimiento académico")),
    categoricas = ordena(unique(c(categoricas_meta, categoricas_clase)),
                         c("Sociodemográfica","Condición/intervención","Variable del estudio")),
    identificadores = unique(c(ids_meta, ids_clase)),
    temporales = unique(c(temporales_meta, temporales_clase, nombre_tiempo))
  )
}

preservar_seleccion_hatun <- function(actual, opciones, multiple = FALSE, defecto = "") {
  opciones <- unique(as.character(opciones))
  if (isTRUE(multiple)) {
    actual <- actual %||% character(0)
    return(intersect(actual, opciones))
  }
  actual <- as.character(actual %||% "")
  if (length(actual) && nzchar(actual) && actual %in% opciones) actual else defecto
}


# ============================================================
# v1.0.0. banco visible de variables Hatun
# ============================================================
banco_variables_hatun_ui <- function(datos, meta = NULL, grupos = c("numericas","categoricas","identificadores","temporales")) {
  if (is.null(datos) || !ncol(datos)) return(shiny::div(class="alert alert-warning","No hay una base activa."))
  cat <- catalogo_hatun(datos, meta)
  etiquetas <- c(numericas="Cuantitativas", categoricas="Categóricas",
                 identificadores="Identificadores", temporales="Temporales")
  shiny::div(
    class="aq24-hatun-bank",
    lapply(grupos, function(g) {
      vars <- cat[[g]] %||% character(0)
      shiny::div(class="aq24-hatun-group",
        shiny::div(class="aq24-hatun-group-title",
          shiny::strong(etiquetas[[g]]), shiny::span(paste(length(vars),"variable(s)"))),
        if(length(vars))
          shiny::div(class="aq24-hatun-tags",
            lapply(vars, function(v) shiny::span(class="aq24-hatun-tag",etiqueta_hatun(v, meta, datos))))
        else shiny::span(class="text-muted small","Ninguna")
      )
    })
  )
}


# ============================================================
# v1.0.0. Outputs de rutas integradas
# ============================================================
mantener_outputs_hatun_activos <- function(session, output, ids) {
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
tema_hatun_grafico <- function(base_size = 13) {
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
  tema_hatun_grafico(base_size = base_size) +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank()
    )
}



# ==========================================================
# v1.0.6. Diagnóstico Q-Q común de residuos
# ==========================================================
qq_residuos_hatun <- function(residuos, titulo = "Gráfico Q-Q de residuos", subtitulo = "Los puntos deberían seguir aproximadamente la línea de referencia") {
  z <- suppressWarnings(as.numeric(residuos))
  z <- z[is.finite(z)]
  shiny::validate(shiny::need(length(z) >= 3, "No hay suficientes residuos válidos para construir el gráfico Q-Q."))
  ggplot2::ggplot(data.frame(Residuo = z), ggplot2::aes(sample = Residuo)) +
    ggplot2::stat_qq(alpha = .65) +
    ggplot2::stat_qq_line(linewidth = .8, linetype = 2) +
    ggplot2::labs(title = titulo, subtitle = subtitulo, x = "Cuantiles teóricos", y = "Cuantiles observados") +
    tema_hatun_grafico()
}

# Exportación común v1.0.0. La misma tabla alimenta pantalla, Word y Excel.
hatun_tabla_apa_datos <- function(tabla) {
  if (is.null(tabla)) return(data.frame())
  out <- as.data.frame(tabla, check.names = FALSE)
  for (nm in names(out)) {
    if (is.numeric(out[[nm]])) out[[nm]] <- round(out[[nm]], 3)
  }
  out
}

# v1.2.0: tabla en formato APA 7 (rótulo, título, términos en español,
# decimales y valores p uniformes, nota con abreviaturas).
hatun_tabla_apa_word <- function(tabla) {
  tab <- as.data.frame(tabla, check.names = FALSE, stringsAsFactors = FALSE)
  if (!nrow(tab)) return(tab)
  nombres <- allqu_columnas_apa(names(tab))
  for (j in seq_along(tab)) {
    nm <- nombres[j]
    x <- tab[[j]]
    if (is.numeric(x)) {
      tab[[j]] <- if (nm == "p") allqu_p_apa(x)
        else if (nm %in% c("n", "N", "Perfil más pequeño (n)", "Perfiles", "G", "k", "Casos")) {
          ifelse(is.na(x), "", formatC(round(x), format = "d", big.mark = ""))
        } else if (nm == "gl") allqu_gl_apa(x)
        else if (nm %in% c("Entropía", "β")) allqu_num_apa(x, 2, sin_cero = TRUE)
        else allqu_num_apa(x, 2)
    } else {
      tab[[j]] <- allqu_terminos_apa(x)
    }
  }
  names(tab) <- nombres
  tab
}

hatun_exportar_word <- function(tabla, archivo, titulo = "Resultados", referencias = character(), paquetes = character()) {
  if (!requireNamespace("officer", quietly = TRUE)) stop("Para exportar a Word instale el paquete officer.")
  if (!requireNamespace("flextable", quietly = TRUE)) stop("Para exportar tablas APA a Word instale el paquete flextable.")
  tab <- hatun_tabla_apa_word(tabla)
  doc <- officer::read_docx()
  doc <- allqu_word_tabla_apa(doc, tab, numero = 1, titulo = titulo,
                              nota = allqu_nota_abreviaturas(names(tab)))
  doc <- allqu_agregar_referencias_word(doc, referencias, paquetes)
  print(doc, target = archivo)
}

hatun_exportar_excel <- function(tabla, archivo, hoja = "Resultados") {
  if (!requireNamespace("openxlsx", quietly = TRUE)) stop("Para exportar a Excel instale el paquete openxlsx.")
  openxlsx::write.xlsx(hatun_tabla_apa_datos(tabla), archivo, sheetName = substr(hoja,1,31), overwrite = TRUE)
}

hatun_botones_exportacion <- function(ns) {
  shiny::div(class="aq-export-row",
    shiny::downloadButton(ns("exportar_word"), "Word", class="btn btn-outline-primary btn-sm"),
    shiny::downloadButton(ns("exportar_excel"), "Excel", class="btn btn-outline-primary btn-sm")
  )
}


# Capa contextual de investigación de aula. No altera el motor estadístico.
hatun_aula_ui <- function(procedimiento) {
  casos <- list(
    mixtos=list(caso="Tiene estudiantes de varias aulas o varias observaciones por estudiante.", pregunta="¿Cómo cambia el resultado considerando que las observaciones están agrupadas?", base="Identificador de estudiante, resultado, variables explicativas y, si corresponde, aula/ítem/momento.", aporta="Reconoce explícitamente que las observaciones de una misma persona o grupo no son independientes.", limite="Un modelo más sofisticado no corrige por sí solo sesgos de diseño, medición o selección.", crecer="Puede incorporar más momentos, aulas o una estructura aleatoria justificada por el diseño."),
    mecanismos=list(caso="Quiere examinar un posible mecanismo (mediación) o si una relación cambia según otra variable (moderación).", pregunta="¿Existe evidencia compatible con un efecto indirecto o con una interacción?", base="Variables X, M/W e Y medidas con una temporalidad y diseño que permitan la interpretación que desea hacer.", aporta="Separa rutas, efecto indirecto o interacción y cuantifica su incertidumbre.", limite="Una mediación estadística transversal no demuestra un mecanismo causal; una interacción tampoco identifica automáticamente por qué ocurre.", crecer="Fortalezca temporalidad, manipulación/control cuando sea posible y replique el patrón antes de hacer afirmaciones causales."),
    perfiles=list(caso="Quiere explorar si sus estudiantes presentan combinaciones semejantes de motivación, autoeficacia, autonomía u otros indicadores.", pregunta="¿Qué soluciones de perfiles describen patrones plausibles en estos indicadores?", base="Varias variables continuas pertinentes, medidas de forma comparable y con casos suficientes.", aporta="Compara soluciones y muestra clasificación e incertidumbre.", limite="Los perfiles son una representación estadística; no demuestran que existan 'tipos naturales' de estudiantes.", crecer="Replique la solución, examine estabilidad y relación con resultados relevantes antes de usar etiquetas sustantivas."),
    longitudinal=list(caso="Siguió a los mismos estudiantes durante varios momentos, unidades o ciclos.", pregunta="¿Cómo cambia el resultado a lo largo del tiempo y difiere esa trayectoria entre grupos?", base="Formato largo con ID, tiempo, resultado y, si corresponde, grupo u otros predictores.", aporta="Modela cambio medio y dependencia de medidas repetidas, y puede comparar trayectorias.", limite="Observar una trayectoria no basta para atribuirla a una intervención sin un diseño que sostenga esa inferencia.", crecer="Añada más momentos, grupos de comparación o niveles de agrupamiento cuando la pregunta y el diseño lo requieran.")
  )
  z <- casos[[procedimiento]]
  if (is.null(z)) return(NULL)
  shiny::tags$details(class="aula-ayuda-plegable",
    shiny::tags$summary(shiny::strong("Ver un ejemplo de investigación de aula")),
    shiny::div(class="aula-ayuda-contenido",
      shiny::p(shiny::strong("Un caso posible. "),z$caso),
      shiny::p(shiny::strong("La pregunta. "),z$pregunta),
      shiny::p(shiny::strong("Qué necesitaría en mi base. "),z$base),
      shiny::p(shiny::strong("Qué podría averiguar. "),z$aporta),
      shiny::p(shiny::strong("Qué no podría afirmar. "),z$limite),
      shiny::p(shiny::strong("¿Cómo podría crecer este estudio? "),z$crecer),
      shiny::p(class="small text-muted","Puede crecer metodológicamente o avanzar hacia R. Ninguno de esos caminos es, por sí mismo, sinónimo de mayor calidad investigativa.")
    )
  )
}
