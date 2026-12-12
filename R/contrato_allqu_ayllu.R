# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.

# ==========================================================
# Validación canónica de bases compartidas
# v1.0.0
# ==========================================================
ALLQU_MAX_ROWS <- 1000000L
ALLQU_MAX_COLS <- 5000L

allqu_validate_data <- function(d) {
  if (!is.data.frame(d)) d <- as.data.frame(d, check.names = FALSE)
  if (!ncol(d)) stop("La base no contiene variables.")
  if (ncol(d) > ALLQU_MAX_COLS) stop("La base supera el límite de 5 000 variables que admite Allqu Ayllu.")
  if (nrow(d) > ALLQU_MAX_ROWS) stop("La base supera el límite de 1 000 000 de casos que admite Allqu Ayllu.")
  if (anyDuplicated(names(d))) stop("La base contiene nombres de variables duplicados. Corríjalos antes de continuar.")
  if (any(!nzchar(trimws(names(d))))) stop("La base contiene variables sin nombre.")
  d
}

# ============================================================
# ALLQU AYLLU. CONTRATO CANÓNICO DE METADATOS
# v1.0.0
#
# ÚNICA fuente de normalización semántica entre Allqucha,
# Allqu, Hatun Allqu y Yupaq Allqu.
#
# Identificadores internos sin tildes para máxima portabilidad.
# Las etiquetas visibles de la interfaz pueden conservar tildes.
# ============================================================

`%||%` <- function(x, y) if (is.null(x)) y else x

ayllu_chr <- function(x, n, defecto = "") {
  if (is.null(x)) return(rep(defecto, n))
  z <- as.character(x)
  if (length(z) == 1L && n > 1L) z <- rep(z, n)
  z[is.na(z)] <- defecto
  trimws(z)
}

normalizar_tipo_ayllu <- function(tipo) {
  z <- ayllu_chr(tipo, length(tipo))
  clave <- tolower(iconv(z, from = "", to = "ASCII//TRANSLIT"))
  clave <- gsub("[[:space:]_-]+", " ", clave)
  out <- z

  out[clave %in% c("numerica", "numerico", "numeric", "continuous",
                   "numerica continua", "continua", "scale")] <- "Numérica continua"
  out[clave %in% c("numerica discreta", "discreta", "integer", "entera")] <- "Numérica discreta"
  out[clave %in% c("categorica", "categorica nominal", "nominal", "factor")] <- "Categórica nominal"
  out[clave %in% c("categorica dicotomica", "dicotomica", "binaria", "binary", "logical")] <- "Categórica dicotómica"
  out[clave %in% c("ordinal", "ordered", "categorica ordinal", "categorico ordinal")] <- "Ordinal"
  out[clave %in% c("fecha", "fecha/tiempo", "fecha tiempo", "date", "datetime", "posixct")] <- "Fecha/tiempo"
  out[clave %in% c("texto", "texto/identificador", "texto identificador", "character", "string")] <- "Texto"

  out
}

inferir_tipo_ayllu <- function(x) {
  if (inherits(x, c("Date","POSIXct","POSIXt"))) return("Fecha/tiempo")
  if (is.ordered(x)) return("Ordinal")
  if (is.factor(x)) return(if (nlevels(x) == 2L) "Categórica dicotómica" else "Categórica nominal")
  if (is.logical(x)) return("Categórica dicotómica")
  if (is.numeric(x) || is.integer(x)) {
    u <- unique(x[!is.na(x)])
    if (length(u) == 2L) return("Categórica dicotómica")
    return("Numérica continua")
  }
  if (is.character(x)) {
    u <- unique(x[!is.na(x) & nzchar(trimws(x))])
    if (length(u) == 2L) return("Categórica dicotómica")
    if (length(u) <= 20L) return("Categórica nominal")
  }
  "Texto"
}

normalizar_representa_ayllu <- function(x) {
  z <- ayllu_chr(x, length(x))
  clave <- tolower(iconv(z, from = "", to = "ASCII//TRANSLIT"))
  clave <- gsub("[[:space:]_-]+", " ", clave)

  out <- z
  out[clave %in% c("variable sociodemografica", "sociodemografica")] <- "Sociodemográfica"
  out[clave %in% c("variable academica", "rendimiento academico",
                   "resultado/rendimiento", "resultado rendimiento")] <- "Resultado/rendimiento"
  out[clave %in% c("puntaje total", "constructo/puntaje", "constructo puntaje", "puntaje de constructo", "puntaje constructo")] <- "Constructo/puntaje"
  out[clave %in% c("dimension", "dimension/puntaje", "dimension puntaje", "puntaje de dimension", "puntaje dimension")] <- "Dimensión/puntaje"
  out[clave %in% c("item", "items", "reactivo", "reactivos", "item de instrumento")] <- "Ítem"
  out[clave %in% c("identificador", "id", "codigo", "codigo del caso")] <- "Identificador"
  out[clave %in% c("contexto", "variable de contexto")] <- "Contexto"
  out[clave %in% c("otra", "otro")] <- "Otra"
  out[clave %in% c("variable del estudio", "variable de estudio")] <- "Variable del estudio"
  out[clave %in% c("condicion/intervencion", "condicion intervencion", "intervencion")] <- "Condición/intervención"
  out[clave %in% c("temporal", "momento longitudinal", "momento (longitudinal)", "tiempo longitudinal")] <- "Temporal"
  out
}

# v1.2.0 · Valores que Allqu Ayllu reconoce (para avisar de los que no).
AYLLU_REPRESENTA_VALIDOS <- c("Identificador", "Sociodemográfica", "Contexto", "Condición/intervención",
                              "Temporal", "Resultado/rendimiento", "Constructo/puntaje",
                              "Dimensión/puntaje", "Ítem", "Otra",
                              # nombres heredados de versiones anteriores, también válidos
                              "Variable del estudio", "Rendimiento académico", "Puntaje total", "Dimensión")
AYLLU_TIPO_VALIDOS <- c("Categórica nominal", "Categórica dicotómica", "Ordinal", "Numérica discreta",
                        "Numérica continua", "Fecha/tiempo", "Texto", "Texto/identificador")
ayllu_valores_no_reconocidos <- function(variables, representa, tipo) {
  rep_n <- normalizar_representa_ayllu(representa)
  tip_n <- normalizar_tipo_ayllu(tipo)
  mal_rep <- nzchar(rep_n) & !rep_n %in% AYLLU_REPRESENTA_VALIDOS & !startsWith(rep_n, "Otra:")
  mal_tip <- nzchar(tip_n) & !tip_n %in% AYLLU_TIPO_VALIDOS
  list(representa = stats::setNames(rep_n[mal_rep], variables[mal_rep]),
       tipo = stats::setNames(tip_n[mal_tip], variables[mal_tip]))
}

rol_legacy_desde_representa <- function(x) {
  z <- normalizar_representa_ayllu(x)
  out <- z
  out[z == "Constructo/puntaje"] <- "Puntaje total"
  out[z == "Dimensión/puntaje"] <- "Dimensión"
  out[z == "Resultado/rendimiento"] <- "Rendimiento académico"
  out[z == "Sociodemográfica"] <- "Sociodemográfica"
  out[z == "Temporal"] <- "Temporal"
  out
}

tipo_es_cuantitativo_ayllu <- function(tipo) normalizar_tipo_ayllu(tipo) %in% c("Numérica continua","Numérica discreta")
tipo_es_ordinal_ayllu <- function(tipo) normalizar_tipo_ayllu(tipo) == "Ordinal"
tipo_es_categorico_ayllu <- function(tipo) normalizar_tipo_ayllu(tipo) %in% c("Categórica nominal","Categórica dicotómica","Ordinal")
tipo_es_dicotomico_ayllu <- function(tipo) normalizar_tipo_ayllu(tipo) == "Categórica dicotómica"

normalizar_contrato_allqu_ayllu <- function(meta, datos = NULL, propositos = NULL) {
  if (is.function(meta)) meta <- meta()
  if (is.null(meta) && is.null(datos)) return(data.frame())

  if (is.null(meta)) {
    meta <- data.frame(Variable = names(datos), stringsAsFactors = FALSE, check.names = FALSE)
  }
  m <- as.data.frame(meta, stringsAsFactors = FALSE, check.names = FALSE)
  if (!"Variable" %in% names(m)) return(data.frame())
  n <- nrow(m)

  toma <- function(...) {
    candidatas <- c(...)
    encontrada <- candidatas[candidatas %in% names(m)]
    if (!length(encontrada)) return(rep("", n))
    ayllu_chr(m[[encontrada[[1]]]], n)
  }

  representa <- toma("Representa", "Rol")
  representa <- normalizar_representa_ayllu(representa)

  tipo <- toma("Tipo", "Tipo_medicion", "Tipo detectado", "Tipo_reconocido")
  tipo <- normalizar_tipo_ayllu(tipo)

  constructo <- toma("Constructo", "Constructo o instrumento")
  dimension <- toma("Dimension", "Dimensión", "Dimensión del ítem")
  etiqueta <- toma("Etiqueta", "Nombre para reportes")
  etiqueta[!nzchar(etiqueta)] <- ayllu_chr(m$Variable, n)[!nzchar(etiqueta)]

  proposito <- toma("Proposito_estructura", "Proposito", "Propósito")
  if (!is.null(propositos) && length(propositos)) {
    for (con in names(propositos)) {
      idx <- constructo == con
      if (any(idx)) proposito[idx] <- as.character(propositos[[con]] %||% "")
    }
  }
  proposito <- tolower(proposito)
  proposito[proposito %in% c("establecida","estudio empirico","empírico")] <- "empirico"

  # v1.0.44: se distingue la característica teórica del ítem de la acción
  # que debe realizarse sobre ESTA base. Esto evita invertir dos veces ítems
  # que ya fueron recodificados en el archivo fuente.
  inverso_original <- if ("Item_inverso_original" %in% names(m)) as.logical(m$Item_inverso_original) else
    if ("Ítem originalmente inverso" %in% names(m)) as.logical(m$`Ítem originalmente inverso`) else rep(FALSE, n)
  inverso_original[is.na(inverso_original)] <- FALSE
  recodificar <- if ("Recodificar" %in% names(m)) as.logical(m$Recodificar) else
    if ("Recodificar al puntuar" %in% names(m)) as.logical(m$`Recodificar al puntuar`) else
    if ("Inverso" %in% names(m)) as.logical(m$Inverso) else rep(FALSE, n)
  recodificar[is.na(recodificar)] <- FALSE
  inverso <- recodificar

  minimo <- if ("Minimo" %in% names(m)) suppressWarnings(as.numeric(m$Minimo)) else
    if ("Mínimo" %in% names(m)) suppressWarnings(as.numeric(m$`Mínimo`)) else rep(NA_real_, n)
  maximo <- if ("Maximo" %in% names(m)) suppressWarnings(as.numeric(m$Maximo)) else
    if ("Máximo" %in% names(m)) suppressWarnings(as.numeric(m$`Máximo`)) else rep(NA_real_, n)

  incluir <- if ("Incluir" %in% names(m)) as.logical(m$Incluir) else rep(TRUE, n)
  incluir[is.na(incluir)] <- TRUE

  caracterizada <- if ("Caracterizada" %in% names(m)) as.logical(m$Caracterizada) else
    nzchar(representa) | nzchar(tipo) | nzchar(constructo) | nzchar(dimension)
  caracterizada[is.na(caracterizada)] <- FALSE

  origen <- toma("Origen")
  origen[!nzchar(origen)] <- "Original"

  # La declaración del investigador tiene prioridad. La clase R solo completa
  # tipos ausentes, nunca reemplaza un tipo ya declarado.
  if (!is.null(datos)) {
    for (i in seq_len(n)) {
      v <- as.character(m$Variable[[i]])
      if (!nzchar(tipo[[i]]) && v %in% names(datos)) tipo[[i]] <- inferir_tipo_ayllu(datos[[v]])
    }
  }

  out <- data.frame(
    Variable = ayllu_chr(m$Variable, n),
    Representa = representa,
    Tipo = tipo,
    Constructo = constructo,
    Dimension = dimension,
    Item_inverso_original = inverso_original,
    Recodificar = recodificar,
    Inverso = inverso,
    Minimo = minimo,
    Maximo = maximo,
    Proposito_estructura = proposito,
    Etiqueta = etiqueta,
    Incluir = incluir,
    Caracterizada = caracterizada,
    Origen = origen,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  # Alias de compatibilidad generados AQUÍ, no en cada módulo.
  out$Rol <- rol_legacy_desde_representa(out$Representa)
  out$Tipo_medicion <- out$Tipo
  out$`Tipo detectado` <- out$Tipo
  out$`Nombre para reportes` <- out$Etiqueta
  out$`Constructo o instrumento` <- out$Constructo
  out$`Dimensión` <- out$Dimension
  out$`Dimensión del ítem` <- out$Dimension
  out$`Ítem originalmente inverso` <- out$Item_inverso_original
  out$`Recodificar al puntuar` <- out$Recodificar
  out$`Mínimo` <- out$Minimo
  out$`Máximo` <- out$Maximo

  if (!is.null(datos)) out <- out[out$Variable %in% names(datos), , drop = FALSE]
  rownames(out) <- NULL
  out
}

instrumentos_desde_contrato <- function(meta, datos = NULL, propositos = NULL) {
  m <- normalizar_contrato_allqu_ayllu(meta, datos, propositos)
  if (!nrow(m)) return(list())
  z <- m[m$Representa == "Ítem" & nzchar(m$Constructo), , drop = FALSE]
  if (!nrow(z)) return(list())
  split(z, z$Constructo)
}


# v1.0.44 corregida ---------------------------------------------------------
# Prepara los ítems exactamente como deben entrar en un puntaje. La condición
# teórica "ítem originalmente inverso" NO transforma los datos: solo
# Recodificar/Inverso indica que ESTA base necesita inversión. Centralizar esta
# operación permite que la interfaz y las pruebas usen la misma regla.
preparar_items_puntaje_allqucha <- function(datos, meta_items) {
  if (is.null(datos) || is.null(meta_items) || !nrow(meta_items)) return(data.frame())
  vars <- intersect(as.character(meta_items$Variable), names(datos))
  d <- as.data.frame(datos[vars], check.names = FALSE)
  for (v in vars) {
    row <- meta_items[as.character(meta_items$Variable) == v, , drop = FALSE]
    rec <- if ("Recodificar" %in% names(row)) isTRUE(row$Recodificar[[1]]) else
      if ("Inverso" %in% names(row)) isTRUE(row$Inverso[[1]]) else FALSE
    mn <- if ("Minimo" %in% names(row)) suppressWarnings(as.numeric(row$Minimo[[1]])) else
      if ("Mínimo" %in% names(row)) suppressWarnings(as.numeric(row$`Mínimo`[[1]])) else NA_real_
    mx <- if ("Maximo" %in% names(row)) suppressWarnings(as.numeric(row$Maximo[[1]])) else
      if ("Máximo" %in% names(row)) suppressWarnings(as.numeric(row$`Máximo`[[1]])) else NA_real_
    if (rec && is.finite(mn) && is.finite(mx)) d[[v]] <- (mn + mx) - d[[v]]
  }
  d
}

nombres_puntajes_allqucha <- function(score_info) {
  if (is.null(score_info)) return(character())
  out <- character()
  if (!is.null(score_info$dimensiones) && length(score_info$dimensiones)) {
    out <- c(out, vapply(score_info$dimensiones, function(x) as.character(x$variable %||% ""), character(1)))
  }
  if (!is.null(score_info$total)) out <- c(out, as.character(score_info$total$variable %||% ""))
  unique(out[nzchar(out)])
}


# v1.2.1 · Relaciones parte-todo -----------------------------------------
# Un puntaje total contiene a sus dimensiones y a sus ítems; una dimensión
# contiene a sus ítems. Relacionar una variable con una parte de sí misma
# (correlación, predictor, mediador, indicador) produce asociaciones infladas
# por construcción. La regla usa la caracterización de Allqucha.
ayllu_pares_parte_todo <- function(variables, meta, datos = NULL) {
  variables <- unique(as.character(variables[nzchar(variables)]))
  if (length(variables) < 2 || is.null(meta)) return(list())
  m <- tryCatch(normalizar_contrato_allqu_ayllu(meta, datos), error = function(e) NULL)
  if (is.null(m) || !nrow(m)) return(list())
  m <- m[m$Variable %in% variables, , drop = FALSE]
  if (nrow(m) < 2) return(list())
  rol <- trimws(as.character(m$Rol)); con <- trimws(as.character(m$Constructo)); dim <- trimws(as.character(m$Dimension))
  rol[is.na(rol)] <- ""; con[is.na(con)] <- ""; dim[is.na(dim)] <- ""
  nivel <- ifelse(rol == "Puntaje total", 3L, ifelse(rol == "Dimensión", 2L, ifelse(rol == "Ítem", 1L, 0L)))
  pares <- list()
  for (i in seq_len(nrow(m))) for (j in seq_len(nrow(m))) {
    if (i == j || nivel[i] <= nivel[j] || nivel[j] == 0L || !nzchar(con[i]) || con[i] != con[j]) next
    contiene <- nivel[i] == 3L || (nivel[i] == 2L && nivel[j] == 1L && (!nzchar(dim[i]) || !nzchar(dim[j]) || dim[i] == dim[j]))
    if (contiene) pares[[length(pares) + 1L]] <- c(todo = m$Variable[i], parte = m$Variable[j])
  }
  pares
}

# Texto legible para avisos: «Ansiedad (total) contiene a Ansiedad cognitiva».
ayllu_texto_parte_todo <- function(pares, etiquetas = NULL) {
  if (!length(pares)) return("")
  nombre <- function(v) {
    e <- tryCatch(as.character(unlist(etiquetas)[v]), error = function(e) NA_character_)
    if (length(e) == 1 && !is.na(e) && nzchar(e)) e else v
  }
  paste(vapply(pares, function(p) paste0(nombre(p[["todo"]]), " contiene a ", nombre(p[["parte"]])), character(1)), collapse = "; ")
}

# Pares que involucran a una variable concreta (p. ej., la dependiente).
ayllu_pares_con <- function(pares, variable) {
  Filter(function(p) variable %in% p, pares)
}

# Mensaje de bloqueo uniforme para los módulos. Devuelve NULL si no hay pares.
ayllu_mensaje_parte_todo <- function(pares, etiquetas = NULL, consejo = "") {
  if (!length(pares)) return(NULL)
  paste0("Estas variables no pueden analizarse juntas porque una forma parte de la otra (",
         ayllu_texto_parte_todo(pares, etiquetas), "). ",
         "La relación estaría inflada por construcción y no sería un hallazgo. ", consejo)
}

# Medidas repetidas: ¿las mediciones comparten el mismo rango teórico?
ayllu_rangos_distintos <- function(variables, meta, datos = NULL) {
  m <- tryCatch(normalizar_contrato_allqu_ayllu(meta, datos), error = function(e) NULL)
  if (is.null(m) || !nrow(m)) return(FALSE)
  m <- m[match(variables, m$Variable), , drop = FALSE]
  r <- paste(m$Minimo, m$Maximo)
  conocidos <- !is.na(m$Minimo) & !is.na(m$Maximo)
  sum(conocidos) >= 2 && length(unique(r[conocidos])) > 1
}

# v1.2.0 · Dentro de un observeEvent, shiny::validate() se detiene sin mostrar
# nada: el botón parece no responder. avisar_validacion() recibe los mismos
# need() que validate(), muestra el primer mensaje como aviso y detiene la
# acción en silencio. Usar solo en observadores sin tryCatch alrededor.
avisar_validacion <- function(...) {
  for (m in list(...)) {
    if (!is.null(m) && !isFALSE(m)) {
      shiny::showNotification(as.character(m)[1], type = "warning", duration = 10)
      shiny::req(FALSE)
    }
  }
  invisible(TRUE)
}
