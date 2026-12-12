# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU TARIQ — METADATOS Y DICCIONARIOS
# v0.3.0
#
# Permite enriquecer la conversión sin inventar estructura:
# 1) detecta diccionarios explícitos,
# 2) los aplica por nombre de variable,
# 3) genera plantillas editables,
# 4) produce diagnósticos conservadores de calidad.
# ============================================================

`%||%` <- function(x, y) if (is.null(x)) y else x

clave_tariq <- function(x) {
  z <- tolower(iconv(as.character(x %||% ""), from = "", to = "ASCII//TRANSLIT", sub = ""))
  z <- gsub("[^a-z0-9]+", " ", z)
  trimws(gsub("[[:space:]]+", " ", z))
}

buscar_columna_tariq <- function(nombres, candidatos) {
  k <- clave_tariq(nombres)
  kc <- clave_tariq(candidatos)
  hit <- which(k %in% kc)
  if (!length(hit)) return(NULL)
  nombres[[hit[[1]]]]
}

es_diccionario_metadatos_tariq <- function(x) {
  if (!is.data.frame(x) && !is.matrix(x)) return(FALSE)
  z <- as.data.frame(x, check.names = FALSE)
  if (!ncol(z)) return(FALSE)
  v <- buscar_columna_tariq(names(z), c("Variable", "Nombre variable", "Nombre de variable"))
  if (is.null(v)) return(FALSE)
  otras <- c(
    "Representa", "Rol", "Tipo", "Tipo recomendado en Allqucha", "Tipo de variable",
    "Constructo", "Constructo o instrumento", "Dimension", "Dimensión", "Inverso",
    "Minimo", "Mínimo", "Maximo", "Máximo", "Etiqueta", "Nombre para reportes"
  )
  sum(clave_tariq(names(z)) %in% clave_tariq(otras)) >= 1L
}

seleccionar_diccionario_tariq <- function(tablas) {
  if (!length(tablas)) return(NULL)

  nombres <- names(tablas)
  claves <- clave_tariq(nombres)

  # 1. Prioridad absoluta a nombres explícitos de diccionario.
  nombres_diccionario <- c(
    "diccionario",
    "metadatos",
    "metadata",
    "codebook",
    "data dictionary"
  )

  hit_nombre <- which(
    claves %in% clave_tariq(nombres_diccionario)
  )

  if (length(hit_nombre)) {
    for (i in hit_nombre) {
      z <- tablas[[i]]

      if (es_diccionario_metadatos_tariq(z)) {
        return(list(
          nombre = nombres[[i]],
          datos = as.data.frame(z, check.names = FALSE),
          deteccion = "nombre y estructura"
        ))
      }
    }

    # Existe una hoja explícitamente llamada Diccionario,
    # pero no cumple el contrato mínimo.
    stop(
      paste0(
        "Se encontró la hoja '",
        nombres[[hit_nombre[[1]]]],
        "', pero no tiene una estructura válida de diccionario. ",
        "Debe contener la columna Variable y al menos un campo de metadatos."
      ),
      call. = FALSE
    )
  }

  # 2. Si no tiene nombre explícito, buscar por estructura.
  es_dic <- vapply(
    tablas,
    es_diccionario_metadatos_tariq,
    logical(1)
  )

  if (!any(es_dic)) return(NULL)

  candidatos <- nombres[es_dic]
  nm <- candidatos[[1]]

  list(
    nombre = nm,
    datos = as.data.frame(tablas[[nm]], check.names = FALSE),
    deteccion = "estructura"
  )
}

normalizar_diccionario_tariq <- function(diccionario) {
  d <- as.data.frame(diccionario, stringsAsFactors = FALSE, check.names = FALSE)
  if (!nrow(d)) stop("El diccionario de metadatos está vacío.", call. = FALSE)

  toma <- function(candidatos, defecto = "") {
    nm <- buscar_columna_tariq(names(d), candidatos)
    if (is.null(nm)) return(rep(defecto, nrow(d)))
    d[[nm]]
  }

  variable <- trimws(as.character(toma(c("Variable", "Nombre variable", "Nombre de variable"))))
  if (any(!nzchar(variable))) stop("El diccionario contiene filas sin nombre de variable.", call. = FALSE)
  if (anyDuplicated(variable)) stop("El diccionario contiene nombres de variable duplicados.", call. = FALSE)

  representa <- as.character(toma(c("Representa", "Rol", "Función", "Funcion")))
  tipo <- as.character(toma(c("Tipo", "Tipo recomendado en Allqucha", "Tipo de variable", "Tipo medicion", "Tipo_medicion")))
  constructo <- as.character(toma(c("Constructo", "Constructo o instrumento")))
  dimension <- as.character(toma(c("Dimension", "Dimensión", "Dimensión del ítem", "Dimension del item")))
  etiqueta <- as.character(toma(c("Etiqueta", "Nombre para reportes", "Label")))

  inv0 <- toma(c("Inverso", "Invertido", "Reverse"), NA)
  inverso <- rep(NA, nrow(d))
  if (!all(is.na(inv0))) {
    kinv <- clave_tariq(inv0)
    inverso[kinv %in% c("true", "verdadero", "si", "sí", "1", "x")] <- TRUE
    inverso[kinv %in% c("false", "falso", "no", "0")] <- FALSE
    if (is.logical(inv0)) inverso <- inv0
  }

  minimo <- suppressWarnings(as.numeric(toma(c("Minimo", "Mínimo", "Minimum"), NA)))
  maximo <- suppressWarnings(as.numeric(toma(c("Maximo", "Máximo", "Maximum"), NA)))

  data.frame(
    Variable = variable,
    Representa = trimws(representa),
    Tipo = trimws(tipo),
    Constructo = trimws(constructo),
    Dimension = trimws(dimension),
    Inverso = inverso,
    Minimo = minimo,
    Maximo = maximo,
    Etiqueta = trimws(etiqueta),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

aplicar_diccionario_tariq <- function(met, diccionario, datos = NULL) {
  if (is.null(diccionario)) return(met)
  d <- normalizar_diccionario_tariq(diccionario)
  raw <- as.data.frame(met$raw, stringsAsFactors = FALSE, check.names = FALSE)
  ext <- as.data.frame(met$extendida, stringsAsFactors = FALSE, check.names = FALSE)

  idx <- match(raw$Variable, d$Variable)
  coincide <- !is.na(idx)
  if (!any(coincide)) stop("Ninguna variable del diccionario coincide con la base seleccionada.", call. = FALSE)

  copiar_chr <- function(dest, src) {
    z <- dest
    valor <- rep("", length(idx))
    valor[coincide] <- as.character(src[idx[coincide]])
    valor[is.na(valor)] <- ""
    usar <- coincide & nzchar(valor)
    z[usar] <- valor[usar]
    z
  }

  raw$Representa <- copiar_chr(raw$Representa, d$Representa)
  raw$Tipo <- copiar_chr(raw$Tipo, d$Tipo)
  raw$Constructo <- copiar_chr(raw$Constructo, d$Constructo)
  raw$`Dimensión` <- copiar_chr(raw$`Dimensión`, d$Dimension)

  inv <- d$Inverso[idx]
  usar_inv <- coincide & !is.na(inv)
  raw$Inverso[usar_inv] <- inv[usar_inv]

  mn <- d$Minimo[idx]
  mx <- d$Maximo[idx]
  usar_mn <- coincide & !is.na(mn)
  usar_mx <- coincide & !is.na(mx)
  raw$`Mínimo`[usar_mn] <- mn[usar_mn]
  raw$`Máximo`[usar_mx] <- mx[usar_mx]

  et <- rep("", length(idx))
  et[coincide] <- as.character(d$Etiqueta[idx[coincide]])
  et[is.na(et)] <- ""
  usar_et <- coincide & nzchar(et)
  ext$Etiqueta_origen[usar_et] <- et[usar_et]

  if (!"Diccionario_aplicado" %in% names(ext)) ext$Diccionario_aplicado <- FALSE
  ext$Diccionario_aplicado[coincide] <- TRUE

  contrato <- normalizar_contrato_allqu_ayllu(raw, datos)
  contrato$Etiqueta <- ext$Etiqueta_origen
  list(
    raw = raw,
    contrato = contrato,
    extendida = ext,
    resumen_diccionario = list(
      filas = nrow(d),
      coincidentes = sum(coincide),
      no_encontradas = setdiff(d$Variable, raw$Variable),
      variables_sin_diccionario = setdiff(raw$Variable, d$Variable)
    )
  )
}

plantilla_metadatos_tariq <- function(met) {
  cto <- as.data.frame(met$contrato, stringsAsFactors = FALSE, check.names = FALSE)
  data.frame(
    Variable = cto$Variable,
    Representa = cto$Representa,
    Tipo = cto$Tipo,
    Constructo = cto$Constructo,
    `Dimensión` = cto$Dimension,
    Inverso = cto$Inverso,
    `Mínimo` = cto$Minimo,
    `Máximo` = cto$Maximo,
    Etiqueta = cto$Etiqueta,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

parece_identificador_directo_tariq <- function(nombre) {
  k <- clave_tariq(nombre)
  patrones <- c(
    "dni", "documento identidad", "documento de identidad", "nombre", "apellidos", "apellido",
    "correo", "email", "e mail", "telefono", "celular", "direccion", "domicilio", "pasaporte"
  )
  any(vapply(patrones, function(p) grepl(paste0("(^| )", p, "($| )"), k), logical(1)))
}

diagnostico_variables_tariq <- function(datos, met) {
  d <- as.data.frame(datos, check.names = FALSE)
  cto <- met$contrato
  ext <- met$extendida
  n <- nrow(d)
  filas <- lapply(seq_along(d), function(i) {
    x <- d[[i]]
    v <- names(d)[[i]]
    validos <- x[!is.na(x)]
    unicos <- length(unique(validos))
    es_entera <- (is.numeric(x) || is.integer(x)) && length(validos) && all(abs(validos - round(validos)) < .Machine$double.eps^0.5)
    baja_card <- es_entera && unicos >= 3L && unicos <= 10L
    constante <- unicos <= 1L
    id_prob <- (unicos == n && n >= 20L) || parece_identificador_directo_tariq(v)
    obs <- character()
    if (constante) obs <- c(obs, "Variable constante")
    if (baja_card && cto$Tipo[[i]] == "Numérica continua") obs <- c(obs, "Pocos valores enteros: revise si es categórica u ordinal")
    if (id_prob) obs <- c(obs, "Revise si es identificador")
    if (n && mean(is.na(x)) >= .20) obs <- c(obs, "20 % o más de valores ausentes")
    if (isTRUE(ext$Posible_item[[i]])) obs <- c(obs, "Compatible con rango de ítem; confirmar en Allqucha")
    data.frame(
      Variable = v,
      Tipo_Allqu = cto$Tipo[[i]],
      Valores_unicos = unicos,
      Ausentes = sum(is.na(x)),
      Porcentaje_ausentes = if (n) round(100 * mean(is.na(x)), 1) else 0,
      Posible_item = isTRUE(ext$Posible_item[[i]]),
      Value_labels = ext$Etiquetas_valores[[i]],
      Observacion = paste(unique(obs), collapse = "; "),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })
  do.call(rbind, filas)
}

leer_diccionario_externo_tariq <- function(path, nombre = "") {
  ext <- extension_allqu(nombre %||% path)
  if (ext %in% c(".xlsx", ".xls")) {
    requerir_paquete("readxl", "diccionario Excel")
    hojas <- readxl::excel_sheets(path)
    tabs <- setNames(lapply(hojas, function(h) readxl::read_excel(path, sheet = h, .name_repair = "minimal")), hojas)
    sel <- seleccionar_diccionario_tariq(tabs)
    if (!is.null(sel)) return(sel)
    # Si ninguna hoja cumple el detector, se intenta la primera para dar un error informativo posterior.
    return(list(nombre = hojas[[1]], datos = as.data.frame(tabs[[1]], check.names = FALSE)))
  }
  if (ext %in% c(".csv", ".tsv", ".txt")) {
    requerir_paquete("readr", "diccionario delimitado")
    delim <- if (ext == ".tsv") "\t" else if (ext == ".csv") "," else NULL
    d <- readr::read_delim(path, delim = delim, show_col_types = FALSE, progress = FALSE, name_repair = "minimal")
    return(list(nombre = basename(nombre %||% path), datos = as.data.frame(d, check.names = FALSE)))
  }
  stop("El diccionario debe estar en XLSX, XLS, CSV, TSV o TXT.", call. = FALSE)
}
