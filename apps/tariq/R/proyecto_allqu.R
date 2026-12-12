# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU TARIQ — CONSTRUCCIÓN DE PROYECTO .allqu
# Compatible con Allqu Ayllu formato 3
# v0.3.0
# ============================================================

`%||%` <- function(x, y) if (is.null(x)) y else x

etiqueta_variable <- function(x, fallback) {
  z <- attr(x, "label", exact = TRUE)
  if (is.null(z) || !length(z) || !nzchar(trimws(as.character(z[[1]])))) fallback else as.character(z[[1]])
}

labels_variable <- function(x) {
  z <- attr(x, "labels", exact = TRUE)
  if (is.null(z)) return(character())
  paste0(names(z) %||% as.character(z), "=", as.character(unname(z)))
}

missing_variable <- function(x) {
  vals <- attr(x, "na_values", exact = TRUE)
  ran <- attr(x, "na_range", exact = TRUE)
  out <- character()
  if (!is.null(vals) && length(vals)) out <- c(out, paste0("Valores missing: ", paste(vals, collapse = ", ")))
  if (!is.null(ran) && length(ran) == 2L) out <- c(out, paste0("Rango missing: ", paste(ran, collapse = "–")))
  out
}

tipo_desde_origen <- function(x) {
  # Si el lector realmente expone el nivel de medida, se respeta.
  # Haven no expone actualmente el campo Measure de SPSS, por lo que
  # no se debe fingir que una secuencia 1,2,3... implica ordinalidad.
  medida <- tolower(as.character(attr(x, "measure", exact = TRUE) %||% attr(x, "measure.spss", exact = TRUE) %||% ""))
  if (medida %in% c("nominal")) return("Categórica nominal")
  if (medida %in% c("ordinal")) return("Ordinal")
  if (medida %in% c("scale", "escala")) return("Numérica continua")
  if (inherits(x, c("haven_labelled", "labelled", "haven_labelled_spss", "labelled_spss"))) {
    labs <- attr(x, "labels", exact = TRUE)
    if (!is.null(labs) && length(labs) == 2L) return("Categórica dicotómica")
    # Varias etiquetas de valores indican categorías, pero no establecen orden.
    if (!is.null(labs) && length(labs) >= 3L) return("Categórica nominal")
  }
  inferir_tipo_ayllu(x)
}

posible_item_allqu <- function(x, tipo) {
  if (!is.numeric(x) && !is.integer(x) && tipo != "Ordinal") return(FALSE)
  u <- sort(unique(x[!is.na(x)]))
  length(u) >= 2L && length(u) <= 10L && length(u) < max(20L, floor(length(x) * .25))
}

capturar_metadata_allqu <- function(datos, origen = "Importación") {
  n <- ncol(datos)
  tipos <- vapply(datos, tipo_desde_origen, character(1))
  etiquetas <- vapply(seq_along(datos), function(i) etiqueta_variable(datos[[i]], names(datos)[[i]]), character(1))
  meta_raw <- data.frame(
    Variable = names(datos),
    Representa = rep("", n),
    Tipo = tipos,
    Constructo = rep("", n),
    `Dimensión` = rep("", n),
    Inverso = rep(FALSE, n),
    `Mínimo` = vapply(datos, function(x) if (is.numeric(x) && any(!is.na(x))) min(x, na.rm = TRUE) else NA_real_, numeric(1)),
    `Máximo` = vapply(datos, function(x) if (is.numeric(x) && any(!is.na(x))) max(x, na.rm = TRUE) else NA_real_, numeric(1)),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  meta_ext <- data.frame(
    Variable = names(datos),
    Etiqueta_origen = etiquetas,
    Etiquetas_valores = vapply(datos, function(x) paste(labels_variable(x), collapse = " | "), character(1)),
    Missing_origen = vapply(datos, function(x) paste(missing_variable(x), collapse = " | "), character(1)),
    Medida_origen = vapply(datos, function(x) as.character(attr(x, "measure", exact = TRUE) %||% attr(x, "measure.spss", exact = TRUE) %||% ""), character(1)),
    Formato_origen = vapply(datos, function(x) as.character(attr(x, "format.spss", exact = TRUE) %||% attr(x, "format.stata", exact = TRUE) %||% ""), character(1)),
    Posible_item = vapply(seq_along(datos), function(i) posible_item_allqu(datos[[i]], tipos[[i]]), logical(1)),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  contrato <- normalizar_contrato_allqu_ayllu(meta_raw, datos)
  contrato$Etiqueta <- etiquetas
  contrato$Origen <- origen
  list(raw = meta_raw, contrato = contrato, extendida = meta_ext)
}

# v0.1.1 — compatibilidad segura con columnas haven_labelled
datos_planos_allqu <- function(datos) {
  out <- as.data.frame(datos, check.names = FALSE)
  for (i in seq_along(out)) {
    x <- out[[i]]
    if (inherits(x, c("haven_labelled_spss", "labelled_spss")) && requireNamespace("haven", quietly = TRUE))
      x <- haven::zap_missing(x)
    if (inherits(x, c("haven_labelled", "labelled", "haven_labelled_spss", "labelled_spss"))) {
      if (requireNamespace("haven", quietly = TRUE)) x <- haven::zap_labels(x)
      else class(x) <- setdiff(class(x), c("haven_labelled", "labelled", "haven_labelled_spss", "labelled_spss"))
    }
    out[[i]] <- x
  }
  out
}

datos_preview_allqu <- function(datos) {
  out <- datos_planos_allqu(datos)
  for (i in seq_along(out)) if (is.list(out[[i]]) && !is.data.frame(out[[i]]))
    out[[i]] <- vapply(out[[i]], function(z) paste(as.character(z), collapse=", "), character(1))
  out
}

zap_missing_seguro <- function(datos) {
  if (!requireNamespace("haven", quietly = TRUE)) return(datos)
  out <- datos
  for (i in seq_along(out)) {
    if (inherits(out[[i]], c("haven_labelled_spss", "labelled_spss"))) {
      out[[i]] <- haven::zap_missing(out[[i]])
    }
  }
  out
}

informe_conversion <- function(datos, meta_ext, origen, formato, advertencias = character(), meta_contrato = NULL) {
  tipos <- if (!is.null(meta_contrato) && nrow(meta_contrato)) meta_contrato$Tipo else vapply(datos, inferir_tipo_ayllu, character(1))
  list(
    origen = origen,
    formato = formato,
    fecha = as.character(Sys.time()),
    casos = nrow(datos),
    variables = ncol(datos),
    categoricas = sum(vapply(tipos, tipo_es_categorico_ayllu, logical(1))),
    cuantitativas = sum(vapply(tipos, tipo_es_cuantitativo_ayllu, logical(1))),
    posibles_items = sum(meta_ext$Posible_item, na.rm = TRUE),
    variables_con_etiqueta = sum(nzchar(meta_ext$Etiqueta_origen) & meta_ext$Etiqueta_origen != meta_ext$Variable),
    variables_con_value_labels = sum(nzchar(meta_ext$Etiquetas_valores)),
    variables_con_missing_origen = sum(nzchar(meta_ext$Missing_origen)),
    advertencias = unique(advertencias)
  )
}

construir_proyecto_allqu <- function(datos, nombre_archivo, nombre_proyecto,
                                     formato_origen = "", advertencias = character(),
                                     metadatos_preparados = NULL) {
  datos_origen <- as.data.frame(datos, check.names = FALSE)
  met <- metadatos_preparados %||% capturar_metadata_allqu(datos_origen, origen = nombre_archivo %||% "Importación")
  datos <- datos_planos_allqu(datos_origen)
  datos <- allqu_validate_data(datos)
  met$contrato <- normalizar_contrato_allqu_ayllu(met$raw, datos)
  met$contrato$Etiqueta <- met$extendida$Etiqueta_origen
  met$contrato$Origen <- nombre_archivo %||% "Importación"
  inf <- informe_conversion(datos, met$extendida, nombre_archivo, formato_origen, advertencias, met$contrato)
  inf$diccionario <- met$resumen_diccionario %||% NULL

  codigo_conversion <- paste0(
    "# Proyecto convertido a Allqu\n",
    "# Origen: ", nombre_archivo, "\n",
    "# Formato: ", formato_origen, "\n",
    "# Casos: ", nrow(datos), "\n",
    "# Variables: ", ncol(datos), "\n",
    "# Posibles ítems detectados (solo sugerencia): ", inf$posibles_items, "\n"
  )

  base_id <- "convertida"
  base <- list(
    id = base_id,
    etiqueta = paste0("Base convertida · ", basename(nombre_archivo)),
    datos = datos,
    origen = paste0("Allqu Tariq · ", formato_origen),
    metadatos = met$contrato,
    actualizado = as.character(Sys.time())
  )

  list(
    formato = "allqu_suite_project",
    version_formato = ALLQU_FORMAT_VERSION,
    version_suite = ALLQU_AYLLU_VERSION,
    generado_por = "Allqu Tariq",
    compatibilidad_ayllu = ALLQU_AYLLU_VERSION,
    guardado_en = as.character(Sys.time()),
    nombre_archivo = basename(nombre_archivo),
    nombre_proyecto = nombre_proyecto,
    datos_originales = datos,
    datos_activos = datos,
    bases = setNames(list(base), base_id),
    base_activa_id = base_id,
    allqucha_state = list(
      meta = met$raw,
      contrato = met$contrato,
      instrumentos = instrumentos_desde_contrato(met$contrato, datos),
      scores = list(),
      reliability = list(),
      purpose = list(),
      code = list(list(title = "Conversión a Allqu", code = codigo_conversion, time = Sys.time())),
      conversion = inf,
      metadata_origen = met$extendida
    ),
    metadatos_variables = met$contrato,
    allqu_state = NULL,
    hatun_state = NULL,
    yupaq_state = NULL
  )
}

# Cifrado compatible con proyectos Allqu de formato 3.
ALLQU_MAGIC <- charToRaw("ALLQU103")
allqu_project_key <- function(password, salt) {
  if (!requireNamespace("openssl", quietly = TRUE)) stop("Falta el paquete 'openssl'.")
  openssl::bcrypt_pbkdf(password, salt = salt, rounds = 64L, size = 32L)
}

allqu_encrypt_project <- function(object, password, file) {
  if (nchar(password, type = "chars") < 10L) stop("La contraseña debe tener al menos 10 caracteres.")
  if (!requireNamespace("openssl", quietly = TRUE)) stop("Falta el paquete 'openssl'.")
  salt_enc <- openssl::rand_bytes(16)
  salt_mac <- openssl::rand_bytes(16)
  iv <- openssl::rand_bytes(16)
  key_enc <- allqu_project_key(password, salt_enc)
  key_mac <- allqu_project_key(password, salt_mac)
  plain <- serialize(object, NULL, xdr = TRUE)
  cipher_obj <- openssl::aes_cbc_encrypt(plain, key = key_enc, iv = iv)
  cipher <- as.raw(unclass(cipher_obj))
  mac <- as.raw(unclass(openssl::sha256(c(ALLQU_MAGIC, salt_enc, salt_mac, iv, cipher), key = key_mac)))
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(ALLQU_MAGIC, con); writeBin(salt_enc, con); writeBin(salt_mac, con)
  writeBin(iv, con); writeBin(mac, con); writeBin(cipher, con)
  invisible(TRUE)
}

safe_project_filename <- function(x) {
  x <- trimws(x %||% "")
  if (!nzchar(x)) x <- "Proyecto_Allqu"
  x <- iconv(x, to = "ASCII//TRANSLIT", sub = "")
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  if (!nzchar(x)) x <- "Proyecto_Allqu"
  x
}

# ============================================================
# v0.2.0 — APERTURA Y EXPORTACIÓN DE PROYECTOS .allqu
# ============================================================

allqu_is_encrypted <- function(file) {
  con <- file(file, open = "rb")
  on.exit(close(con), add = TRUE)
  hdr <- readBin(con, what = "raw", n = length(ALLQU_MAGIC))
  identical(hdr, ALLQU_MAGIC)
}

allqu_decrypt_project <- function(file, password) {
  if (!requireNamespace("openssl", quietly = TRUE)) stop("Falta el paquete 'openssl'.")
  con <- file(file, open = "rb")
  on.exit(close(con), add = TRUE)
  magic <- readBin(con, "raw", n = length(ALLQU_MAGIC))
  if (!identical(magic, ALLQU_MAGIC)) stop("El archivo no usa el cifrado reconocido por Allqu.")
  salt_enc <- readBin(con, "raw", n = 16L)
  salt_mac <- readBin(con, "raw", n = 16L)
  iv <- readBin(con, "raw", n = 16L)
  mac <- readBin(con, "raw", n = 32L)
  cipher <- readBin(con, "raw", n = file.info(file)$size)
  key_enc <- allqu_project_key(password, salt_enc)
  key_mac <- allqu_project_key(password, salt_mac)
  expected <- as.raw(unclass(openssl::sha256(c(ALLQU_MAGIC, salt_enc, salt_mac, iv, cipher), key = key_mac)))
  if (!identical(mac, expected)) stop("Contraseña incorrecta o proyecto dañado.")
  plain <- tryCatch(openssl::aes_cbc_decrypt(cipher, key = key_enc, iv = iv), error = function(e) NULL)
  if (is.null(plain)) stop("No se pudo descifrar el proyecto.")
  unserialize(plain)
}

leer_proyecto_allqu <- function(file, password = "") {
  p <- if (allqu_is_encrypted(file)) {
    if (!nzchar(password)) stop("Este proyecto está protegido. Ingrese la contraseña.")
    allqu_decrypt_project(file, password)
  } else readRDS(file)
  if (!is.list(p) || !identical(p$formato %||% "", "allqu_suite_project"))
    stop("El archivo no parece ser un proyecto Allqu compatible.")
  p
}

datos_exportables_allqu <- function(proyecto) {
  d <- proyecto$datos_activos %||% proyecto$datos_originales
  if (is.null(d) && length(proyecto$bases %||% list())) {
    id <- proyecto$base_activa_id %||% names(proyecto$bases)[[1]]
    d <- proyecto$bases[[id]]$datos
  }
  if (is.null(d)) stop("El proyecto no contiene una base activa exportable.")
  as.data.frame(d, check.names = FALSE)
}


# ============================================================
# v0.2.1 — exportación robusta y comprobación previa
# ============================================================

preparar_datos_exportacion_allqu <- function(datos, formato) {
  out <- as.data.frame(datos, check.names = FALSE)
  formato <- tolower(formato)

  # Los formatos tabulares no admiten columnas-lista de forma portable.
  for (i in seq_along(out)) {
    x <- out[[i]]
    if (is.list(x) && !is.data.frame(x)) {
      out[[i]] <- vapply(x, function(z) {
        if (is.null(z) || !length(z)) return(NA_character_)
        paste(as.character(z), collapse = "; ")
      }, character(1))
    }
  }

  # Para CSV y Excel privilegiamos una tabla plana y transportable.
  if (formato %in% c("csv", "xlsx")) return(datos_planos_allqu(out))

  # Haven puede conservar etiquetas compatibles. Se eliminan únicamente
  # los missing definidos por SPSS que pueden bloquear otros escritores.
  if (formato %in% c("sav", "dta", "xpt")) return(zap_missing_seguro(out))

  out
}

exportar_datos_allqu <- function(datos, file, formato) {
  formato <- tolower(formato)
  datos2 <- preparar_datos_exportacion_allqu(datos, formato)

  if (formato == "csv") {
    utils::write.csv(datos2, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  } else if (formato == "xlsx") {
    if (!requireNamespace("rio", quietly = TRUE)) stop("Falta el paquete 'rio' para exportar a Excel.", call. = FALSE)
    rio::export(datos2, file, format = "xlsx")
  } else if (formato == "sav") {
    if (!requireNamespace("haven", quietly = TRUE)) stop("Falta el paquete 'haven' para exportar a SPSS.", call. = FALSE)
    haven::write_sav(datos2, file)
  } else if (formato == "dta") {
    if (!requireNamespace("haven", quietly = TRUE)) stop("Falta el paquete 'haven' para exportar a Stata.", call. = FALSE)
    haven::write_dta(datos2, file)
  } else if (formato == "rds") {
    saveRDS(datos2, file, compress = "xz")
  } else if (formato == "xpt") {
    if (!requireNamespace("haven", quietly = TRUE)) stop("Falta el paquete 'haven' para exportar a SAS Transport.", call. = FALSE)
    haven::write_xpt(datos2, file)
  } else {
    stop("Formato de exportación no reconocido.", call. = FALSE)
  }

  if (!file.exists(file) || is.na(file.info(file)$size) || file.info(file)$size <= 0)
    stop("La exportación no produjo un archivo válido.", call. = FALSE)
  invisible(file)
}

validar_exportacion_allqu <- function(datos, formato) {
  formato <- tolower(formato %||% "xlsx")
  ext <- paste0(".", formato)
  tf <- tempfile("allqu_export_check_", fileext = ext)
  on.exit(unlink(tf, force = TRUE), add = TRUE)

  tryCatch({
    exportar_datos_allqu(datos, tf, formato)
    tam <- file.info(tf)$size
    if (!file.exists(tf) || is.na(tam) || tam <= 0)
      stop("No se pudo generar un archivo de salida válido.")
    list(ok = TRUE, mensaje = NULL, bytes = unname(tam))
  }, error = function(e) {
    list(ok = FALSE, mensaje = conditionMessage(e), bytes = 0)
  })
}
