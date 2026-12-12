# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU TARIQ — LECTORES UNIVERSALES
# v0.1.0
# ============================================================

`%||%` <- function(x, y) if (is.null(x)) y else x

requerir_paquete <- function(pkg, formato = NULL) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    suf <- if (is.null(formato)) "" else paste0(" para importar ", formato)
    stop("Falta el paquete '", pkg, "'", suf, ". Ejecute INSTALAR_PAQUETES.R.")
  }
  invisible(TRUE)
}

extension_allqu <- function(nombre) {
  z <- tolower(basename(nombre %||% ""))
  compuestas <- c(".csv.gz", ".tsv.gz", ".txt.gz")
  hit <- compuestas[endsWith(z, compuestas)]
  if (length(hit)) return(hit[[1]])
  ext <- tools::file_ext(z)
  if (!nzchar(ext)) return("")
  paste0(".", ext)
}

formatos_allqu_soportados <- function() {
  data.frame(
    Familia = c(
      "Texto", "Texto", "Texto", "Texto",
      "Excel", "Excel", "OpenDocument",
      "SPSS", "SPSS", "SPSS",
      "Stata", "SAS", "SAS",
      "R", "R", "R",
      "JSON", "DBF", "SQLite",
      "Parquet", "Feather/Arrow", "FST",
      "ARFF", "Minitab", "Systat", "Octave", "Epi Info", "jamovi", "JASP", "MATLAB",
      "Contenedor", "Fallback"
    ),
    Extensiones = c(
      ".csv", ".tsv", ".txt/.dat/.csv.gz/.tsv.gz/.txt.gz", ".psv",
      ".xlsx", ".xls", ".ods",
      ".sav", ".zsav", ".por",
      ".dta", ".sas7bdat", ".xpt",
      ".rds", ".rda", ".RData",
      ".json", ".dbf", ".sqlite/.sqlite3/.db",
      ".parquet", ".feather/.arrow", ".fst",
      ".arff", ".mtp (MWX/MPX: fallback)", ".syd/.systat", ".octave", ".rec", ".omv", ".jasp", ".mat",
      ".zip", "Otros mediante rio::import()"
    ),
    Lector = c(
      "readr", "readr", "readr", "readr",
      "readxl", "readxl", "readODS",
      "haven", "haven", "haven",
      "haven", "haven", "haven",
      "base R", "base R", "base R",
      "jsonlite", "foreign", "DBI + RSQLite",
      "arrow", "arrow", "fst",
      "foreign", "foreign", "foreign", "foreign", "foreign", "jmvReadWrite", "ZIP + SQLite", "R.matlab",
      "utils::unzip", "rio"
    ),
    stringsAsFactors = FALSE
  )
}

extension_es_soportada <- function(nombre) {
  ext <- extension_allqu(nombre)
  ext %in% c(
    ".csv", ".tsv", ".txt", ".dat", ".psv", ".csv.gz", ".tsv.gz", ".txt.gz",
    ".xlsx", ".xls", ".ods",
    ".sav", ".zsav", ".por", ".dta", ".sas7bdat", ".xpt",
    ".rds", ".rda", ".rdata", ".json", ".dbf",
    ".sqlite", ".sqlite3", ".db", ".parquet", ".feather", ".arrow", ".fst",
    ".arff", ".mtp", ".syd", ".systat", ".octave", ".rec", ".omv", ".jasp", ".mat", ".zip"
  )
}

normalizar_tabla_importada <- function(x, nombre = "datos") {
  if (inherits(x, "tbl_df")) x <- as.data.frame(x, check.names = FALSE)
  if (is.matrix(x)) x <- as.data.frame(x, check.names = FALSE)
  if (!is.data.frame(x)) {
    if (is.list(x) && length(x) && all(vapply(x, function(z) is.atomic(z) || is.factor(z), logical(1)))) {
      lens <- vapply(x, length, integer(1))
      if (length(unique(lens)) == 1L) x <- as.data.frame(x, check.names = FALSE)
    }
  }
  if (!is.data.frame(x)) stop("'", nombre, "' no es una tabla rectangular compatible.")

  originales_crudos <- names(x)
  if (is.null(originales_crudos)) originales_crudos <- rep("", ncol(x))
  originales <- originales_crudos
  vacios <- !nzchar(trimws(originales))
  if (any(vacios)) originales[vacios] <- paste0("Variable_", which(vacios))
  nuevos <- make.unique(originales, sep = "_")
  names(x) <- nuevos

  list(
    datos = as.data.frame(x, check.names = FALSE),
    nombres_corregidos = !identical(originales_crudos, nuevos),
    nombres_originales = originales_crudos,
    nombres_finales = nuevos
  )
}

extraer_tablas_objeto <- function(obj, prefijo = "datos") {
  if (is.data.frame(obj) || is.matrix(obj)) return(setNames(list(obj), prefijo))
  if (is.list(obj)) {
    out <- list()
    for (nm in names(obj) %||% seq_along(obj)) {
      z <- obj[[nm]]
      if (is.data.frame(z) || is.matrix(z)) out[[as.character(nm)]] <- z
    }
    if (length(out)) return(out)
    if (length(obj) && all(vapply(obj, function(z) is.atomic(z) || is.factor(z), logical(1)))) {
      lens <- vapply(obj, length, integer(1))
      if (length(unique(lens)) == 1L) return(setNames(list(as.data.frame(obj, check.names = FALSE)), prefijo))
    }
  }
  stop("El archivo no contiene una tabla rectangular reconocible.")
}

leer_texto <- function(path, ext) {
  requerir_paquete("readr", "texto delimitado")
  delim <- switch(ext,
    ".csv" = ",",
    ".tsv" = "\t",
    ".psv" = "|",
    ".csv.gz" = ",",
    ".tsv.gz" = "\t",
    NULL
  )
  if (is.null(delim)) {
    x <- readr::read_delim(path, delim = NULL, show_col_types = FALSE, progress = FALSE, name_repair = "minimal")
  } else {
    x <- readr::read_delim(path, delim = delim, show_col_types = FALSE, progress = FALSE, name_repair = "minimal")
  }
  list(tablas = list(Datos = x), advertencias = character())
}

leer_excel <- function(path) {
  requerir_paquete("readxl", "Excel")
  hojas <- readxl::excel_sheets(path)
  tabs <- setNames(lapply(hojas, function(h) readxl::read_excel(path, sheet = h, .name_repair = "minimal")), hojas)
  list(tablas = tabs, advertencias = if (length(hojas) > 1L) paste0("El libro contiene ", length(hojas), " hojas. Seleccione cuál convertir.") else character())
}

leer_ods <- function(path) {
  requerir_paquete("readODS", "ODS")
  hojas <- tryCatch(readODS::list_ods_sheets(path), error = function(e) NULL)
  if (is.null(hojas) || !length(hojas)) {
    return(list(tablas = list(Datos = readODS::read_ods(path, sheet = 1)), advertencias = "No fue posible enumerar las hojas; se cargó la primera."))
  }
  tabs <- setNames(lapply(seq_along(hojas), function(i) readODS::read_ods(path, sheet = i)), hojas)
  list(tablas = tabs, advertencias = if (length(hojas) > 1L) paste0("El archivo contiene ", length(hojas), " hojas.") else character())
}

leer_haven <- function(path, ext) {
  requerir_paquete("haven", "archivo estadístico")
  x <- switch(ext,
    ".sav" = haven::read_sav(path, user_na = TRUE),
    ".zsav" = haven::read_sav(path, user_na = TRUE),
    ".por" = haven::read_por(path, user_na = TRUE),
    ".dta" = haven::read_dta(path),
    ".sas7bdat" = haven::read_sas(path),
    ".xpt" = haven::read_xpt(path),
    stop("Extensión haven no reconocida: ", ext)
  )
  list(tablas = list(Datos = x), advertencias = character())
}

leer_r_serializado <- function(path, ext) {
  advert <- "Seguridad: abra archivos RDS/RData únicamente si confía en su origen."
  if (ext == ".rds") {
    obj <- readRDS(path)
    return(list(tablas = extraer_tablas_objeto(obj), advertencias = advert))
  }
  e <- new.env(parent = emptyenv())
  nms <- load(path, envir = e)
  tabs <- list()
  for (nm in nms) {
    z <- e[[nm]]
    if (is.data.frame(z) || is.matrix(z)) tabs[[nm]] <- z
  }
  if (!length(tabs)) stop("El archivo RData/RDA no contiene data.frames ni matrices.")
  list(tablas = tabs, advertencias = advert)
}

leer_json <- function(path) {
  requerir_paquete("jsonlite", "JSON")
  obj <- jsonlite::fromJSON(path, flatten = TRUE, simplifyDataFrame = TRUE)
  list(tablas = extraer_tablas_objeto(obj), advertencias = character())
}

leer_sqlite <- function(path) {
  requerir_paquete("DBI", "SQLite")
  requerir_paquete("RSQLite", "SQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  tablas <- DBI::dbListTables(con)
  if (!length(tablas)) stop("La base SQLite no contiene tablas.")
  out <- setNames(lapply(tablas, function(nm) DBI::dbReadTable(con, nm, check.names = FALSE)), tablas)
  list(tablas = out, advertencias = if (length(tablas) > 1L) paste0("La base contiene ", length(tablas), " tablas. Seleccione una.") else character())
}

leer_foreign <- function(path, ext) {
  requerir_paquete("foreign", "formato legado")
  x <- switch(ext,
    ".dbf" = foreign::read.dbf(path, as.is = FALSE),
    ".arff" = foreign::read.arff(path),
    ".mtp" = foreign::read.mtp(path),
    ".syd" = foreign::read.systat(path),
    ".systat" = foreign::read.systat(path),
    ".octave" = foreign::read.octave(path),
    ".rec" = foreign::read.epiinfo(path),
    stop("Formato foreign no reconocido: ", ext)
  )
  list(tablas = extraer_tablas_objeto(x), advertencias = character())
}

leer_columnares <- function(path, ext) {
  if (ext == ".fst") {
    requerir_paquete("fst", "FST")
    return(list(tablas = list(Datos = fst::read_fst(path, as.data.table = FALSE)), advertencias = character()))
  }
  requerir_paquete("arrow", "Parquet/Feather")
  x <- switch(ext,
    ".parquet" = arrow::read_parquet(path, as_data_frame = TRUE),
    ".feather" = arrow::read_feather(path, as_data_frame = TRUE),
    ".arrow" = as.data.frame(arrow::read_ipc_file(path)),
    stop("Formato columnar no reconocido: ", ext)
  )
  list(tablas = list(Datos = x), advertencias = character())
}

leer_zip_seguro <- function(path) {
  info <- utils::unzip(path, list = TRUE)
  if (!nrow(info)) stop("El ZIP está vacío.")
  if (nrow(info) > 100L) stop("El ZIP contiene demasiados archivos (máximo 100).")
  nombres <- info$Name
  if (any(grepl("(^/|^\\\\|(^|/|\\\\)\\.\\.($|/|\\\\))", nombres))) stop("El ZIP contiene rutas inseguras.")
  if (sum(info$Length, na.rm = TRUE) > 300 * 1024^2) stop("El contenido descomprimido supera 300 MB.")

  td <- tempfile("allqu_zip_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(path, exdir = td)

  candidatos <- file.path(td, nombres)
  candidatos <- candidatos[file.exists(candidatos) & !dir.exists(candidatos)]
  candidatos <- candidatos[vapply(basename(candidatos), extension_es_soportada, logical(1))]
  candidatos <- candidatos[extension_allqu(basename(candidatos)) != ".zip"]
  if (!length(candidatos)) stop("El ZIP no contiene archivos tabulares/estadísticos reconocidos.")

  out <- list(); adv <- character()
  for (f in candidatos) {
    r <- tryCatch(leer_archivo_universal(f, basename(f), permitir_r = FALSE, permitir_zip = FALSE), error = function(e) e)
    if (inherits(r, "error")) {
      adv <- c(adv, paste0(basename(f), ": ", conditionMessage(r)))
      next
    }
    for (nm in names(r$tablas)) out[[paste0(basename(f), " :: ", nm)]] <- r$tablas[[nm]]
    adv <- c(adv, r$advertencias)
  }
  if (!length(out)) stop("No fue posible extraer ninguna tabla utilizable del ZIP.")
  list(tablas = out, advertencias = unique(adv))
}

leer_jamovi <- function(path) {
  requerir_paquete("jmvReadWrite", "jamovi OMV")
  x <- jmvReadWrite::read_omv(fleInp = path, useFlt = FALSE, rmMsVl = FALSE, sveAtt = TRUE, getSyn = FALSE, getHTM = FALSE)
  list(tablas = list(Datos = x), advertencias = "Se conservaron atributos de jamovi cuando fue posible. Revise filtros y valores perdidos antes de crear el proyecto.")
}

leer_jasp <- function(path) {
  info <- utils::unzip(path, list = TRUE)
  if (!nrow(info)) stop("El archivo JASP está vacío o dañado.")
  if (sum(info$Length, na.rm = TRUE) > 300 * 1024^2) stop("El proyecto JASP descomprimido supera 300 MB.")
  hit <- which(basename(info$Name) == "internal.sqlite")
  if (!length(hit)) stop("No se encontró internal.sqlite dentro del archivo JASP.")
  td <- tempfile("allqu_jasp_"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(path, files = info$Name[hit[[1]]], exdir = td)
  sqlite <- file.path(td, info$Name[hit[[1]]])
  r <- leer_sqlite(sqlite)
  r$advertencias <- unique(c(r$advertencias, "JASP se abrió desde su base SQLite interna. Seleccione la tabla que contiene los datos del estudio y revise la vista previa."))
  r
}

leer_matlab <- function(path) {
  requerir_paquete("R.matlab", "MATLAB MAT")
  obj <- R.matlab::readMat(path)
  list(tablas = extraer_tablas_objeto(obj), advertencias = "Los archivos MAT pueden contener estructuras no tabulares; solo se conservaron objetos convertibles a tabla.")
}

leer_con_rio <- function(path) {
  requerir_paquete("rio", "formato no registrado")
  x <- rio::import(path)
  list(tablas = extraer_tablas_objeto(x), advertencias = "Archivo importado mediante el adaptador genérico rio::import(). Revise cuidadosamente la conversión.")
}

leer_archivo_universal <- function(path, nombre, permitir_r = FALSE, permitir_zip = TRUE) {
  ext <- extension_allqu(nombre)
  res <- tryCatch({
    if (ext %in% c(".csv", ".tsv", ".txt", ".dat", ".psv", ".csv.gz", ".tsv.gz", ".txt.gz")) leer_texto(path, ext)
    else if (ext %in% c(".xlsx", ".xls")) leer_excel(path)
    else if (ext == ".ods") leer_ods(path)
    else if (ext %in% c(".sav", ".zsav", ".por", ".dta", ".sas7bdat", ".xpt")) leer_haven(path, ext)
    else if (ext %in% c(".rds", ".rda", ".rdata")) {
      if (!isTRUE(permitir_r)) stop("Los archivos RDS/RData requieren confirmar que confía en su origen.")
      leer_r_serializado(path, ext)
    }
    else if (ext == ".json") leer_json(path)
    else if (ext %in% c(".sqlite", ".sqlite3", ".db")) leer_sqlite(path)
    else if (ext %in% c(".dbf", ".arff", ".mtp", ".syd", ".systat", ".octave", ".rec")) leer_foreign(path, ext)
    else if (ext == ".omv") leer_jamovi(path)
    else if (ext == ".jasp") leer_jasp(path)
    else if (ext == ".mat") leer_matlab(path)
    else if (ext %in% c(".parquet", ".feather", ".arrow", ".fst")) leer_columnares(path, ext)
    else if (ext == ".zip" && isTRUE(permitir_zip)) leer_zip_seguro(path)
    else leer_con_rio(path)
  }, error = function(e) e)
  if (inherits(res, "error")) stop(conditionMessage(res))

  limpias <- list(); adv <- res$advertencias %||% character()
  for (nm in names(res$tablas)) {
    zz <- normalizar_tabla_importada(res$tablas[[nm]], nm)
    limpias[[nm]] <- zz$datos
    if (anyDuplicated(zz$nombres_originales) || any(!nzchar(trimws(zz$nombres_originales)))) {
      adv <- c(adv, paste0("En '", nm, "' se corrigieron nombres vacíos o duplicados para cumplir el contrato Allqu."))
    }
  }
  list(
    tablas = limpias,
    formato = ext,
    familia = switch(ext,
      ".sav"="SPSS", ".zsav"="SPSS", ".por"="SPSS", ".dta"="Stata",
      ".sas7bdat"="SAS", ".xpt"="SAS", ".xlsx"="Excel", ".xls"="Excel", ".ods"="ODS",
      ".parquet"="Parquet", ".feather"="Feather", ".arrow"="Arrow", ".fst"="FST",
      ".sqlite"="SQLite", ".sqlite3"="SQLite", ".db"="SQLite", ".zip"="ZIP",
      if (ext %in% c(".csv", ".tsv", ".txt", ".dat", ".psv", ".csv.gz", ".tsv.gz", ".txt.gz")) "Texto" else toupper(sub("^\\.", "", ext))
    ),
    advertencias = unique(adv)
  )
}
