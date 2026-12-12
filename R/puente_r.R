# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU AYLLU v1.2.0 · PUENTE REPRODUCIBLE HACIA R
#
# Estas funciones NO consultan modelos de IA durante el uso.
# Organizan código, datos y explicaciones mediante reglas y
# plantillas deterministas incorporadas al software.
# ============================================================

allqu_codigo_pistas <- function(codigo) {
  codigo <- paste(codigo %||% "", collapse = "\n")
  pistas <- character(0)
  if (grepl("<-", codigo, fixed = TRUE)) pistas <- c(pistas, "`<-` guarda el resultado de una operación en un objeto para reutilizarlo después.")
  if (grepl("readRDS\\(", codigo)) pistas <- c(pistas, "`readRDS()` abre el archivo RDS preparado para reproducir el análisis.")
  if (grepl("\\$", codigo)) pistas <- c(pistas, "`$` selecciona una variable dentro de una base u objeto de R.")
  if (grepl("~", codigo, fixed = TRUE)) pistas <- c(pistas, "En una fórmula de R, `~` separa el resultado que se modela de los predictores.")
  if (grepl(" \\+ ", codigo)) pistas <- c(pistas, "En una fórmula, `+` incorpora predictores al modelo; no significa sumar sus valores.")
  if (grepl("\\*", codigo)) pistas <- c(pistas, "En una fórmula, `*` incluye los efectos principales y su interacción.")
  if (grepl("\\(1 ?\\|", codigo)) pistas <- c(pistas, "`(1 | grupo)` introduce un intercepto aleatorio y reconoce que varias observaciones pertenecen a la misma unidad o grupo.")
  if (grepl("cor.test\\(", codigo)) pistas <- c(pistas, "`cor.test()` calcula el coeficiente de correlación y su inferencia según el método indicado.")
  if (grepl("t.test\\(", codigo)) pistas <- c(pistas, "`t.test()` realiza comparaciones de medias; sus argumentos indican si las observaciones son pareadas y si se asumen varianzas iguales.")
  if (grepl("wilcox.test\\(", codigo)) pistas <- c(pistas, "`wilcox.test()` trabaja con rangos y responde a una pregunta distinta de una comparación paramétrica de medias.")
  if (grepl("lm\\(", codigo)) pistas <- c(pistas, "`lm()` estima un modelo lineal a partir de la fórmula especificada.")
  if (grepl("glm\\(", codigo)) pistas <- c(pistas, "`glm()` estima un modelo lineal generalizado; `family` define la distribución y el enlace.")
  if (grepl("lmer\\(", codigo)) pistas <- c(pistas, "`lmer()` estima un modelo lineal mixto con efectos fijos y aleatorios.")
  if (grepl("Mclust\\(", codigo)) pistas <- c(pistas, "`Mclust()` compara modelos de mezcla; los perfiles resultantes son una representación estadística y no tipos naturales de personas.")
  if (grepl("cfa\\(", codigo)) pistas <- c(pistas, "`cfa()` estima el modelo factorial confirmatorio especificado en `lavaan`.")
  if (grepl("fa\\(", codigo)) pistas <- c(pistas, "`fa()` estima un análisis factorial exploratorio con el número de factores, método y rotación indicados.")
  if (grepl("alpha\\(", codigo)) pistas <- c(pistas, "`alpha()` calcula indicadores asociados con alfa; un valor alto no demuestra por sí solo unidimensionalidad ni validez.")
  if (grepl("omega\\(", codigo)) pistas <- c(pistas, "`omega()` estima coeficientes omega bajo el modelo implementado; no es un certificado automático de calidad del instrumento.")
  if (!length(pistas)) pistas <- "Lea cada función y argumento como una traducción de las decisiones que configuró en la interfaz."
  unique(pistas)
}

allqu_codigo_pistas_ui <- function(codigo) {
  pistas <- allqu_codigo_pistas(codigo)
  shiny::tags$details(
    class = "ayuda-plegable puente-r-explicacion",
    shiny::tags$summary(shiny::strong("Entender este código paso a paso")),
    shiny::div(class = "ayuda-contenido", shiny::tags$ul(lapply(pistas, shiny::tags$li)))
  )
}

allqu_reproducir_r_ui <- function(codigo, decision = NULL, analisis = "este análisis", resultados_clave = NULL) {
  shiny::div(
    class = "puente-r",
    shiny::h4("Reproducir en R"),
    shiny::p("El objetivo de esta sección es que pueda salir de Allqu Ayllu y ejecutar directamente en R el análisis que acaba de construir."),
    shiny::div(
      class = "puente-r-pasos",
      shiny::strong("Recorrido"),
      shiny::tags$ol(
        shiny::tags$li("Descargue o prepare los datos utilizados por el análisis."),
        shiny::tags$li("Abra R o RStudio y cargue la base."),
        shiny::tags$li("Ejecute el código en el orden mostrado."),
        shiny::tags$li("Compare los resultados clave con los obtenidos en Allqu Ayllu."),
        shiny::tags$li("Cuando comprenda la sintaxis, modifique una decisión y observe qué cambia.")
      )
    ),
    if (!is.null(decision) && nzchar(decision)) shiny::div(class = "alert puente-r-decision", shiny::strong("Qué va a reproducir: "), decision),
    shiny::p(class = "nota-control", "El script se construye de forma determinista a partir de plantillas incorporadas en Allqu Ayllu. Durante su producción no se consulta un modelo de IA generativa."),
    shiny::h5("Código reproducible"),
    # v1.2.0: sin espacios iniciales sobrantes en la primera línea mostrada.
    shiny::tags$pre(shiny::tags$code(sub("^[[:space:]]+", "", paste(codigo, collapse = "\n")), .noWS = "outside"), .noWS = "inside"),
    allqu_codigo_pistas_ui(codigo),
    if (!is.null(resultados_clave)) shiny::div(class="puente-r-comprobar", shiny::h5("Compruebe la réplica"), resultados_clave) else NULL,
    shiny::div(class="alert alert-light", shiny::strong("Siguiente paso"), shiny::p("Después de obtener el mismo resultado en R, pruebe una modificación sencilla y vuelva a ejecutar el código. La meta es que progresivamente pueda continuar sin depender de la interfaz."))
  )
}

allqu_resumen_dataset_ui <- function(datos, transformaciones = character(0)) {
  if (is.null(datos)) return(NULL)
  clases <- vapply(datos, function(x) paste(class(x), collapse="/"), character(1))
  shiny::tagList(
    shiny::p(paste0("Datos preparados para este análisis: ", nrow(datos), " filas y ", ncol(datos), " variables.")),
    shiny::tags$details(
      class="ayuda-plegable",
      shiny::tags$summary("Ver estructura de los datos"),
      shiny::div(class="ayuda-contenido",
        shiny::tags$ul(lapply(names(datos), function(v) shiny::tags$li(paste0(v, ": ", clases[[v]]))))
      )
    ),
    if (length(transformaciones)) shiny::tags$details(
      class="ayuda-plegable",
      shiny::tags$summary("Cómo se prepararon estos datos"),
      shiny::div(class="ayuda-contenido", shiny::tags$ul(lapply(transformaciones, shiny::tags$li)))
    ) else NULL
  )
}

# Versión de R registrada en el renv.lock de la suite (por ejemplo, "4.5.1").
allqu_version_r_lock <- function(lock = file.path(getwd(), "renv.lock")) {
  if (is.null(lock) || !file.exists(lock)) return(NA_character_)
  version <- tryCatch(jsonlite::read_json(lock)$R$Version, error = function(e) NULL)
  if (is.null(version)) NA_character_ else as.character(version)
}

# Línea del LEEME que indica qué R instalar antes de abrir el proyecto.
allqu_leeme_version_r <- function(lock) {
  version <- allqu_version_r_lock(lock)
  if (is.na(version)) return(character())
  serie <- sub("^(\\d+\\.\\d+).*$", "\\1", version)
  c(paste0("0. Use R ", serie, ".x (Allqu Ayllu usó R ", version, "). Con otra serie de R, ",
           "las versiones fijadas no se instalan. Descárguelo desde https://cloud.r-project.org, ",
           "en «Previous releases» si ya no es la versión actual."),
    "")
}

allqu_archivos_proyecto_r <- function(carpeta, nombre, lock, paquetes = character()) {
  writeLines(c("Version: 1.0", "", "RestoreWorkspace: No", "SaveWorkspace: No",
               "Encoding: UTF-8"), file.path(carpeta, paste0(nombre, ".Rproj")))
  if (is.null(lock) || !file.exists(lock)) return(invisible(FALSE))
  if (!file.copy(lock, carpeta)) stop("No se pudo incluir el entorno de R.")
  version <- allqu_version_r_lock(lock)
  serie <- if (is.na(version)) NA_character_ else sub("^(\\d+\\.\\d+).*$", "\\1", version)
  argumentos <- if (length(paquetes)) paste0(
    ", packages = ", paste(deparse(paquetes, width.cutoff = 75L), collapse = "\n")
  ) else ""
  comprobar_r <- if (is.na(serie)) character() else c(
    "# 1. Compruebe la versión de R. Las versiones fijadas solo se instalan en esta serie.",
    paste0('if (!startsWith(as.character(getRversion()), "', serie, '."))'),
    paste0('  stop("Este proyecto necesita R ', serie, '.x (Allqu Ayllu usó R ', version,
           '). Usted tiene R ", getRversion(), ".\\n",'),
    '       "Instale esa versión desde https://cloud.r-project.org (Previous releases) ",',
    '       "y vuelva a abrir el proyecto.", call. = FALSE)',
    ""
  )
  writeLines(c(
    "# Instale en este proyecto las versiones usadas por Allqu Ayllu.",
    "# Pulse Source y espere a que termine. Puede tardar varios minutos.",
    "",
    comprobar_r,
    "# 2. Instale renv si todavía no está disponible.",
    'if (!requireNamespace("renv", quietly = TRUE))',
    '  install.packages("renv", repos = "https://cloud.r-project.org")',
    "",
    "# 3. Instale los paquetes en la biblioteca de este proyecto, no en la personal.",
    paste0('renv::restore(project = ".", library = renv::paths$library(project = ".")',
           argumentos, ", prompt = FALSE)"),
    "",
    "# 4. Registre la versión de renv que usó para instalar. Los paquetes del análisis no cambian.",
    'renv::record(paste0("renv@", utils::packageVersion("renv")), project = ".")',
    "",
    "# 5. Active el proyecto. RStudio puede reiniciar la sesión; luego abra analisis.R.",
    'renv::activate(".")'
  ), file.path(carpeta, "instalar.R"))
  invisible(TRUE)
}

allqu_escribir_bundle_r <- function(file, datos, codigo, analisis = "Análisis", transformaciones = character(0), resultados_clave = character(0)) {
  stopifnot(is.data.frame(datos))
  td <- tempfile("allqu_r_")
  dir.create(td, recursive=TRUE, showWarnings=FALSE)
  on.exit(unlink(td, recursive=TRUE, force=TRUE), add=TRUE)
  saveRDS(datos, file.path(td, "datos_analisis.rds"))
  utils::write.csv(datos, file.path(td, "datos_analisis.csv"), row.names=FALSE, fileEncoding="UTF-8", na="")
  script <- c(
    "# ============================================================",
    paste0("# ", analisis, " · reproducido desde Allqu Ayllu"),
    "# Script construido determinísticamente desde la configuración del análisis.",
    "# No se consulta IA generativa al producir este archivo.",
    "# ============================================================",
    "datos <- readRDS(\"datos_analisis.rds\")",
    "str(datos)",
    "",
    codigo,
    "",
    "# Entorno de reproducción",
    "sessionInfo()"
  )
  writeLines(script, file.path(td, "analisis.R"), useBytes=TRUE)
  lock <- getOption("allqu.lock_proyecto_r")
  leeme <- c(
    "ALLQU AYLLU · REPRODUCIR EN R",
    "",
    paste0("Análisis: ", analisis),
    "",
    allqu_leeme_version_r(lock),
    "1. Descomprima el ZIP y abra Analisis.Rproj con RStudio.",
    "2. Si el ZIP trae instalar.R, ábralo y pulse Source para instalar las versiones del proyecto.",
    "3. Abra analisis.R y ejecute las líneas en orden.",
    "4. Compare la salida con los resultados mostrados por Allqu Ayllu.",
    "",
    "Punto de partida: el paquete incluye la base que alimentó el análisis.",
    "Esta descarga no incluye el archivo fuente ni ejecuta la preparación previa.",
    "",
    "Transformaciones y decisiones de datos:",
    if (length(transformaciones)) paste0("- ", transformaciones) else "- No se registraron transformaciones adicionales en este paquete.",
    "",
    "Resultados clave para comprobar:",
    if (length(resultados_clave)) paste0("- ", resultados_clave) else "- Revise los estadísticos principales mostrados en la aplicación.",
    "",
    "Allqu Ayllu busca desarrollar comprensión y criterio estadísticos. Esta carpeta permite, cuando resulte pertinente, continuar el análisis directamente en R; para comunicación académica formal se recomienda conservar los datos analíticos, el código y el entorno de reproducción."
  )
  writeLines(leeme, file.path(td, "LEEME.txt"), useBytes=TRUE)
  paquetes <- if (requireNamespace("renv", quietly = TRUE)) {
    tryCatch(
      unique(renv::dependencies(file.path(td, "analisis.R"), progress = FALSE)$Package),
      error = function(e) character()
    )
  } else character()
  paquetes <- setdiff(paquetes, rownames(installed.packages(priority = "base")))
  allqu_archivos_proyecto_r(td, "Analisis", lock, paquetes)
  old <- setwd(td)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  estado <- utils::zip(zipfile = file, files = list.files("."), flags = "-qX")
  if (estado != 0L || !file.exists(file)) stop("No se pudo generar el proyecto de R.")
}

allqu_marco_interpretacion_ui <- function(que_encontramos = NULL, que_significa = NULL, revisar = NULL, puede = NULL, no_puede = NULL, siguiente = NULL) {
  piezas <- list(
    list("Qué encontramos", que_encontramos, "evidencia"),
    list("Qué significa", que_significa, "evidencia"),
    list("Qué conviene revisar", revisar, "evidencia"),
    list("Qué puede concluir", puede, "evidencia"),
    list("Qué no puede concluir", no_puede, "limite"),
    list("Siguiente paso", siguiente, "decision")
  )
  shiny::div(class="interpretacion-guiada", lapply(piezas, function(z) {
    if (is.null(z[[2]]) || !nzchar(as.character(z[[2]]))) return(NULL)
    shiny::div(class=paste("interpretacion-bloque", paste0("interpretacion-", z[[3]])), shiny::h5(z[[1]]), shiny::p(z[[2]]))
  }))
}

# Tabla APA común para resultados técnicos, supuestos y diagnósticos.
# La interpretación narrativa usa allqu_marco_interpretacion_ui(), no esta función.
allqu_tabla_apa_ui <- function(tabla, titulo = NULL, nota = NULL, clase_extra = "") {
  if (is.null(tabla) || !nrow(as.data.frame(tabla))) return(NULL)
  x <- as.data.frame(tabla, check.names = FALSE)
  cab <- htmltools::tags$thead(htmltools::tags$tr(lapply(names(x), htmltools::tags$th)))
  cuerpo <- htmltools::tags$tbody(lapply(seq_len(nrow(x)), function(i) {
    htmltools::tags$tr(lapply(seq_len(ncol(x)), function(j) {
      v <- x[i, j]
      if (is.na(v)) v <- ""
      htmltools::tags$td(as.character(v))
    }))
  }))
  htmltools::tagList(
    if (!is.null(titulo) && nzchar(titulo)) htmltools::div(class="subtitulo-tabla-apa", htmltools::em(titulo)),
    htmltools::div(
      class=paste("tabla-apa-contenedor", clase_extra),
      htmltools::tags$table(class="table table-sm tabla-apa-pura", cab, cuerpo)
    ),
    if (!is.null(nota) && nzchar(nota)) htmltools::p(class="nota-tabla-apa", nota)
  )
}

# ============================================================
# v1.1.1 · Lectura determinista de figuras
# ============================================================
# La lectura se deriva de los mismos datos/modelos que generan la figura.
# No utiliza visión artificial ni consulta modelos generativos durante el uso.
allqu_lectura_grafico_ui <- function(que_representa,
                                     que_observamos,
                                     que_revisar,
                                     que_no_demuestra,
                                     uso = c("comunicacion", "diagnostico", "pedagogico")) {
  uso <- match.arg(uso)
  uso_txt <- switch(
    uso,
    comunicacion = "Figura de comunicación de resultados: puede ser útil en informes o manuscritos cuando aporta información que no queda suficientemente clara en la tabla. Debe acompañarse de las estimaciones numéricas pertinentes.",
    diagnostico = "Figura diagnóstica: se utiliza principalmente para revisar condiciones, observaciones influyentes o comportamiento del modelo; no necesita incluirse como resultado principal de una publicación.",
    pedagogico = "Figura pedagógica e interpretativa: ayuda a comprender la estructura del resultado. Su inclusión en una publicación depende de que aporte información sustantiva y no duplique innecesariamente una tabla."
  )
  htmltools::tags$details(
    class = "lectura-grafico",
    open = "open",
    htmltools::tags$summary(htmltools::tags$strong("Cómo leer esta figura")),
    htmltools::div(
      class = "lectura-grafico-contenido interpretacion-guiada",
      htmltools::div(class="interpretacion-bloque interpretacion-evidencia", htmltools::h5("Qué representa"), htmltools::p(que_representa)),
      htmltools::div(class="interpretacion-bloque interpretacion-evidencia", htmltools::h5("Qué observamos en estos datos"), htmltools::p(que_observamos)),
      htmltools::div(class="interpretacion-bloque interpretacion-evidencia", htmltools::h5("Qué conviene revisar"), htmltools::p(que_revisar)),
      htmltools::div(class="interpretacion-bloque interpretacion-limite", htmltools::h5("Qué no demuestra"), htmltools::p(que_no_demuestra)),
      htmltools::div(class="interpretacion-bloque interpretacion-decision", htmltools::h5("Uso habitual"), htmltools::p(uso_txt))
    )
  )
}

# Arma el proyecto con los mismos archivos para cualquier análisis adaptado.
allqu_proyecto_reproducible <- function(file, nombre, plantilla, datos, variables,
                                       n_inicial, fuente, raiz, referencia,
                                       funciones, paquetes, seleccionar = identity,
                                       utilidades = "apps/allqu/R/utilidades.R",
                                       leer_fuente = read_allqucha_data) {
  if (is.null(file)) {
    return(list(nombre = nombre, plantilla = plantilla, datos = datos, variables = variables,
                n_inicial = n_inicial, fuente = fuente, raiz = raiz, referencia = referencia,
                funciones = funciones, paquetes = paquetes, seleccionar = seleccionar,
                utilidades = utilidades, leer_fuente = leer_fuente))
  }
  carpeta <- tempfile("allqu_reproduccion_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  dir.create(file.path(carpeta, "datos"))
  dir.create(file.path(carpeta, "funciones"))
  # Solo se parte del archivo original si el lector reconstruye los casos analizados.
  # Los proyectos antiguos y las preparaciones todavía no registradas usan los casos analíticos.
  original <- FALSE
  pasos <- list()
  archivo <- "datos/base_analitica.rds"
  if (!is.null(fuente) && file.exists(fuente$ruta)) {
    pasos <- fuente$pasos
    base <- tryCatch(
      allqu_aplicar_preparacion(leer_fuente(fuente$ruta, fuente$nombre), pasos),
      error = function(e) NULL
    )
    if (!is.null(base) && nrow(base) == n_inicial && all(variables %in% names(base))) {
      seleccion <- seleccionar(base[variables])
      if (isTRUE(all.equal(seleccion, datos, check.attributes = FALSE))) {
        destino <- paste0("datos/base_original.", tolower(tools::file_ext(fuente$nombre)))
        original <- file.copy(fuente$ruta, file.path(carpeta, destino))
        if (original) archivo <- destino
      }
    }
  }
  if (!original) saveRDS(datos, file.path(carpeta, archivo))

  referencia$original <- original
  referencia$archivo <- archivo
  referencia$pasos <- if (original) pasos else list()
  saveRDS(referencia, file.path(carpeta, "referencia.rds"))
  comunes <- c("R/version.R", "R/formato_apa.R", "R/lectura_allqucha.R", "R/preparacion_reproducible.R",
               utilidades)
  stopifnot(all(file.copy(file.path(raiz, c(comunes, funciones)), file.path(carpeta, "funciones"))))
  stopifnot(file.copy(file.path(raiz, "inst/reproduccion", plantilla),
                      file.path(carpeta, "analisis.R")))
  allqu_archivos_proyecto_r(carpeta, nombre, file.path(raiz, "renv.lock"),
                          unique(c(paquetes, "readxl", "vroom", "haven")))
  writeLines(c(
    "REPRODUCIR EL ANÁLISIS · ALLQU AYLLU", "",
    allqu_leeme_version_r(file.path(raiz, "renv.lock")),
    paste0("1. Descomprima el ZIP. Abra ", nombre, ".Rproj en RStudio."),
    "2. La primera vez en esta computadora, abra instalar.R y pulse Source. Espere a que termine.",
    "   Los paquetes quedan dentro de esta carpeta. Si RStudio reinicia la sesión, continúe con el paso 3.",
    "   Es normal que renv diga que faltan paquetes del lockfile: solo se instalan los que usa este proyecto.",
    "3. Abra analisis.R. Pulse Source para ejecutar todo o Run para avanzar paso a paso.",
    "4. Busque «✔ coincide» en la consola.",
    "5. Abra el documento Word y las figuras que correspondan en resultados/.", "",
    if (original) "El archivo fuente se incluye con su contenido intacto."
    else "El proyecto parte de los datos analíticos. El historial de preparación previo queda fuera.",
    "",
    "Si hay diferencias, descomprima nuevamente el ZIP y compruebe las versiones.",
    "Si el problema continúa, anote el paso y los valores que mostró la consola."
  ), file.path(carpeta, "LEEME.txt"))
  anterior <- setwd(carpeta)
  on.exit(setwd(anterior), add = TRUE, after = FALSE)
  estado <- utils::zip(file, list.files(".", recursive = TRUE), flags = "-qX")
  if (estado != 0L || !file.exists(file)) stop("No se pudo generar el proyecto de R.")
}

allqu_proyecto_correlacion <- function(file, r, ecuacion, fuente, raiz, incluir_graficos = FALSE) {
  campos <- c("modo", "nivel_estructurado", "constructos", "variables",
              "variables_totales", "variables_dimensiones", "metadata_estructurada",
              "etiquetas", "metodo", "parte_todo")
  referencia <- list(configuracion = r[campos], ecuacion = isTRUE(ecuacion),
                     estadisticos = c(n = r$n, coeficiente = r$matriz[1, 2], p = r$pmat[1, 2]),
                     coeficientes = r$matriz, valores_p = r$pmat, normas = r$normas,
                     incluir_graficos = isTRUE(incluir_graficos))
  allqu_proyecto_reproducible(
    file, "Correlacion", "correlacion.R", r$datos, r$variables, r$n_inicial, fuente, raiz,
    referencia, c("R/referencias_metodologicas.R", "R/salidas_correlacion.R", "apps/allqu/R/supuestos.R"),
    c("ggplot2", "psych", "officer", "flextable", "ragg", "fontLiberation", "systemfonts"),
    seleccionar = function(seleccion) {
      seleccion[] <- lapply(seleccion, convertir_numerica)
      seleccion[stats::complete.cases(seleccion), , drop = FALSE]
    }
  )
}

allqu_conectar_registro_r <- function(session) {
  replicas <- shiny::reactiveVal(list())
  fuentes_replica <- tempfile("allqu_fuentes_sesion_")
  dir.create(fuentes_replica)
  session$onSessionEnded(function() unlink(fuentes_replica, recursive = TRUE))
  session$userData$allqu_registrar_replica <- function(receta) {
    if (is.null(receta)) return(invisible())
    fuente <- receta$fuente
    if (!is.null(fuente) && file.exists(fuente$ruta)) {
      destino <- file.path(fuentes_replica, tools::md5sum(fuente$ruta)[[1]])
      if (file.exists(destino) || file.copy(fuente$ruta, destino)) receta$fuente$ruta <- destino
    }
    replicas(c(shiny::isolate(replicas()), list(receta)))
    invisible()
  }
  replicas
}

# La receta conserva las entradas y los resultados esperados del análisis ejecutado.
allqu_anotar_receta_r <- function(session, receta) {
  raiz <- tryCatch(session$rootScope(), error = function(e) session)
  registrar <- raiz$userData$allqu_registrar_replica
  if (is.function(registrar)) registrar(receta)
  invisible()
}

allqu_proyecto_sesion_r <- function(file, recetas, raiz) {
  stopifnot(length(recetas) > 0L)
  carpeta <- tempfile("allqu_sesion_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  dir.create(file.path(carpeta, "analisis"))
  dir.create(file.path(carpeta, "fuentes"))
  rutas <- character(length(recetas))
  for (i in seq_along(recetas)) {
    receta <- recetas[[i]]
    rutas[i] <- file.path("analisis", sprintf("%02d_%s", i, receta$nombre))
    destino <- file.path(carpeta, rutas[i])
    dir.create(destino)
    parcial <- tempfile(tmpdir = carpeta, fileext = ".zip")
    do.call(allqu_proyecto_reproducible, c(list(file = parcial), receta))
    utils::unzip(parcial, exdir = destino)
    unlink(parcial)
    unlink(file.path(destino, c(paste0(receta$nombre, ".Rproj"), "instalar.R", "renv.lock", "LEEME.txt")))

    ruta_ref <- file.path(destino, "referencia.rds")
    ref <- readRDS(ruta_ref)
    base <- file.path(destino, ref$archivo)
    identificador <- tools::md5sum(base)[[1]]
    nombre <- paste0(identificador, ".", tools::file_ext(base))
    archivo <- file.path(carpeta, "fuentes", nombre)
    if (file.exists(archivo)) {
      unlink(base)
    } else if (!file.rename(base, archivo)) {
      stop("No se pudo conservar el archivo fuente del análisis ", i, ".")
    }
    ref$archivo <- file.path("..", "..", "fuentes", nombre)
    # La misma combinación de archivo e historial se prepara una sola vez.
    clave <- tempfile(tmpdir = carpeta)
    saveRDS(list(id = nombre, original = ref$original, pasos = ref$pasos), clave)
    ref$clave_datos <- tools::md5sum(clave)[[1]]
    unlink(clave)
    saveRDS(ref, ruta_ref)
  }
  writeLines(rutas, file.path(carpeta, "orden.txt"))
  paquetes <- unique(c(unlist(lapply(recetas, `[[`, "paquetes")), "readxl", "vroom", "haven"))
  allqu_archivos_proyecto_r(carpeta, "Sesion_Allqu", file.path(raiz, "renv.lock"), paquetes)
  stopifnot(file.copy(file.path(raiz, "inst/reproduccion/sesion.R"), file.path(carpeta, "analisis.R")))
  writeLines(c(
    "REPRODUCIR TODA LA SESIÓN · ALLQU AYLLU", "",
    allqu_leeme_version_r(file.path(raiz, "renv.lock")),
    "1. Descomprima el ZIP. Abra Sesion_Allqu.Rproj en RStudio.",
    "2. La primera vez en esta computadora, abra instalar.R y pulse Source. Espere a que finalice.",
    "   Los paquetes quedan dentro de esta carpeta. Si RStudio reinicia la sesión, continúe con el paso 3.",
    "   Es normal que renv diga que faltan paquetes del lockfile: solo se instalan los que usa este proyecto.",
    "3. Abra analisis.R y pulse Source para ejecutar los análisis en el orden registrado.",
    "4. Compruebe que aparezca «✔ coincide» en cada análisis.",
    "5. Abra resultados/ y busque el número del análisis que figura en el panel Proyecto.",
    "",
    "Si falla un análisis, la sesión conserva los resultados anteriores e indica cuál revisar.",
    "Puede abrir el guion particular en analisis/ para inspeccionar sus decisiones.",
    "Cuando los análisis comparten la fuente y la preparación, se reutiliza la base preparada.",
    "Si difieren las decisiones o la fuente, el guion prepara la versión que usó cada análisis.",
    if (any(vapply(recetas, function(x) identical(x$nombre, "Tariq"), logical(1)))) c(
      "Si un archivo Tariq está cifrado, defina ALLQU_CLAVE_PROYECTO en su entorno local.",
      "Para generar un proyecto Tariq cifrado, indique ALLQU_CLAVE_NUEVA en su entorno local."
    )
  ), file.path(carpeta, "LEEME.txt"))
  anterior <- setwd(carpeta)
  on.exit(setwd(anterior), add = TRUE, after = FALSE)
  estado <- utils::zip(file, list.files(".", recursive = TRUE), flags = "-qX")
  if (estado != 0L || !file.exists(file)) stop("No se pudo generar el ZIP de la sesión.")
}
