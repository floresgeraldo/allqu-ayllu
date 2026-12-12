# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Conversión de bases y proyectos Allqu.
source("R/lectores.R", local = TRUE)
source("R/proyecto_allqu.R", local = TRUE)
source("R/metadatos_tariq.R", local = TRUE)
source("../../R/tariq_reproducible.R", local = TRUE)

aceptados <- c(
  ".csv", ".tsv", ".txt", ".dat", ".psv", ".gz",
  ".xlsx", ".xls", ".ods",
  ".sav", ".zsav", ".por", ".dta", ".sas7bdat", ".xpt",
  ".rds", ".rda", ".RData", ".json", ".dbf",
  ".sqlite", ".sqlite3", ".db",
  ".parquet", ".feather", ".arrow", ".fst",
  ".arff", ".mtp", ".syd", ".systat", ".octave", ".rec",
  ".omv", ".jasp", ".mat", ".zip"
)

tariq_ui <- function(id) {
  ns <- NS(id)
  bslib::navset_pill(
    id = ns("paso"),
    selected = "importar",
    nav_panel(
      "1. Importar",
      value = "importar",
      div(class = "conv-shell",
        div(class = "conv-hero",
          div(
            h1("Convierta su base a un proyecto Allqu"),
            p("Abra archivos de Excel, SPSS, Stata, SAS, R, jamovi, ODS, CSV, JSON, bases SQLite y formatos columnares. El resultado será un archivo .allqu compatible con Allqu Ayllu.")
          ),
          div(class = "conv-badge", "Archivo externo → Proyecto .allqu")
        ),
        tags$details(class = "tariq-audience-card suite-plegable",
          tags$summary("¿Para quién está pensado?"),
          p("Allqu Tariq forma parte de la familia Allqu y está orientado principalmente a docentes, investigadores y profesionales de la educación y la psicología. Su diseño pone especial énfasis en las necesidades de investigación educativa, sin limitar su uso a este campo."),
          p("Su propósito es facilitar la migración de datos provenientes de distintos programas y formatos hacia proyectos compatibles con Allqu Ayllu.")
        ),
        tags$details(class = "conv-security conv-privacy-notice suite-plegable",
          tags$summary(strong("Privacidad: "), "use solo archivos anonimizados (sin nombres, DNI, correos ni direcciones)."),
          p("Utilice únicamente archivos previamente anonimizados. No cargue nombres, documentos de identidad, correos electrónicos, direcciones ni otros datos que permitan identificar directamente a las personas participantes."),
          p("Allqu Tariq transforma el archivo para facilitar su uso en la familia Allqu Ayllu. Revise siempre el proyecto generado antes de utilizarlo para análisis. La caracterización de variables, instrumentos y otros aspectos metodológicos podrá revisarse y corregirse posteriormente en Allqucha.")
        ),
        card(
          class = "conv-card",
          card_header("Seleccione el archivo de origen"),
          fileInput(
            ns("archivo"), NULL,
            buttonLabel = "Elegir archivo",
            placeholder = "Arrastre o seleccione un archivo"
          ),
          uiOutput(ns("archivo_detectado")),
          conditionalPanel(
            ns = ns,
            condition = "input.archivo && /\\.(rds|rda|rdata)$/i.test(input.archivo.name)",
            div(class = "conv-security",
              checkboxInput(ns("permitir_r"), "Confío en el origen de este archivo RDS/RData", FALSE),
              p("Los archivos serializados de R deben abrirse solo si conoce y confía en su procedencia.")
            )
          ),
          actionButton(ns("procesar"), "Detectar y convertir", class = "btn btn-primary btn-lg"),
          uiOutput(ns("estado_importacion"))
        ),
        div(class = "conv-note",
          strong("Conversión conservadora."),
          span("Allqu Tariq conserva datos y metadatos recuperables, pero no inventa constructos, dimensiones ni ítems. Las inferencias se presentan como sugerencias para revisión.")
        )
      )
    ),

    nav_panel(
      "2. Revisar",
      value = "revisar",
      div(class = "conv-shell",
        uiOutput(ns("resumen_conversion")),
        card(
          class = "conv-card",
          card_header("Tabla o hoja a convertir"),
          uiOutput(ns("selector_tabla")),
          uiOutput(ns("advertencias")),
          h4("Vista previa"),
          DTOutput(ns("preview"))
        ),
        card(
          class = "conv-card",
          card_header("Metadatos recuperados, inferidos y declarados"),
          p(class = "text-muted", "Allqu Tariq conserva lo recuperable del archivo, distingue las inferencias y puede aplicar un diccionario explícito. Un diccionario nunca modifica los datos: solo completa la caracterización de las variables."),
          uiOutput(ns("estado_diccionario")),
          fluidRow(
            column(8, fileInput(
              ns("diccionario_metadata"), "Diccionario de metadatos opcional",
              accept = c(".xlsx", ".xls", ".csv", ".tsv", ".txt"),
              buttonLabel = "Elegir diccionario",
              placeholder = "XLSX, XLS, CSV, TSV o TXT"
            )),
            column(4, div(class = "tariq-download-box", downloadButton(ns("descargar_plantilla_metadata"), "Descargar plantilla de metadatos", class = "btn btn-outline-primary w-100")))
          ),
          DTOutput(ns("metadata_preview"))
        ),
        card(
          class = "conv-card",
          card_header("Diagnóstico antes de convertir"),
          p(class = "text-muted", "Se señalan variables constantes, alta ausencia, identificadores probables, baja cardinalidad numérica y posibles ítems. Son alertas para revisión, no decisiones automáticas."),
          uiOutput(ns("resumen_diagnostico")),
          downloadButton(ns("tariq_word"), "Diagnóstico Word"),
        downloadButton(ns("tariq_png"), "Diagnóstico PNG"),
        DTOutput(ns("diagnostico_preview"))
        )
      )
    ),

    nav_panel(
      "3. Crear proyecto",
      value = "crear",
      div(class = "conv-shell",
        card(
          class = "conv-card conv-create",
          card_header("Crear proyecto Allqu"),
          textInput(ns("nombre_proyecto"), "Nombre del proyecto", value = "Proyecto convertido"),
          checkboxInput(ns("usar_clave"), "Proteger el proyecto con contraseña", FALSE),
          conditionalPanel(
            ns = ns,
            condition = "input.usar_clave",
            passwordInput(ns("clave"), "Contraseña", placeholder = "Mínimo 10 caracteres"),
            passwordInput(ns("clave2"), "Repita la contraseña")
          ),
          div(class = "conv-security conv-final-notice",
            strong("Antes de crear el proyecto"),
            p("Confirme que los datos están anonimizados y revise las variables detectadas automáticamente. Podrá completar o corregir su caracterización posteriormente en Allqucha, dentro de Allqu Ayllu.")
          ),
          checkboxInput(ns("confirmar"), "He revisado la conversión y confirmo que los datos están anonimizados", FALSE),
          uiOutput(ns("boton_descargar_allqu_ui")),
          uiOutput(ns("estado_descarga"))
        ),
        div(class = "conv-note",
          strong("Después de descargar:"),
          span("abra el archivo .allqu desde Proyecto en Allqu Ayllu. La base llegará ya normalizada y Allqucha podrá completar o corregir su caracterización metodológica.")
        )
      )
    ),

    nav_panel(
      "4. Exportar",
      value = "exportar",
      div(class = "conv-shell",
        div(class = "conv-hero",
          div(
            h1("Exporte la base de un proyecto Allqu"),
            p("Use el proyecto creado en esta sesión o seleccione un archivo .allqu y convierta su base activa a un formato externo. El proyecto original no se modifica.")
          ),
          div(class = "conv-badge", "Proyecto .allqu → Archivo externo")
        ),
        card(
          class = "conv-card",
          card_header("Proyecto de origen"),
          fileInput(ns("allqu_exportar"), NULL, accept = ".allqu",
                    buttonLabel = "Elegir proyecto .allqu",
                    placeholder = "Seleccione un proyecto Allqu"),
          uiOutput(ns("clave_exportacion_ui")),
          actionButton(ns("abrir_allqu_exportar"), "Abrir proyecto protegido", class = "btn btn-primary"),
          uiOutput(ns("estado_proyecto_exportar"))
        ),
        card(
          class = "conv-card",
          card_header("Formato de salida"),
          selectInput(ns("formato_exportacion"), "Seleccione el formato", choices = c(
            "Excel (.xlsx)" = "xlsx",
            "SPSS (.sav)" = "sav",
            "Stata (.dta)" = "dta",
            "CSV (.csv)" = "csv",
            "R (.rds)" = "rds",
            "SAS Transport (.xpt)" = "xpt"
          )),
          uiOutput(ns("info_formato_exportacion")),
          uiOutput(ns("estado_exportacion_previa")),
          uiOutput(ns("boton_exportacion_ui"))
        ),
        div(class = "conv-note",
          strong("El proyecto .allqu se conserva intacto."),
          span("La exportación contiene la base activa. Los análisis, estados internos y otros elementos propios de Allqu Ayllu permanecen únicamente en el proyecto original.")
        )
      )
    ),

    nav_panel(
      "Formatos",
      value = "formatos",
      div(class = "conv-shell",
        h2("Formatos admitidos"),
        p("El convertidor usa lectores específicos cuando existen y un adaptador genérico con rio para otros formatos compatibles con R."),
        DTOutput(ns("formatos_tabla")),
        card(
          class = "conv-card",
          card_header("Límites intencionales"),
          tags$ul(
            tags$li("PDF, Word, PowerPoint, imágenes y archivos de resultados como SPSS .spv no se tratan como bases de datos."),
            tags$li("Los archivos con varias hojas/tablas se abren y permiten seleccionar cuál convertir."),
            tags$li("Los ZIP se inspeccionan con límites de seguridad y solo se extraen formatos reconocidos."),
            tags$li("Los RDS/RData requieren confirmación explícita de confianza."),
            tags$li("La conversión no atribuye automáticamente constructos, dimensiones ni inversión de ítems." )
          )
        )
      )
    )
  )
}

tariq_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    importado <- reactiveVal(NULL)
    fuente_importada <- reactiveVal(NULL)
    fuente_proyecto_exportar <- reactiveVal(NULL)
    error_importacion <- reactiveVal(NULL)
    diccionario_sesion <- reactiveVal(NULL)
    error_diccionario <- reactiveVal(NULL)

    output$archivo_detectado <- renderUI({
      req(input$archivo)
      ext <- extension_allqu(input$archivo$name)
      div(class = "conv-detected",
        strong(input$archivo$name),
        span(paste0(" · ", round(input$archivo$size / 1024^2, 2), " MB · ", ifelse(nzchar(ext), ext, "formato por detectar")))
      )
    })

    observeEvent(input$procesar, {
      req(input$archivo)
      error_importacion(NULL)
      withProgress(message = "Leyendo archivo…", value = 0.2, {
        res <- tryCatch(
          leer_archivo_universal(
            input$archivo$datapath,
            input$archivo$name,
            permitir_r = isTRUE(input$permitir_r),
            permitir_zip = TRUE
          ),
          error = function(e) e
        )
        incProgress(0.6, detail = "Normalizando tablas y metadatos")
        if (inherits(res, "error")) {
          importado(NULL)
          error_importacion(conditionMessage(res))
          return()
        }
        importado(res)
        fuente_importada(list(nombre = input$archivo$name, ruta = input$archivo$datapath,
                              permitir_r = isTRUE(input$permitir_r), pasos = list()))
        error_diccionario(NULL)
        dic_auto <- tryCatch(seleccionar_diccionario_tariq(res$tablas), error = function(e) NULL)
        diccionario_sesion(dic_auto)
        if (length(res$tablas)) {
          disponibles <- names(res$tablas)
          if (!is.null(dic_auto) && length(disponibles) > 1L) disponibles <- setdiff(disponibles, dic_auto$nombre)
          if (!length(disponibles)) disponibles <- names(res$tablas)
          # v1.2.0: si existe una hoja llamada «datos», se elige por defecto.
          pref <- disponibles[clave_tariq(disponibles) %in% c("datos", "data", "base")]
          if (length(pref)) disponibles <- c(pref[1], setdiff(disponibles, pref[1]))
          updateSelectInput(session, "tabla", choices = disponibles, selected = disponibles[[1]])
        }
        base <- tools::file_path_sans_ext(basename(input$archivo$name))
        updateTextInput(session, "nombre_proyecto", value = paste0("Proyecto ", base))
        updateTabsetPanel(session, "paso", selected = "revisar")
        incProgress(0.2)
      })
    })

    output$estado_importacion <- renderUI({
      if (!is.null(error_importacion())) {
        return(div(class = "alert alert-danger mt-3", strong("No se pudo importar: "), error_importacion()))
      }
      r <- importado()
      if (is.null(r)) return(NULL)
      div(class = "alert alert-success mt-3",
        strong("Archivo leído correctamente. "),
        paste0(length(r$tablas), if (length(r$tablas) == 1L) " tabla disponible." else " tablas/hojas disponibles.")
      )
    })

    tablas_datos_disponibles <- reactive({
      r <- importado(); req(r)
      disponibles <- names(r$tablas)
      dic <- diccionario_sesion()
      if (!is.null(dic) && length(disponibles) > 1L && dic$nombre %in% disponibles) disponibles <- setdiff(disponibles, dic$nombre)
      if (!length(disponibles)) disponibles <- names(r$tablas)
      pref <- disponibles[clave_tariq(disponibles) %in% c("datos", "data", "base")]
      if (length(pref)) disponibles <- c(pref[1], setdiff(disponibles, pref[1]))
      disponibles
    })

    output$selector_tabla <- renderUI({
      r <- importado()
      if (is.null(r)) return(div(class = "alert alert-info", "Primero importe un archivo."))
      disponibles <- tablas_datos_disponibles()
      sel <- input$tabla %||% disponibles[[1]]
      if (!sel %in% disponibles) sel <- disponibles[[1]]
      selectInput(session$ns("tabla"), "Seleccione la tabla/hoja", choices = disponibles, selected = sel)
    })

    nombre_tabla_actual <- reactive({
      r <- importado(); req(r)
      disponibles <- tablas_datos_disponibles()
      nm <- input$tabla %||% disponibles[[1]]
      if (!nm %in% disponibles) nm <- disponibles[[1]]
      req(nm %in% names(r$tablas))
      nm
    })

    datos_actuales <- reactive(importado()$tablas[[nombre_tabla_actual()]])

    met_actual <- reactive({
      d <- datos_actuales()
      met <- capturar_metadata_allqu(d, origen = input$archivo$name %||% "Importación")
      dic <- diccionario_sesion()
      if (!is.null(dic)) {
        met <- tryCatch(
          aplicar_diccionario_tariq(met, dic$datos, d),
          error = function(e) {
            error_diccionario(conditionMessage(e))
            met
          }
        )
      }
      met
    })

    observeEvent(input$diccionario_metadata, {
      req(input$diccionario_metadata)
      error_diccionario(NULL)
      z <- tryCatch(
        leer_diccionario_externo_tariq(input$diccionario_metadata$datapath, input$diccionario_metadata$name),
        error = function(e) e
      )
      if (inherits(z, "error")) {
        error_diccionario(conditionMessage(z))
        return()
      }
      # Validación temprana. La aplicación efectiva se hará sobre la tabla seleccionada.
      tryCatch(normalizar_diccionario_tariq(z$datos), error = function(e) {
        error_diccionario(conditionMessage(e)); NULL
      }) -> val
      if (!is.null(val)) diccionario_sesion(z)
    }, ignoreInit = TRUE)

    output$estado_diccionario <- renderUI({
      if (!is.null(error_diccionario()))
        return(div(class = "alert alert-danger", strong("Diccionario no aplicado: "), error_diccionario()))
      dic <- diccionario_sesion()
      if (is.null(dic)) return(div(class = "alert alert-info", "No hay un diccionario aplicado. Puede descargar una plantilla, completarla y volver a cargarla."))
      met <- met_actual()
      res <- met$resumen_diccionario %||% list(coincidentes = 0L, no_encontradas = character())
      # v1.2.0: avisar con nombres concretos de lo que no se pudo usar.
      cto <- met$contrato
      malos <- if (!is.null(cto)) ayllu_valores_no_reconocidos(cto$Variable, cto$Representa, cto$Tipo) else list()
      fmt <- function(v) paste(utils::head(paste0(names(v), " («", v, "»)"), 8), collapse = ", ")
      noenc <- res$no_encontradas %||% character()
      avisos <- c(
        if (length(noenc)) paste0("Variables del diccionario que no existen en la base (revise que el nombre sea idéntico): ",
                                  paste(utils::head(noenc, 8), collapse = ", "), "."),
        if (length(malos$representa)) paste0("Valores de «Representa» que no se reconocen: ", fmt(malos$representa),
                                             ". Use: ", paste(AYLLU_REPRESENTA_VALIDOS, collapse = ", "), "."),
        if (length(malos$tipo)) paste0("Valores de «Tipo» que no se reconocen: ", fmt(malos$tipo),
                                       ". Use: ", paste(AYLLU_TIPO_VALIDOS, collapse = ", "), ".")
      )
      div(class = if (length(avisos)) "alert alert-warning" else "alert alert-success",
          strong(paste0("Diccionario aplicado: ", dic$nombre, ". ")),
          paste0(res$coincidentes %||% 0L, " variables coincidentes."),
          if (length(avisos)) tags$ul(style = "margin:6px 0 0", lapply(avisos, tags$li)))
    })

    output$resumen_conversion <- renderUI({
      r <- importado()
      if (is.null(r)) return(div(class = "alert alert-info", "Importe un archivo para ver el resumen."))
      d <- datos_actuales(); m <- met_actual()
      div(
        class = "conv-summary",
        div(class = "conv-stat", strong(nrow(d)), span("casos")),
        div(class = "conv-stat", strong(ncol(d)), span("variables")),
        div(class = "conv-stat", strong(sum(m$extendida$Posible_item)), span("posibles ítems")),
        div(class = "conv-stat", strong(sum(nzchar(m$extendida$Etiquetas_valores))), span("variables con value labels")),
        div(class = "conv-stat", strong(r$familia), span("formato detectado"))
      )
    })

    output$advertencias <- renderUI({
      r <- importado(); req(r)
      adv <- r$advertencias
      if (!length(adv)) return(div(class = "alert alert-success", "No se generaron advertencias de lectura."))
      div(class = "alert alert-warning",
        strong("Revise antes de convertir:"),
        tags$ul(lapply(adv, tags$li))
      )
    })

    output$preview <- renderDT({
      d <- datos_preview_allqu(datos_actuales())
      datatable(utils::head(d, 100), options = list(scrollX = TRUE, pageLength = 10), rownames = FALSE)
    })

    output$metadata_preview <- renderDT({
      m <- met_actual()
      cto <- m$contrato[, c("Variable", "Representa", "Tipo", "Constructo", "Dimension", "Inverso", "Minimo", "Maximo", "Etiqueta"), drop = FALSE]
      names(cto)[names(cto) == "Dimension"] <- "Dimensión"
      names(cto)[names(cto) == "Minimo"] <- "Mínimo"
      names(cto)[names(cto) == "Maximo"] <- "Máximo"
      z <- merge(cto, m$extendida, by = "Variable", all.x = TRUE, sort = FALSE)
      datatable(z, options = list(scrollX = TRUE, pageLength = 12), rownames = FALSE)
    })

    diagnostico_actual <- reactive({
      diagnostico_variables_tariq(datos_actuales(), met_actual())
    })

    output$resumen_diagnostico <- renderUI({
      z <- diagnostico_actual()
      alertas <- sum(nzchar(z$Observacion))
      constantes <- sum(grepl("Variable constante", z$Observacion, fixed = TRUE))
      ids <- sum(grepl("identificador", z$Observacion, ignore.case = TRUE))
      if (!alertas) return(div(class = "alert alert-success", "No se detectaron alertas automáticas en las variables."))
      div(class = "alert alert-warning",
          strong(paste0(alertas, " variables requieren revisión. ")),
          paste0(constantes, " constantes; ", ids, " con posible función identificadora. Las demás alertas se detallan en la tabla."))
    })

    output$diagnostico_preview <- renderDT({
      datatable(diagnostico_actual(), options = list(scrollX = TRUE, pageLength = 12), rownames = FALSE)
    })

    output$descargar_plantilla_metadata <- downloadHandler(
      filename = function() paste0(safe_project_filename(tools::file_path_sans_ext(input$archivo$name %||% "Base")), "_metadatos.xlsx"),
      content = function(file) {
        req(importado())
        requerir_paquete("rio", "plantilla de metadatos")
        rio::export(plantilla_metadatos_tariq(met_actual()), file, format = "xlsx")
      }
    )

    proyecto_actual <- reactive({
      req(importado(), input$archivo)
      construir_proyecto_allqu(
        datos = datos_actuales(),
        nombre_archivo = input$archivo$name,
        nombre_proyecto = trimws(input$nombre_proyecto %||% "Proyecto convertido"),
        formato_origen = importado()$familia,
        advertencias = importado()$advertencias,
        metadatos_preparados = met_actual()
      )
    })

    output$estado_descarga <- renderUI({
      if (is.null(importado())) return(div(class = "alert alert-info mt-3", "Importe y revise primero una base."))
      if (!isTRUE(input$confirmar)) return(div(class = "alert alert-warning mt-3", "Marque la confirmación de revisión antes de descargar."))
      if (isTRUE(input$usar_clave) && nchar(input$clave %||% "") < 10L) return(div(class = "alert alert-warning mt-3", "La contraseña debe tener al menos 10 caracteres."))
      div(class = "alert alert-success mt-3", "El proyecto está listo para generarse.")
    })

    output$boton_descargar_allqu_ui <- renderUI({
      if (is.null(importado()) || !isTRUE(input$confirmar)) return(NULL)
      if (isTRUE(input$usar_clave)) {
        clave <- input$clave %||% ""
        clave2 <- input$clave2 %||% ""
        if (nchar(clave, type = "chars") < 10L || !identical(clave, clave2)) return(NULL)
      }
      tagList(downloadButton(session$ns("descargar_allqu"), "Descargar proyecto .allqu", class = "btn btn-primary btn-lg"),
              downloadButton(session$ns("reproducir_conversion"), "Reproducir conversión en R"))
    })

    output$descargar_allqu <- downloadHandler(
      filename = function() paste0(safe_project_filename(input$nombre_proyecto), ".allqu"),
      content = function(file) {
        req(importado(), isTRUE(input$confirmar))
        p <- proyecto_actual()
        if (isTRUE(input$usar_clave)) {
          clave <- input$clave %||% ""
          req(nchar(clave, type = "chars") >= 10L, identical(clave, input$clave2 %||% ""))
          allqu_encrypt_project(p, clave, file)
        } else {
          saveRDS(p, file, compress = "xz")
        }
      }
    )
    outputOptions(output, "descargar_allqu", suspendWhenHidden = FALSE)

    proyecto_exportar <- reactiveVal(NULL)
    error_exportar <- reactiveVal(NULL)

    output$clave_exportacion_ui <- renderUI({
      req(input$allqu_exportar)
      enc <- tryCatch(allqu_is_encrypted(input$allqu_exportar$datapath), error = function(e) FALSE)
      if (isTRUE(enc)) passwordInput(session$ns("clave_exportar"), "Contraseña del proyecto") else NULL
    })

    abrir_proyecto_exportacion <- function() {
      req(input$allqu_exportar)
      error_exportar(NULL)
      p <- tryCatch(
        leer_proyecto_allqu(input$allqu_exportar$datapath, input$clave_exportar %||% ""),
        error = function(e) e
      )
      if (inherits(p, "error")) {
        proyecto_exportar(NULL)
        error_exportar(conditionMessage(p))
      } else {
        proyecto_exportar(p)
      fuente_proyecto_exportar(list(nombre = input$allqu_exportar$name, ruta = input$allqu_exportar$datapath, pasos = list()))
        error_exportar(NULL)
      }
    }

    # Los proyectos .allqu sin contraseña se abren automáticamente al seleccionarlos.
    # Si están cifrados, se espera a que el usuario ingrese la contraseña y pulse Abrir.
    observeEvent(input$allqu_exportar, {
      req(input$allqu_exportar)
      proyecto_exportar(NULL)
      fuente_proyecto_exportar(NULL)
      error_exportar(NULL)
      enc <- tryCatch(allqu_is_encrypted(input$allqu_exportar$datapath), error = function(e) FALSE)
      if (!isTRUE(enc)) abrir_proyecto_exportacion()
    }, ignoreInit = TRUE)

    observeEvent(input$abrir_allqu_exportar, {
      abrir_proyecto_exportacion()
    })

    output$estado_proyecto_exportar <- renderUI({
      if (!is.null(error_exportar()))
        return(div(class = "alert alert-danger mt-3", strong("No se pudo abrir: "), error_exportar()))
      p <- proyecto_disponible_exportacion()
      if (is.null(p)) return(NULL)
      d <- tryCatch(datos_exportables_allqu(p), error = function(e) NULL)
      if (is.null(d)) return(div(class = "alert alert-warning mt-3", "El proyecto no contiene una base exportable."))
      div(class = "alert alert-success mt-3",
          strong(p$nombre_proyecto %||% "Proyecto Allqu"),
          paste0(" · ", nrow(d), " casos · ", ncol(d), " variables"))
    })

    output$info_formato_exportacion <- renderUI({
      f <- input$formato_exportacion %||% "xlsx"
      txt <- switch(f,
        xlsx = "Excel conserva la tabla de datos y es adecuado para intercambio y revisión. Los estados internos de Allqu no se incluyen.",
        sav = "SPSS conserva la tabla y, cuando son compatibles, etiquetas asociadas a las variables. Los estados internos de Allqu no se incluyen.",
        dta = "Stata conserva la tabla y metadatos compatibles con el formato. Los estados internos de Allqu no se incluyen.",
        csv = "CSV exporta únicamente la tabla de datos. No conserva etiquetas, tipos enriquecidos ni metadatos del proyecto.",
        rds = "RDS conserva clases y atributos de R presentes en la base activa, pero no incluye el proyecto Allqu completo.",
        xpt = "SAS Transport (XPT) permite intercambiar la tabla con SAS. Los estados internos de Allqu no se incluyen."
      )
      div(class = "alert alert-info", txt)
    })

    proyecto_disponible_exportacion <- reactive({
      p <- proyecto_exportar()
      if (!is.null(p)) return(p)
      # Si el usuario acaba de convertir una base en esta sesión, no necesita descargarla y volverla a subir.
      if (!is.null(importado()) && isTRUE(input$confirmar)) {
        return(tryCatch(proyecto_actual(), error = function(e) NULL))
      }
      NULL
    })

    comprobacion_exportacion <- reactive({
      p <- proyecto_disponible_exportacion()
      if (is.null(p)) return(list(ok = FALSE, mensaje = "Seleccione un proyecto .allqu o complete la creación del proyecto en esta sesión."))
      f <- input$formato_exportacion %||% "xlsx"
      d <- tryCatch(datos_exportables_allqu(p), error = function(e) e)
      if (inherits(d, "error")) return(list(ok = FALSE, mensaje = conditionMessage(d)))
      validar_exportacion_allqu(d, f)
    })

    output$estado_exportacion_previa <- renderUI({
      z <- comprobacion_exportacion()
      if (isTRUE(z$ok)) {
        div(class = "alert alert-success mt-3",
            strong("Listo para exportar. "),
            paste0("Se comprobó la creación de un archivo .", input$formato_exportacion %||% "xlsx", " válido."))
      } else {
        div(class = "alert alert-warning mt-3",
            strong("Exportación todavía no disponible. "), z$mensaje %||% "Revise el proyecto y el formato seleccionado.")
      }
    })

    output$boton_exportacion_ui <- renderUI({
      z <- comprobacion_exportacion()
      if (!isTRUE(z$ok)) return(NULL)
      tagList(downloadButton(session$ns("descargar_exportacion"), "Exportar base", class = "btn btn-primary btn-lg w-100"),
              downloadButton(session$ns("reproducir_exportacion"), "Reproducir exportación en R"),
              downloadButton(session$ns("tariq_exportacion_word"), "Diagnóstico Word"),
              downloadButton(session$ns("tariq_exportacion_png"), "Diagnóstico PNG"))
    })

    output$descargar_exportacion <- downloadHandler(
      filename = function() {
        p <- proyecto_disponible_exportacion(); req(p)
        f <- input$formato_exportacion %||% "xlsx"
        paste0(safe_project_filename(p$nombre_proyecto %||% "Base_Allqu"), "_base.", f)
      },
      content = function(file) {
        p <- proyecto_disponible_exportacion(); req(p)
        f <- input$formato_exportacion %||% "xlsx"
        d <- datos_exportables_allqu(p)
        z <- validar_exportacion_allqu(d, f)
        if (!isTRUE(z$ok)) stop(z$mensaje, call. = FALSE)
        exportar_datos_allqu(d, file, f)
        if (!file.exists(file) || is.na(file.info(file)$size) || file.info(file)$size <= 0)
          stop("La exportación no produjo un archivo válido.", call. = FALSE)
        allqu_anotar_receta_r(session, receta_exportacion(NULL))
      }
    )
    outputOptions(output, "descargar_exportacion", suspendWhenHidden = FALSE)

    receta_conversion <- function(file, formato = NULL) {
      fuente <- fuente_importada(); req(fuente)
      datos <- datos_actuales()
      cfg <- list(tipo = "conversion", nombre = fuente$nombre, tabla = nombre_tabla_actual(),
                  permitir_r = fuente$permitir_r, diccionario = diccionario_sesion()$datos,
                  proyecto = trimws(input$nombre_proyecto %||% "Proyecto convertido"), formato = formato,
                  protegido = isTRUE(input$usar_clave))
      resultado <- tariq_resultado_reproducible(datos, met_actual(), cfg)
      tariq_proyecto_r(file, cfg, resultado, fuente, raiz_proyecto_r,
                      leer = function(path, nombre) leer_archivo_universal(
                        path, nombre, permitir_r = cfg$permitir_r, permitir_zip = TRUE
                      )$tablas[[cfg$tabla]])
    }

    receta_exportacion <- function(file) {
      formato <- input$formato_exportacion %||% "xlsx"
      p <- proyecto_disponible_exportacion(); req(p, isTRUE(comprobacion_exportacion()$ok))
      if (is.null(proyecto_exportar())) return(receta_conversion(file, formato))
      fuente <- fuente_proyecto_exportar(); req(fuente)
      cfg <- list(tipo = "exportacion", nombre = fuente$nombre, formato = formato)
      datos <- datos_exportables_allqu(p)
      resultado <- tariq_resultado_reproducible(datos, capturar_metadata_allqu(datos, cfg$nombre), cfg)
      # La contraseña se usa solo para verificar la fuente. No entra en el proyecto descargado.
      tariq_proyecto_r(file, cfg, resultado, fuente, raiz_proyecto_r,
                      leer = function(path, nombre) datos)
    }

    observeEvent(input$confirmar, {
      if (isTRUE(input$confirmar) && !is.null(importado())) {
        allqu_anotar_receta_r(session, receta_conversion(NULL))
      }
    }, ignoreInit = TRUE)

    output$reproducir_conversion <- downloadHandler(
      filename = function() "Tariq_Conversion_para_R.zip",
      content = function(file) { req(input$confirmar); receta_conversion(file) }
    )
    output$reproducir_exportacion <- downloadHandler(
      filename = function() "Tariq_Exportacion_para_R.zip", content = receta_exportacion
    )
    diagnostico_exportacion <- reactive({
      p <- proyecto_disponible_exportacion(); req(p, isTRUE(comprobacion_exportacion()$ok))
      if (is.null(proyecto_exportar())) return(diagnostico_actual())
      datos <- datos_exportables_allqu(p)
      nombre <- fuente_proyecto_exportar()$nombre
      diagnostico_variables_tariq(datos, capturar_metadata_allqu(datos, nombre))
    })
    output$tariq_exportacion_word <- downloadHandler(
      filename = function() "Tariq_Exportacion_Diagnostico.docx",
      content = function(file) tariq_word_reproducible(file, diagnostico_exportacion())
    )
    output$tariq_exportacion_png <- downloadHandler(
      filename = function() "Tariq_Exportacion_Diagnostico.png",
      content = function(file) tariq_png_reproducible(file, diagnostico_exportacion())
    )
    output$tariq_word <- downloadHandler(
      filename = function() "Tariq_Diagnostico.docx",
      content = function(file) tariq_word_reproducible(file, diagnostico_actual())
    )
    output$tariq_png <- downloadHandler(
      filename = function() "Tariq_Diagnostico.png",
      content = function(file) tariq_png_reproducible(file, diagnostico_actual())
    )

    output$formatos_tabla <- renderDT({
      datatable(formatos_allqu_soportados(), options = list(pageLength = 30, scrollX = TRUE), rownames = FALSE)
    })
  })
}
