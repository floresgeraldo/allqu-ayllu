# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ==========================================================
# MÓDULO: IMPORTAR, CARACTERIZAR Y PREPARAR DATOS
# ==========================================================

constructos_allqu_v17 <- function() {
  sort(unique(c(
    "Adaptación a la vida universitaria", "Afecto negativo", "Afecto positivo",
    "Agotamiento emocional", "Ansiedad", "Apego adulto", "Apoyo a la autonomía",
    "Apoyo organizacional percibido", "Apoyo social", "Aprendizaje autorregulado",
    "Autoeficacia", "Autoeficacia académica", "Autoeficacia computacional",
    "Autoeficacia docente", "Autoconcepto", "Autoestima", "Bienestar psicológico",
    "Bienestar subjetivo", "Bienestar laboral", "Burnout académico", "Burnout laboral",
    "Calidad de vida", "Calidad del sueño", "Capital psicológico", "Clima organizacional",
    "Competencia digital docente", "Compromiso académico", "Compromiso laboral",
    "Compromiso organizacional", "Comportamiento organizacional ciudadano",
    "Comportamiento organizacional discrecional", "Conducta prosocial",
    "Conducta de voluntariado", "Control psicológico docente", "Cultura del honor",
    "Depresión", "Desempeño laboral", "Desregulación emocional", "Empatía",
    "Estrategias de afrontamiento", "Estrategias de aprendizaje", "Estrés laboral",
    "Estrés percibido", "Estilo motivacional docente", "Flexibilidad psicológica",
    "Florecimiento", "Frustración de las necesidades psicológicas básicas",
    "Fusión cognitiva", "Identidad profesional", "Ideación suicida",
    "Inteligencia emocional", "Intención de rotación", "Justicia organizacional",
    "Liderazgo transformacional", "Metacognición", "Mindfulness",
    "Motivación autónoma", "Necesidades psicológicas básicas", "Optimismo",
    "Orientación a la comparación social", "Regulación emocional",
    "Rendimiento académico", "Resiliencia", "Retención de empleados",
    "Retención del talento", "Riesgo de trastornos de conducta alimentaria",
    "Rumiación", "Satisfacción con la vida",
    "Satisfacción de las necesidades psicológicas básicas", "Sentido de coherencia",
    "Sentido de vida", "Sexismo ambivalente", "Somnolencia diurna",
    "Valores (Schwartz)", "Violencia simbólica"
  )))
}

mod_importar_ui <- function(id) {
  ns <- NS(id)
  drawer_id <- ns("config_drawer")

  tagList(
    div(
      class = "barra-contextual barra-contextual-ligera",
      div(
        h2("Importar y preparar datos"),
        p("Revise qué variables utilizará y organícelas sin modificar el archivo original.")
      ),
      tags$button(
        type = "button", class = "btn btn-primary boton-flotante-config",
        onclick = sprintf("toggleDrawer('%s')", drawer_id), "＋ Cargar archivo"
      )
    ),

    div(
      id = drawer_id, class = "drawer-config",
      div(class = "drawer-cabecera", h3("Cargar base de datos"),
          tags$button(type = "button", class = "cerrar-drawer",
                      onclick = sprintf("closeDrawer('%s')", drawer_id), "×")),
      fileInput(ns("archivo"), "Seleccione una base",
                accept = c(".xlsx", ".xls", ".csv", ".txt", ".tsv", ".sav", ".zsav", ".por", ".dta")),
      p(class = "nota-control", "Formatos: Excel, CSV, TXT, TSV, SPSS y Stata."),
      uiOutput(ns("mensaje_carga"))
    ),

    card(
      class = "card-seccion card-gestor",
      card_header(div(class = "cabecera-card-flex", span("1. Caracterizar variables"),
                      div(class = "cabecera-acciones",
                          downloadButton(ns("descargar_diccionario"), "Descargar diccionario", class = "btn btn-sm btn-outline-primary"),
                          actionButton(ns("restaurar_nombres"), "Restablecer", class = "btn btn-sm btn-outline-secondary")))),
      div(class = "instruccion-inline",
          tags$span(class = "instruccion-icono", "i"),
          span("Seleccione las variables pendientes y asigne qué representan. La caracterización es opcional.")),
      layout_columns(
        col_widths = c(5, 4, 3),
        div(
          class = "bloque-control-compacto",
          h5("Variables pendientes"),
          div(
            class = "lista-variables-pendientes",
            uiOutput(ns("variables_pendientes_ui"))
          )
        ),
        div(
          class = "bloque-control-compacto",
          h5("Clasificación"),
          radioButtons(
            ns("representa_seleccion"), NULL,
            choices = c("Variable del estudio", "Dimensión", "Puntaje total",
                        "Variable sociodemográfica", "Variable académica", "Ítem",
                        "Identificador", "Otra"),
            selected = "Variable del estudio"
          )
        ),
        div(
          class = "bloque-control-compacto",
          h5("Información adicional"),
          uiOutput(ns("detalle_caracterizacion"))
        )
      ),
      div(class = "fila-acciones-compacta",
          actionButton(ns("aplicar_caracterizacion"), "Aplicar caracterización", class = "btn btn-primary"),
          tags$details(
            class = "ayuda-plegable ayuda-inline",
            tags$summary("¿Cómo funciona?"),
            div(class = "ayuda-contenido",
                p("La clasificación permite ordenar selectores y construir tablas estructuradas."),
                p("Para una dimensión o un puntaje total, indique el constructo o instrumento correspondiente."))
          ))
    ),

    card(
      class = "card-seccion card-gestor",
      card_header(div(class = "cabecera-card-flex",
                      span("2. Variables caracterizadas"),
                      uiOutput(ns("contador_caracterizadas")))),
      DTOutput(ns("diccionario"))
    ),

    card(
      class = "card-seccion card-gestor",
      card_header("3. Variables incluidas en los análisis"),
      layout_columns(
        col_widths = c(8, 4),
        selectizeInput(ns("variables_excluir"), NULL,
                       choices = NULL, multiple = TRUE,
                       options = list(plugins = list("remove_button"), placeholder = "Seleccione variables para excluir")),
        div(class = "fila-botones-derecha",
            actionButton(ns("aplicar_exclusion"), "Excluir", class = "btn btn-outline-primary"),
            actionButton(ns("reincorporar_todas"), "Reincorporar todas", class = "btn btn-outline-secondary"))
      ),
      p(class = "nota-control", "Excluir una variable solo la oculta de los módulos; no la elimina del archivo original.")
    ),

    card(
      class = "card-seccion card-gestor",
      card_header(div(class = "cabecera-card-flex", span("4. Vista previa de la base activa"),
                      tags$button(type = "button", class = "btn btn-sm boton-ampliar",
                                  onclick = "toggleCardFullscreen(this)", "⛶ Ampliar"))),
      DTOutput(ns("vista_previa"))
    ),

    tags$details(
      class = "herramienta-avanzada",
      tags$summary("Herramientas avanzadas"),
      div(
        class = "herramienta-avanzada-contenido",
        h5("Diccionario CSV (opcional)"),
        p(class = "nota-control", "Cargue un diccionario únicamente si desea caracterizar variables de forma masiva."),
        fileInput(ns("cargar_diccionario"), "Elegir archivo CSV", accept = ".csv"),
        h5("Estructura completa de variables"),
        DTOutput(ns("estructura"))
      )
    )
  )
}

mod_importar_server <- function(id, datos_originales, datos_compartidos, nombre_archivo,
                                nombres_reportes, metadatos_variables) {
  moduleServer(id, function(input, output, session) {

    normalizar_representa <- function(x) {
      permitidos <- c("Variable del estudio", "Dimensión", "Puntaje total",
                      "Variable sociodemográfica", "Variable académica", "Ítem",
                      "Identificador", "Otra")
      x <- trimws(as.character(x))
      ifelse(x %in% permitidos | grepl("^Otra:", x), x, "Variable del estudio")
    }

    actualizar_base_activa <- function() {
      req(datos_originales(), metadatos_variables())
      meta <- metadatos_variables()
      activas <- meta$Variable[meta$Incluir]
      datos_compartidos(datos_originales()[, activas, drop = FALSE])
      mapa <- stats::setNames(meta$`Nombre para reportes`, meta$Variable)
      nombres_reportes(mapa)
    }

    observeEvent(metadatos_variables(), {
      meta <- metadatos_variables()
      if (is.null(meta)) {
        updateSelectizeInput(session, "variables_excluir", choices = character(0), selected = character(0), server = TRUE)
        return()
      }
      vars <- meta$Variable
      excluidas <- meta$Variable[!as.logical(meta$Incluir)]
      updateSelectizeInput(
        session, "variables_excluir",
        choices = vars, selected = excluidas, server = TRUE
      )
    }, ignoreInit = FALSE)

    observeEvent(input$archivo, {
      req(input$archivo)
      tryCatch({
        datos <- leer_archivo(input$archivo$datapath, input$archivo$name)
        vars <- names(datos)
        tipos_detectados <- vapply(datos, function(x) {
          if (inherits(x, c("Date", "POSIXct", "POSIXt"))) {
            "Fecha"
          } else if (is.numeric(x) || is.integer(x)) {
            "Numérica"
          } else if (is.factor(x) || is.logical(x) || length(unique(x[!is.na(x)])) <= 12) {
            "Categórica"
          } else {
            "Texto"
          }
        }, character(1))

        meta <- data.frame(
          Variable = vars,
          `Tipo detectado` = unname(tipos_detectados),
          `Nombre para reportes` = vars,
          Representa = "Variable del estudio",
          `Constructo o instrumento` = "",
          Caracterizada = FALSE,
          Incluir = TRUE,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        datos_originales(datos)
        metadatos_variables(meta)
        nombre_archivo(input$archivo$name)
        actualizar_base_activa()
        updateSelectizeInput(session, "variables_excluir", choices = vars, selected = character(0), server = TRUE)
        showNotification("La base fue cargada correctamente.", type = "message")
      }, error = function(e) {
        datos_originales(NULL); datos_compartidos(NULL); nombres_reportes(NULL); metadatos_variables(NULL)
        showNotification(paste("No se pudo leer el archivo:", e$message), type = "error", duration = 10)
      })
    })

    output$mensaje_carga <- renderUI({
      req(datos_compartidos())
      div(class = "alert alert-success", strong("Archivo activo"), br(),
          paste(nrow(datos_compartidos()), "filas ·", ncol(datos_compartidos()), "variables activas"))
    })

    # Restaurado en 0.10.17 al patrón dinámico que funcionaba en Allqu 0.10.8.
    output$variables_pendientes_ui <- renderUI({
      meta <- metadatos_variables()
      if (is.null(meta)) {
        return(div(class = "estado-vacio-compacto", "Cargue una base para comenzar"))
      }
      pendientes <- meta$Variable[!meta$Caracterizada]
      if (length(pendientes) == 0) {
        return(div(class = "estado-completo-compacto", "✓ Todas las variables fueron caracterizadas"))
      }
      etiquetas <- meta$`Nombre para reportes`[match(pendientes, meta$Variable)]
      checkboxGroupInput(
        session$ns("variables_caracterizar"), NULL,
        choices = stats::setNames(pendientes, etiquetas),
        selected = character(0)
      )
    })


    output$contador_caracterizadas <- renderUI({
      meta <- metadatos_variables()
      if (is.null(meta)) return(NULL)
      n <- sum(meta$Caracterizada)
      span(class = "contador-variables", paste(n, if (n == 1) "variable" else "variables"))
    })

    output$detalle_caracterizacion <- renderUI({
      tipo <- input$representa_seleccion
      if (identical(tipo, "Otra")) {
        textInput(session$ns("otra_especificacion"), NULL, placeholder = "Especifique qué representa")
      } else if (tipo %in% c("Dimensión", "Puntaje total")) {
        meta <- metadatos_variables()
        existentes <- character(0)
        if (!is.null(meta)) {
          existentes <- unique(trimws(meta$`Constructo o instrumento`))
          existentes <- existentes[nzchar(existentes)]
        }
        tagList(
          selectizeInput(
            session$ns("constructo_existente"), "Constructo (autocompletar)",
            choices = c(stats::setNames("", ""), stats::setNames(unique(c(constructos_allqu_v17(), existentes)), unique(c(constructos_allqu_v17(), existentes)))),
            selected = "",
            options = list(
              create = TRUE,
              placeholder = "Escriba para buscar o registrar otro constructo",
              maxOptions = 12,
              openOnFocus = FALSE,
              allowEmptyOption = TRUE
            )
          ),
          p(class = "nota-control", "Si el constructo no aparece, puede escribirlo y registrarlo manualmente.")
        )
      } else {
        div(class = "campo-vacio-intencional", "No requiere información adicional")
      }
    })

    observeEvent(input$aplicar_caracterizacion, {
      req(metadatos_variables())
      seleccion <- input$variables_caracterizar
      avisar_validacion(need(length(seleccion) > 0, "Seleccione al menos una variable."))
      tipo <- input$representa_seleccion
      meta <- metadatos_variables()
      idx <- meta$Variable %in% seleccion
      meta$Representa[idx] <- tipo
      if (identical(tipo, "Otra")) {
        detalle <- trimws(if (is.null(input$otra_especificacion)) "" else input$otra_especificacion)
        avisar_validacion(need(nzchar(detalle), "Especifique qué representa la variable."))
        meta$Representa[idx] <- paste0("Otra: ", detalle)
        meta$`Constructo o instrumento`[idx] <- ""
      } else if (tipo %in% c("Dimensión", "Puntaje total")) {
        seleccionado <- if (is.null(input$constructo_existente)) "" else input$constructo_existente
        constructo <- trimws(seleccionado)
        avisar_validacion(need(nzchar(constructo), "Seleccione o cree un constructo o instrumento."))
        meta$`Constructo o instrumento`[idx] <- constructo
      } else {
        meta$`Constructo o instrumento`[idx] <- ""
      }
      meta$Caracterizada[idx] <- TRUE
      metadatos_variables(meta)
      actualizar_base_activa()
      updateCheckboxGroupInput(session, "variables_caracterizar", selected = character(0))
      showNotification("Caracterización aplicada.", type = "message")
    })

    output$diccionario <- renderDT({
      req(metadatos_variables())
      meta <- metadatos_variables()
      meta <- meta[meta$Caracterizada, , drop = FALSE]
      if (nrow(meta) == 0) {
        return(datatable(data.frame(Mensaje = "Todavía no hay variables caracterizadas"),
                         rownames = FALSE, options = list(dom = "t"), class = "compact"))
      }
      tabla <- meta[, c("Variable", "Tipo detectado", "Nombre para reportes", "Representa", "Constructo o instrumento")]
      tabla$`Constructo o instrumento`[is.na(tabla$`Constructo o instrumento`) | !nzchar(trimws(tabla$`Constructo o instrumento`))] <- "—"
      tabla$`¿Se usa en los análisis?` <- ifelse(as.logical(meta$Incluir), "Sí", "No (excluida)")
      tabla$Acción <- sprintf(
        '<button type="button" class="btn btn-sm btn-outline-danger btn-anular-caracterizacion" data-variable="%s" title="Quitar la caracterización de esta variable">Deshacer</button>',
        htmltools::htmlEscape(tabla$Variable)
      )
      names(tabla)[names(tabla) == "Nombre para reportes"] <- "Nombre en tablas (editable)"
      names(tabla)[names(tabla) == "Representa"] <- "Qué representa"
      datatable(
        tabla, escape = FALSE,
        editable = list(target = "cell", disable = list(columns = c(0, 1, 3, 4, 5, 6))),
        selection = "none", rownames = FALSE,
        caption = htmltools::tags$caption(style = "caption-side: bottom; font-size: .85em; color: #5b6b7a;",
          "Haga doble clic en «Nombre en tablas» para cambiar cómo aparecerá la variable en sus tablas y figuras."),
        callback = JS(sprintf(
          "table.on('click', '.btn-anular-caracterizacion', function(){ Shiny.setInputValue('%s', $(this).data('variable'), {priority: 'event'}); });",
          session$ns("anular_caracterizacion")
        )),
        options = list(scrollX = TRUE, pageLength = 15, autoWidth = TRUE,
                       columnDefs = list(list(orderable = FALSE, targets = 6))),
        class = "stripe hover compact"
      )
    })

    observeEvent(input$anular_caracterizacion, {
      req(metadatos_variables(), input$anular_caracterizacion)
      meta <- metadatos_variables()
      idx <- meta$Variable == input$anular_caracterizacion
      if (!any(idx)) return()
      meta$Representa[idx] <- "Variable del estudio"
      meta$`Constructo o instrumento`[idx] <- ""
      meta$Caracterizada[idx] <- FALSE
      metadatos_variables(meta)
      actualizar_base_activa()
      showNotification("La caracterización fue anulada. La variable volvió a la lista de pendientes.", type = "message")
    })

    observeEvent(input$diccionario_cell_edit, {
      info <- input$diccionario_cell_edit
      meta <- metadatos_variables()
      if (is.null(meta) || info$col != 2) return()
      visibles <- meta[meta$Caracterizada, , drop = FALSE]
      if (info$row < 1 || info$row > nrow(visibles)) return()
      variable <- visibles$Variable[info$row]
      idx <- match(variable, meta$Variable)
      valor <- trimws(as.character(info$value))
      if (!nzchar(valor)) valor <- variable
      meta$`Nombre para reportes`[idx] <- valor
      metadatos_variables(meta)
      actualizar_base_activa()
    })

    observeEvent(input$aplicar_exclusion, {
      req(metadatos_variables())
      meta <- metadatos_variables()
      seleccionadas <- if (is.null(input$variables_excluir)) character(0) else input$variables_excluir
      meta$Incluir <- !(meta$Variable %in% seleccionadas)
      metadatos_variables(meta)
      actualizar_base_activa()
      showNotification("La base activa fue actualizada.", type = "message")
    })

    observeEvent(input$reincorporar_todas, {
      req(metadatos_variables())
      meta <- metadatos_variables(); meta$Incluir <- TRUE
      metadatos_variables(meta); actualizar_base_activa()
      updateSelectizeInput(session, "variables_excluir", selected = character(0))
      showNotification("Todas las variables fueron reincorporadas.", type = "message")
    })

    observeEvent(input$restaurar_nombres, {
      req(metadatos_variables())
      meta <- metadatos_variables(); meta$`Nombre para reportes` <- meta$Variable
      metadatos_variables(meta); actualizar_base_activa()
      showNotification("Se restauraron los nombres originales.", type = "message")
    })

    output$descargar_diccionario <- downloadHandler(
      filename = function() "diccionario_variables_allqu.csv",
      content = function(file) {
        meta <- metadatos_variables()
        meta$Caracterizada <- ifelse(as.logical(meta$Caracterizada), "Sí", "No")
        meta$Incluir <- ifelse(as.logical(meta$Incluir), "Sí", "No")
        utils::write.csv(meta, file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )

    observeEvent(input$cargar_diccionario, {
      req(datos_originales(), input$cargar_diccionario)
      tryCatch({
        dic <- utils::read.csv(input$cargar_diccionario$datapath, stringsAsFactors = FALSE,
                               check.names = FALSE, fileEncoding = "UTF-8")
        validate(need("Variable" %in% names(dic), "El diccionario debe contener la columna Variable."))
        meta <- metadatos_variables()
        for (i in seq_len(nrow(meta))) {
          j <- match(meta$Variable[i], dic$Variable)
          if (!is.na(j)) {
            for (nm in intersect(names(meta), names(dic))) meta[i, nm] <- dic[j, nm]
          }
        }
        meta$Representa <- normalizar_representa(meta$Representa)
        if (!"Caracterizada" %in% names(meta)) meta$Caracterizada <- FALSE
        si_no <- function(v) { v <- tolower(trimws(as.character(v))); ifelse(v %in% c("sí", "si", "true", "t", "1"), TRUE, ifelse(v %in% c("no", "false", "f", "0"), FALSE, NA)) }
        meta$Caracterizada <- si_no(meta$Caracterizada)
        meta$Caracterizada[is.na(meta$Caracterizada)] <- FALSE
        meta$Incluir <- si_no(meta$Incluir)
        meta$Incluir[is.na(meta$Incluir)] <- TRUE
        metadatos_variables(meta); actualizar_base_activa()
        updateSelectizeInput(session, "variables_excluir", selected = meta$Variable[!meta$Incluir])
        showNotification("Diccionario cargado.", type = "message")
      }, error = function(e) showNotification(paste("No se pudo cargar el diccionario:", e$message), type = "error"))
    })

    output$vista_previa <- renderDT({
      req(datos_compartidos())
      datatable(head(datos_compartidos(), 50), extensions = "Scroller",
                options = list(scrollX = TRUE, scrollY = 420, scroller = TRUE, pageLength = 15, autoWidth = TRUE),
                rownames = FALSE, class = "stripe hover compact")
    })

    output$estructura <- renderDT({
      req(datos_originales(), metadatos_variables())
      datos <- datos_originales(); meta <- metadatos_variables()
      estructura <- data.frame(
        Variable = names(datos),
        `Tipo detectado` = meta$`Tipo detectado`[match(names(datos), meta$Variable)],
        `Nombre para reportes` = meta$`Nombre para reportes`[match(names(datos), meta$Variable)],
        Representa = meta$Representa[match(names(datos), meta$Variable)],
        `Constructo o instrumento` = meta$`Constructo o instrumento`[match(names(datos), meta$Variable)],
        Estado = ifelse(meta$Incluir[match(names(datos), meta$Variable)], "Activa", "Excluida"),
        Clase = vapply(datos, function(x) paste(class(x), collapse = ", "), character(1)),
        `Valores válidos` = vapply(datos, function(x) sum(!is.na(x)), numeric(1)),
        `Valores perdidos` = vapply(datos, function(x) sum(is.na(x)), numeric(1)),
        `Valores únicos` = vapply(datos, function(x) length(unique(x[!is.na(x)])), numeric(1)),
        check.names = FALSE
      )
      datatable(estructura, extensions = "Scroller",
                options = list(scrollX = TRUE, scrollY = 460, scroller = TRUE, pageLength = 20, autoWidth = TRUE),
                rownames = FALSE, class = "stripe hover compact")
    })
  })
}
