# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# ============================================================
# ALLQU · Tablas para la tesis (v1.2.0)
# Usa las funciones puras de R/tablas_tesis.R.
# ============================================================

mod_tablas_tesis_ui <- function(id) {
  ns <- NS(id)
  bloque <- function(tipo, titulo, ayuda, etiqueta) {
    tagList(
      div(class = "barra-contextual aq23-contexto", div(h2(titulo), p(ayuda))),
      card(class = "card-seccion", fill = FALSE,
        card_header("Variables"),
        uiOutput(ns(paste0("selector_", tipo))),
        div(class = "aq23-actions",
            actionButton(ns(paste0("generar_", tipo)), etiqueta, class = "btn btn-primary"))
      ),
      uiOutput(ns(paste0("resultado_", tipo)))
    )
  }
  tagList(
    navset_pill(
      id = ns("tipo"),
      nav_panel("Características de la muestra", value = "muestra",
        bloque("muestra", "Características de la muestra",
               "La tabla que suele abrir los resultados: frecuencias y porcentajes de las variables categóricas, y media (DE) de las numéricas.",
               "Generar tabla")),
      nav_panel("Descriptivos de varias variables", value = "varias",
        bloque("varias", "Descriptivos de varias variables",
               "Una sola tabla APA con n, M, DE, IC 95 %, mínimo, máximo, asimetría y curtosis con su error estándar, y α y ω de cada puntaje.",
               "Generar tabla"))
    )
  )
}

mod_tablas_tesis_server <- function(id, datos_compartidos, metadatos_variables = reactiveVal(NULL)) {
  moduleServer(id, function(input, output, session) {
    resultados <- reactiveValues(muestra = NULL, varias = NULL)

    meta_actual <- reactive({
      d <- datos_compartidos(); req(d)
      tryCatch(normalizar_metadata(metadatos_variables(), d), error = function(e) NULL)
    })

    representa_de <- function(meta, vars) {
      if (is.null(meta) || !nrow(meta)) return(rep("", length(vars)))
      r <- normalizar_representa_ayllu(meta$Representa[match(vars, meta$Variable)])
      ifelse(is.na(r), "", r)
    }

    output$selector_muestra <- renderUI({
      d <- datos_compartidos(); req(d); meta <- meta_actual()
      vars <- names(d)
      r <- representa_de(meta, vars)
      vars <- vars[!r %in% c("Ítem", "Identificador")]
      sugeridas <- vars[representa_de(meta, vars) %in% c("Sociodemográfica", "Contexto", "Condición/intervención")]
      selectizeInput(session$ns("vars_muestra"), "Variables que describen a la muestra",
                     choices = stats::setNames(vars, tt_etiqueta(vars, meta)), selected = sugeridas, multiple = TRUE,
                     options = list(plugins = list("remove_button"), placeholder = "Elija sexo, edad, carrera…"))
    })

    output$selector_varias <- renderUI({
      d <- datos_compartidos(); req(d); meta <- meta_actual()
      vars <- names(d)
      num <- vapply(vars, function(v) is.numeric(d[[v]]) || is.integer(d[[v]]), logical(1))
      r <- representa_de(meta, vars)
      vars <- vars[num & !r %in% c("Identificador")]
      sugeridas <- vars[representa_de(meta, vars) %in% c("Constructo/puntaje", "Dimensión/puntaje", "Resultado/rendimiento")]
      selectizeInput(session$ns("vars_varias"), "Variables numéricas o puntajes",
                     choices = stats::setNames(vars, tt_etiqueta(vars, meta)), selected = sugeridas, multiple = TRUE,
                     options = list(plugins = list("remove_button"), placeholder = "Elija los puntajes de sus instrumentos…"))
    })

    observeEvent(input$generar_muestra, {
      req(datos_compartidos())
      avisar_validacion(need(length(input$vars_muestra) > 0, "Elija al menos una variable que describa a la muestra."))
      tab <- tabla_caracteristicas_muestra(datos_compartidos(), input$vars_muestra, meta_actual())
      resultados$muestra <- list(tabla = tab, vars = input$vars_muestra,
                                 nota = paste0("N = ", nrow(datos_compartidos()), ". Los porcentajes se calculan sobre el total de la muestra."))
    })
    observeEvent(input$generar_varias, {
      req(datos_compartidos())
      avisar_validacion(need(length(input$vars_varias) > 0, "Elija al menos una variable numérica o un puntaje."))
      tab <- tabla_descriptivos_varias(datos_compartidos(), input$vars_varias, meta_actual())
      resultados$varias <- list(tabla = tab, vars = input$vars_varias, nota = nota_descriptivos_varias())
    })

    tabla_html <- function(tab) {
      sangria <- grepl("^\\s{2,}", tab[[1]])
      encabezado_grupo <- !sangria & apply(tab[-1], 1, function(f) all(!nzchar(f)))
      tags$table(class = "table table-sm tabla-apa aq-desc-table tt-tabla",
        tags$thead(tags$tr(lapply(names(tab), tags$th))),
        tags$tbody(lapply(seq_len(nrow(tab)), function(i) {
          tags$tr(class = if (encabezado_grupo[i]) "tt-grupo" else NULL,
            lapply(seq_along(tab), function(j) {
              val <- trimws(as.character(tab[i, j]))
              tags$td(style = if (j == 1 && sangria[i]) "padding-left:1.6rem" else NULL, val)
            }))
        })))
    }

    salida <- function(tipo, titulo, archivo) {
      renderUI({
        r <- resultados[[tipo]]
        if (is.null(r)) return(div(class = "aq-table-note", "Elija las variables y pulse «Generar tabla»."))
        card(class = "card-seccion", fill = FALSE,
          card_header(titulo),
          div(class = "table-responsive", tabla_html(r$tabla)),
          p(class = "small text-muted", tags$em("Nota. "), r$nota),
          div(class = "aq-export-row",
              downloadButton(session$ns(paste0("word_", tipo)), "Descargar en Word (APA)", class = "btn btn-outline-primary btn-sm")),
          tags$details(class = "suite-plegable", tags$summary("Reproducir en R"),
                       tags$pre(class = "aq-code", paste(codigo_tablas_tesis(tipo, r$vars), collapse = "\n")))
        )
      })
    }
    output$resultado_muestra <- salida("muestra", "Características de la muestra", "caracteristicas_muestra")
    output$resultado_varias <- salida("varias", "Descriptivos de las variables de estudio", "descriptivos_variables")

    descarga <- function(tipo, titulo, archivo) {
      downloadHandler(
        filename = function() paste0(archivo, ".docx"),
        content = function(file) {
          r <- resultados[[tipo]]; req(r)
          tab <- r$tabla; tab[[1]] <- sub("^\\s+", " ", tab[[1]])
          doc <- officer::read_docx()
          doc <- allqu_word_tabla_apa(doc, tab, numero = 1, titulo = titulo, nota = r$nota)
          print(doc, target = file)
        })
    }
    output$word_muestra <- descarga("muestra", "Características de la muestra", "caracteristicas_muestra")
    output$word_varias <- descarga("varias", "Descriptivos de las variables de estudio", "descriptivos_variables")
  })
}
