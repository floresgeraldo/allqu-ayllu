# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_correlaciones_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "barra-contextual aq23-contexto",
      div(
        h2("Analizar relaciones"),
        p("Elija primero el tipo de relación. Cada modalidad se configura en su propia pantalla.")
      )
    ),

    tags$details(class="hatun-guia-inicio suite-plegable", tags$summary("Para comenzar"), tags$ol(tags$li("Seleccione dos variables o una matriz de variables."), tags$li("Elija Pearson cuando desea resumir una relación lineal entre variables cuantitativas; elija Spearman cuando su pregunta se refiere a una relación monotónica basada en rangos o trabaja con variables ordinales."), tags$li("Revise forma de la relación, independencia y observaciones influyentes. La no normalidad, por sí sola, no determina Spearman.")), tags$details(class="hatun-ayuda-plegable", tags$summary(strong("Ver diferencia entre Pearson y Spearman")), div(class="hatun-ayuda-contenido", p(strong("Pearson:"), " resume asociación lineal."), p(strong("Spearman:"), " resume asociación monotónica mediante rangos; no requiere normalidad."), p("Una relación en U puede ser fuerte pero no monotónica, por lo que Spearman puede no representarla adecuadamente.")))),

    allqu_aula_ui("correlaciones"),

    div(
      class = "aq-macro-tabs",
      navset_pill(
        id = ns("modo"),
        selected = "dos",
        nav_panel("Dos variables", value = "dos"),
        nav_panel("Matriz múltiple", value = "matriz"),
        nav_panel("Matriz por constructos", value = "estructurada")
      )
    ),

    uiOutput(ns("pantalla_relaciones")),

    conditionalPanel(
      condition = sprintf("output['%s']", ns("hay_resultados")),
      shiny::div(
        class = "aq23-results",
        div(class = "aq-export-row",
            downloadButton(ns("exportar_word"), "Word", class = "btn btn-outline-primary btn-sm"),
            downloadButton(ns("exportar_excel"), "Excel", class = "btn btn-outline-primary btn-sm")),
        navset_card_tab(
          id = ns("resultados_tabs"),
          bslib::nav_panel("Resumen", uiOutput(ns("estrategia")), uiOutput(ns("estadisticos_adicionales"))),
          bslib::nav_panel("Supuestos y condiciones", uiOutput(ns("cumplimiento")), uiOutput(ns("opciones_supuestos")), acciones_detalle_supuestos_ui(ns)),
          bslib::nav_panel("Tabla", uiOutput(ns("tablas_apa"))),
          bslib::nav_panel("Interpretación", uiOutput(ns("interpretacion")), uiOutput(ns("metodologia"))),
          bslib::nav_panel("Gráficos y lectura", div(class="aq-plot-panel",
            div(class="aq-plot-hint", strong("Relación visual"), span("Observe dirección, intensidad, forma y posibles observaciones influyentes antes de interpretar el coeficiente.")),
            div(class="aq-plot-download", downloadButton(ns("exportar_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
            plotOutput(ns("grafico"), height = "100%"),
            uiOutput(ns("lectura_grafico")))),
          bslib::nav_panel("Método y referencias", uiOutput(ns("metodo_referencias"))),
          bslib::nav_panel("Reproducir en R", uiOutput(ns("datos_r_info")), div(class="aq-export-row", downloadButton(ns("descargar_rds_r"), "Datos RDS", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_csv_r"), "Datos CSV", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_paquete_r"), "Análisis para R", class="btn btn-primary btn-sm")), uiOutput(ns("procedimiento_correlacion")))
        )
      )
    )
  )
}

mod_correlaciones_server <- function(id, datos_compartidos, nombres_reportes,
                                      metadatos_variables = reactiveVal(NULL),
                                      mostrar_sugerencias = reactive(FALSE), initial_state = reactive(NULL), on_result = NULL,
                                      archivo_fuente = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    mantener_outputs_allqu_activos(session, output, c('pantalla_relaciones', 'orientacion_estructurada', 'estado', 'estrategia', 'cumplimiento', 'tablas_apa', 'interpretacion', 'metodologia', 'grafico', 'lectura_grafico', 'estadisticos_adicionales', 'procedimiento_correlacion', 'hay_resultados'))

    resultado <- reactiveVal(NULL)
    fuente_resultado <- reactiveVal(NULL)
    ejecucion_registrable <- reactiveVal(FALSE)
    # v1.0.0. controles físicos: no dependen de renderUI para existir en el DOM.


    # v1.0.0. persistencia del proceso
    observe({
      st <- initial_state()
      if (!is.null(st) && is.null(isolate(resultado()))) resultado(st)
    })
    observeEvent(resultado(), {
      val <- resultado()
      if (!is.null(val) && is.function(on_result)) on_result("correlaciones", val)
    }, ignoreInit = TRUE)


    vars_disponibles <- reactive({
      req(datos_compartidos())
      variables_elegibles(datos_compartidos(), metadatos_variables(), analisis = "correlacion")
    })

    constructos_disponibles <- reactive({
      d <- datos_compartidos()
      req(d)
      vars <- vars_disponibles()
      meta <- normalizar_metadata(metadatos_variables(), d)
      if (is.null(meta) || !nrow(meta)) return(character(0))
      mm <- meta[
        meta$Incluir &
          meta$Variable %in% vars &
          meta$Rol %in% c("Dimensión", "Puntaje total") &
          nzchar(meta$Constructo),
        , drop = FALSE
      ]
      unique(mm$Constructo)
    })

    output$pantalla_relaciones <- renderUI({
      d <- datos_compartidos()
      if (is.null(d)) {
        return(card(
          class = "card-seccion",
          fill = FALSE,
          card_header("Relaciones"),
          div(class = "alert alert-warning mb-0", "Allqu no está recibiendo una base activa.")
        ))
      }

      vars <- vars_disponibles()
      validate(need(length(vars) >= 2, "Se necesitan al menos dos variables cuantitativas u ordinales."))
      opciones <- choices_para_reporte(vars, nombres_reportes)
      modo <- input$modo %||% "dos"

      cabecera_estado <- div(
        class = "aq26-relaciones-meta",
        span(strong(ncol(d)), " variables en la base"),
        span(" · "),
        span(strong(length(vars)), " compatibles con Relaciones")
      )

      controles_comunes <- tagList(
        selectInput(
          session$ns("estrategia_manual"),
          "Estrategia",
          choices = c("Pearson" = "pearson", "Spearman" = "spearman"),
          selected = isolate(input$estrategia_manual) %||% "pearson"
        ),
        checkboxInput(
          session$ns("mostrar_ecuacion"),
          "Mostrar ecuación en el gráfico",
          value = isTRUE(isolate(input$mostrar_ecuacion))
        ),
        div(
          class = "aq23-actions",
          actionButton(session$ns("analizar"), "Analizar", class = "btn btn-primary"),
          actionButton(session$ns("nuevo"), "Cambiar variables", class = "btn btn-outline-secondary")
        )
      )

      estado_panel <- card(
        class = "card-seccion aq23-status",
        fill = FALSE,
        card_header("Estado"),
        uiOutput(session$ns("estado"))
      )

      if (identical(modo, "dos")) {
        return(tagList(
          div(
            class = "aq26-relaciones-screen-title",
            h3("Relación entre dos variables"),
            p("Seleccione exactamente dos variables para un análisis detallado de su relación.")
          ),
          div(
            class = "aq23-workbench",
            card(
              class = "card-seccion aq23-variables",
              fill = FALSE,
              card_header("Elija las dos variables"),
              cabecera_estado,
              selectInput(session$ns("x"), "Primera variable", choices = opciones, selected = vars[1]),
              selectInput(session$ns("y"), "Segunda variable", choices = opciones, selected = vars[2])
            ),
            card(
              class = "card-seccion aq23-config",
              fill = FALSE,
              card_header("Configurar análisis"),
              controles_comunes
            ),
            estado_panel
          )
        ))
      }

      if (identical(modo, "matriz")) {
        seleccion <- vars[seq_len(min(4, length(vars)))]
        return(tagList(
          div(
            class = "aq26-relaciones-screen-title",
            h3("Matriz de correlaciones. múltiples variables"),
            p("Seleccione dos o más variables. Allqu calculará todas las correlaciones por pares.")
          ),
          div(
            class = "aq23-workbench",
            card(
              class = "card-seccion aq23-variables",
              fill = FALSE,
              card_header("Variables. selección múltiple"),
              cabecera_estado,
              selectizeInput(
                session$ns("variables"),
                "Variables de la matriz",
                choices = opciones,
                selected = seleccion,
                multiple = TRUE,
                options = list(
                  plugins = list("remove_button"),
                  placeholder = "Seleccione dos o más variables"
                )
              )
            ),
            card(
              class = "card-seccion aq23-config",
              fill = FALSE,
              card_header("Configurar matriz"),
              controles_comunes
            ),
            estado_panel
          )
        ))
      }

      cons <- constructos_disponibles()
      seleccion_cons <- cons[seq_len(min(3, length(cons)))]
      tagList(
        div(
          class = "aq26-relaciones-screen-title",
          h3("Matriz por constructos. múltiples variables"),
          p("Seleccione dos o tres constructos y el nivel de información que desea correlacionar.")
        ),
        div(
          class = "aq23-workbench",
          card(
            class = "card-seccion aq23-variables",
            fill = FALSE,
            card_header("Constructos"),
            cabecera_estado,
            if (!length(cons)) {
              div(
                class = "alert alert-warning",
                "No se encontraron dos o más constructos con puntajes totales o dimensiones caracterizadas en Allqucha."
              )
            } else {
              selectizeInput(
                session$ns("constructos"),
                "Constructos",
                choices = cons,
                selected = seleccion_cons,
                multiple = TRUE,
                options = list(
                  plugins = list("remove_button"),
                  maxItems = 3,
                  placeholder = "Seleccione dos o tres constructos"
                )
              )
            },
            radioButtons(
              session$ns("nivel_estructurado"),
              "Contenido de las tablas",
              choices = c(
                "Puntajes totales" = "totales",
                "Dimensiones" = "dimensiones",
                "Puntajes totales y dimensiones" = "ambos"
              ),
              selected = isolate(input$nivel_estructurado) %||% "ambos"
            ),
            uiOutput(session$ns("orientacion_estructurada"))
          ),
          card(
            class = "card-seccion aq23-config",
            fill = FALSE,
            card_header("Configurar matriz"),
            controles_comunes
          ),
          estado_panel
        )
      )
    })
    outputOptions(output, "pantalla_relaciones", suspendWhenHidden = FALSE)


    output$orientacion_estructurada <- renderUI({
      modo <- input$modo %||% "dos"
      if (!identical(modo, "estructurada")) return(NULL)
      meta <- normalizar_metadata(metadatos_variables(), datos_compartidos())
      if (is.null(meta) || is.null(input$constructos) || length(input$constructos) < 1) {
        return(div(
          class = "alert alert-info",
          "Seleccione dos o tres constructos para revisar la estructura que Allqu utilizará."
        ))
      }
      meta$Rol <- trimws(as.character(meta$Rol))
      meta$Constructo <- trimws(as.character(meta$Constructo))
      sel <- meta[
        meta$Incluir & meta$Constructo %in% input$constructos &
          meta$Rol %in% c("Dimensión", "Puntaje total"),
        , drop = FALSE
      ]
      totales <- sel$Variable[sel$Rol == "Puntaje total"]
      dimensiones <- sel$Variable[sel$Rol == "Dimensión"]
      div(
        class = "alert alert-info",
        strong("Estructura detectada"),
        tags$ul(
          tags$li(paste0("Constructos: ", paste(input$constructos, collapse = ", "))),
          tags$li(paste0("Puntajes totales: ", length(totales), if (length(totales)) paste0(" (", paste(totales, collapse = ", "), ")") else "")),
          tags$li(paste0("Dimensiones: ", length(dimensiones), if (length(dimensiones)) paste0(" (", paste(dimensiones, collapse = ", "), ")") else ""))
        ),
        "Al seleccionar ambos niveles, Allqu genera una tabla de puntajes totales y otra de dimensiones."
      )
    })

    observeEvent(
      list(
        input$modo, input$x, input$y, input$variables,
        input$constructos, input$nivel_estructurado,
        input$estrategia_manual
      ),
      resultado(NULL),
      ignoreInit = TRUE
    )

    observeEvent(input$nuevo, resultado(NULL))
    observeEvent(input$reiniciar_resultado, resultado(NULL))

    observeEvent(input$analizar, {
      req(datos_compartidos())

      variables_totales <- character(0)
      variables_dimensiones <- character(0)
      constructos <- character(0)
      metadata_estructurada <- NULL

      modo <- input$modo %||% "dos"
      if (identical(modo, "dos")) {
        variables <- c(input$x %||% "", input$y %||% "")
        variables <- variables[nzchar(variables)]
      } else if (identical(modo, "matriz")) {
        variables <- input$variables %||% character(0)
      } else {
        meta <- normalizar_metadata(metadatos_variables(), datos_compartidos())
        avisar_validacion(need(!is.null(meta) && nrow(meta), "No se encontró la caracterización de variables."))
        constructos <- input$constructos
        avisar_validacion(
          need(length(constructos) >= 2, "Seleccione al menos dos constructos."),
          need(length(constructos) <= 3, "Seleccione como máximo tres constructos.")
        )

        meta$Rol <- trimws(as.character(meta$Rol))
        meta$Constructo <- trimws(as.character(meta$Constructo))
        constructos <- trimws(as.character(constructos))
        meta_sel <- meta[
          meta$Incluir &
            meta$Constructo %in% constructos &
            meta$Rol %in% c("Dimensión", "Puntaje total"),
          , drop = FALSE
        ]
        # Conserva el orden de los constructos elegido por el investigador y
        # separa de forma inequívoca los puntajes totales de las dimensiones.
        meta_sel$orden_constructo <- match(meta_sel$Constructo, constructos)
        meta_sel <- meta_sel[order(meta_sel$orden_constructo, match(meta_sel$Variable, names(datos_compartidos()))), , drop = FALSE]
        metadata_estructurada <- meta_sel
        variables_totales <- unique(meta_sel$Variable[meta_sel$Rol == "Puntaje total"])
        variables_dimensiones <- unique(meta_sel$Variable[meta_sel$Rol == "Dimensión"])
        nivel_estructurado <- input$nivel_estructurado %||% "ambos"

        if (identical(nivel_estructurado, "totales")) {
          variables <- variables_totales
          avisar_validacion(need(length(variables) >= 2,
                        "Se requieren puntajes totales en al menos dos de los constructos seleccionados."))
        } else if (identical(nivel_estructurado, "dimensiones")) {
          variables <- variables_dimensiones
          avisar_validacion(need(length(variables) >= 2,
                        "Se requieren al menos dos dimensiones entre los constructos seleccionados."))
        } else {
          avisar_validacion(
            need(length(variables_totales) >= 2,
                 "Para generar la tabla de totales se requieren puntajes totales en al menos dos constructos."),
            need(length(variables_dimensiones) >= 2,
                 "Para generar la tabla dimensional se requieren al menos dos dimensiones.")
          )
          variables <- unique(c(variables_totales, variables_dimensiones))
        }
      }

      avisar_validacion(
        need(length(variables) >= 2, "Selecciona al menos dos variables."),
        need(length(unique(variables)) == length(variables), "No repitas variables.")
      )

      # Puntaje total frente a una dimensión del mismo constructo: parte-todo.
      meta_pt <- tryCatch(normalizar_metadata(metadatos_variables(), datos_compartidos()), error = function(e) NULL)
      parte_todo <- if (identical(modo, "estructurada")) list() else allqu_pares_parte_todo(variables, meta_pt)
      if (identical(modo, "dos")) {
        if (length(parte_todo)) { showNotification(paste0(
          "No se calcula esta correlación: ", variables[1], " y ", variables[2],
          " pertenecen al mismo constructo y una forma parte de la otra (total, dimensión o ítem). ",
          "La correlación estaría inflada por construcción. Elija variables de constructos distintos."), type = "error", duration = 15); resultado(NULL); return(invisible()) }
      }

      df <- as.data.frame(lapply(datos_compartidos()[, variables, drop = FALSE], convertir_numerica))
      names(df) <- variables
      validas <- complete.cases(df)
      df_completo <- df[validas, , drop = FALSE]

      avisar_validacion(
        need(nrow(df_completo) >= 5, "Se necesitan al menos cinco casos completos."),
        need(
          all(vapply(df_completo, function(x) length(unique(x)) >= 2, logical(1))),
          "Todas las variables deben presentar variación."
        )
      )

      normas <- lapply(df_completo, normalidad_simple)
      normalidad_ok <- all(vapply(normas, function(x) x$ok, logical(1)))
      metodo <- input$estrategia_manual %||% "pearson"
      # v1.1.0: la normalidad no decide automáticamente Pearson vs. Spearman.
      # La elección pertenece a la pregunta (lineal vs. monotónica/rangos) y al nivel de medición.
      recomendada <- metodo

      matriz <- stats::cor(df_completo, method = metodo)
      pmat <- matrix(
        NA_real_, ncol(df_completo), ncol(df_completo),
        dimnames = list(variables, variables)
      )
      diag(pmat) <- 0
      if (ncol(df_completo) >= 2L) {
        for (i in seq_len(ncol(df_completo) - 1L)) {
          for (j in seq.int(i + 1L, ncol(df_completo))) {
            pv <- tryCatch(
              suppressWarnings(
                stats::cor.test(
                  df_completo[[i]], df_completo[[j]],
                  method = metodo, exact = FALSE
                )$p.value
              ),
              error = function(e) NA_real_
            )
            pmat[i, j] <- pv
            pmat[j, i] <- pv
          }
        }
      }

      # v1.0.35: para matrices no se conserva una copia completa de los datos.
      # El modo de dos variables sí la necesita para el diagrama de dispersión.
      datos_resultado <- if (identical(modo, "dos")) df_completo else NULL

      fuente_resultado(archivo_fuente())
      ejecucion_registrable(TRUE)
      resultado(list(
        modo = modo,
        nivel_estructurado = if (identical(modo, "estructurada")) (input$nivel_estructurado %||% "ambos") else NULL,
        constructos = constructos,
        variables = variables,
        variables_totales = variables_totales,
        variables_dimensiones = variables_dimensiones,
        metadata_estructurada = metadata_estructurada,
        etiquetas = nombre_para_reporte(variables, nombres_reportes),
        datos = datos_resultado,
        n_inicial = nrow(df),
        n = nrow(df_completo),
        excluidos = nrow(df) - nrow(df_completo),
        normas = normas,
        normalidad_ok = normalidad_ok,
        recomendada = recomendada,
        metodo = metodo,
        manual = input$estrategia_manual != recomendada,
        matriz = matriz,
        pmat = pmat,
        parte_todo = parte_todo
      ))
    })

    observeEvent(resultado(), {
      r <- resultado(); req(r)
      if (!is.null(r)) {
        showNotification("Relación calculada correctamente. Puede revisar resultados o cambiar variables.", type="message", duration=5)
      }
    }, ignoreInit=TRUE)

    output$hay_resultados <- reactive(!is.null(resultado()))
    outputOptions(output, "hay_resultados", suspendWhenHidden = FALSE)

    output$estado <- renderUI({
      if (is.null(resultado())) {
        div(class = "tarjeta-inicial", div(class = "tarjeta-inicial-icono", "🔗"),
            h3("Aún no se ha ejecutado este análisis."),
            p("Elija las variables y pulse Analizar. Los resultados aparecerán debajo."),
            div(class="flujo-mini", span("① Seleccionar"), span("→"), span("② Ejecutar"), span("→"), span("③ Revisar pestañas")))
      } else div(class="alert alert-success", strong("Análisis ejecutado. "), "Revise los resultados en las pestañas inferiores.")
    })

    output$estrategia <- renderUI({
      r <- resultado(); req(r)
      nombre <- if (r$metodo == "pearson") "Pearson" else "Spearman"
      sugerida <- if (r$recomendada == "pearson") "Pearson" else "Spearman"
      etiquetas_vars <- if (length(r$etiquetas)) paste(r$etiquetas, collapse=" · ") else paste(r$variables, collapse=" · ")
      modo_txt <- switch(r$modo %||% "dos", dos="Dos variables", matriz="Matriz clásica", estructurada="Matriz por constructos", "Relaciones")
      tagList(
        resultado_principal_correlacion_ui(r),
        div(
          class = "alert alert-light borde-suave resumen-configuracion-relacion",
          strong(modo_txt),
          br(),
          span(paste0("Variables: ", etiquetas_vars)),
          br(),
          span(paste0("Coeficiente: ", nombre, " · Casos completos: n = ", r$n))
        ),
        resumen_uso_datos_ui(nrow(datos_compartidos()), r$n),
        if (isTRUE(mostrar_sugerencias())) {
          div(
            class = "sugerencia-breve",
            strong(paste("Sugerencia:", sugerida)),
            p(if (r$metodo == "pearson") {
              "Pearson resume una relación lineal entre variables cuantitativas. La normalidad no debe usarse como único criterio para elegirlo o descartarlo."
            } else {
              "Spearman resume una relación monotónica basada en rangos. No exige normalidad, pero sí requiere que el orden de los valores sea interpretable y que la relación que se desea resumir sea monotónica."
            }),
            tags$small("Para profundizar en los criterios de selección, consulte bibliografía especializada o cursos de estadística.")
          )
        }
      )
    })

    tablas_apa_data <- reactive({
      r <- resultado(); req(r)
      allqu_tablas_correlaciones(r)
    })

    tabla_html <- function(tabla) {
      tags$table(
        class = "table tabla-apa-multiple",
        tags$thead(
          tags$tr(lapply(names(tabla), function(nm) tags$th(nm)))
        ),
        tags$tbody(
          lapply(seq_len(nrow(tabla)), function(i) {
            tags$tr(lapply(tabla[i, , drop = FALSE], function(x) tags$td(as.character(x))))
          })
        )
      )
    }

    output$tablas_apa <- renderUI({
      r <- resultado(); req(r)
      tablas <- tablas_apa_data()
      simbolo <- if (r$metodo == "pearson") "r" else "ρ"

      tagList(lapply(names(tablas), function(titulo) {
        nota <- if (identical(titulo, "Correlaciones entre dimensiones")) {
          paste0(
            "Nota. Se presenta el triángulo inferior de la matriz dimensional. ",
            simbolo, " = coeficiente de correlación. * p < .05. ** p < .01. *** p < .001."
          )
        } else if (identical(titulo, "Correlaciones entre puntajes totales")) {
          paste0(
            "Nota. Los puntajes totales se presentan en una tabla separada de sus dimensiones. ",
            simbolo, " = coeficiente de correlación. * p < .05. ** p < .01. *** p < .001."
          )
        } else if (r$modo == "estructurada" && r$nivel_estructurado == "ambos") {
          paste0(
            "Nota. La tabla cruza el puntaje total y las dimensiones de dos constructos distintos. ",
            "Incluye total a total, dimensión a total y dimensión a dimensión; no incluye el total con sus propias dimensiones. ",
            simbolo, " = coeficiente de correlación. * p < .05. ** p < .01. *** p < .001."
          )
        } else if (r$modo == "dos") {
          paste0("Nota. ", simbolo, " = coeficiente de correlación; gl = grados de libertad.")
        } else {
          paste0(
            "Nota. Se presenta el triángulo inferior de la matriz. ",
            simbolo, " = coeficiente de correlación. ",
            if (length(r$parte_todo)) "— = no se informa: la dimensión forma parte del puntaje total (correlación parte-todo). " else "",
            "* p < .05. ** p < .01. *** p < .001."
          )
        }

        div(
          class = "bloque-tabla-apa",
          tags$p(class = "titulo-apa", tags$strong(titulo)),
          div(class = "tabla-navegable tabla-apa", tabla_html(tablas[[titulo]])),
          tags$p(class = "nota-apa", tags$em(nota))
        )
      }))
    })

    output$interpretacion <- renderUI({
      r <- resultado(); req(r)
      if (r$modo == "dos") {
        coef <- r$matriz[1, 2]
        pval <- r$pmat[1, 2]
        tabla <- data.frame(
          Indicador = c("Coeficiente", "Significación estadística"),
          Evidencia = c(
            paste0(if (r$metodo == "pearson") "r" else "ρ", " = ", formato_num_apa(coef, 2)),
            p_texto_apa(pval)
          ),
          `Dato para interpretar` = c(
            "Signo y magnitud del coeficiente",
            "Comparación de p con .05"
          ),
          Interpretación = c(
            paste0(
              "La relación es ", direccion_correlacion(coef),
              " y de magnitud ", magnitud_correlacion(coef), "."
            ),
            if (pval < .05) {
              "Se encontró evidencia de una correlación distinta de cero en la muestra analizada."
            } else {
              "No se encontró evidencia suficiente de una correlación distinta de cero en la muestra analizada."
            }
          ),
          check.names = FALSE
        )
        tagList(
          tabla_interpretacion_ui(tabla),
          allqu_marco_interpretacion_ui(
            paste0("El coeficiente ", if (r$metodo == "pearson") "r" else "ρ", " = ", formato_num_apa(coef,2), " describe una asociación ", direccion_correlacion(coef), " de magnitud ", magnitud_correlacion(coef), "."),
            if (r$metodo == "pearson") "Pearson resume la fuerza y dirección de una relación lineal entre variables cuantitativas." else "Spearman resume la fuerza y dirección de una relación monotónica basada en rangos; no requiere normalidad y no exige que la relación sea lineal.",
            if (r$metodo == "pearson") "Revise linealidad, independencia, casos influyentes y la información de distribución relevante para la inferencia." else "Revise monotonicidad, independencia, empates y casos influyentes. Una relación en U puede ser sistemática y aun así quedar mal resumida por Spearman.",
            "Puede describir la dirección, magnitud e incertidumbre de la asociación en la muestra dentro del alcance del diseño.",
            "Una correlación no demuestra causalidad. Cambiar Pearson por Spearman tampoco corrige observaciones dependientes o medidas repetidas.",
            "Reproduzca la correlación en R y compare el coeficiente. Luego pruebe el otro método solo si puede explicar qué pregunta diferente está respondiendo."
          )
        )
      } else {
        upper <- upper.tri(r$matriz)
        valores <- abs(r$matriz[upper])
        ps <- r$pmat[upper]
        pares <- which(upper, arr.ind = TRUE)
        idx <- which.max(valores)
        i <- pares[idx, 1]
        j <- pares[idx, 2]
        tabla <- data.frame(
          Indicador = c("Relaciones evaluadas", "Relaciones con p < .05", "Mayor magnitud observada"),
          Evidencia = c(
            as.character(length(valores)),
            as.character(sum(ps < .05, na.rm = TRUE)),
            paste0(r$etiquetas[i], " a ", r$etiquetas[j], ": ", formato_num_apa(r$matriz[i, j], 2))
          ),
          `Dato para interpretar` = c(
            "Número de pares incluidos",
            "Cantidad de relaciones con evidencia estadística",
            "Valor absoluto del coeficiente"
          ),
          Interpretación = c(
            "La matriz resume todas las relaciones incluidas en el análisis.",
            "Estas relaciones requieren interpretación individual junto con su magnitud y sustento teórico.",
            paste0("La relación de mayor magnitud es ", direccion_correlacion(r$matriz[i, j]),
                   " y ", magnitud_correlacion(r$matriz[i, j]), ".")
          ),
          check.names = FALSE
        )
        tagList(
          tabla_interpretacion_ui(tabla),
          if (r$modo == "estructurada") {
            tags$p(class = "nota-supuestos",
                   "Cuando se seleccionan ambos niveles, Allqu presenta una tabla de puntajes totales y tablas cruzadas entre constructos. Estas conservan las correlaciones total a total, dimensión a total y dimensión a dimensión entre constructos distintos.")
          }
        )
      }
    })

    output$opciones_supuestos <- renderUI({
      r <- resultado(); req(r)
      opciones_allqu_supuestos_ui("correlacion", r$metodo %||% r$recomendada %||% "")
    })

    output$cumplimiento <- renderUI({
      r <- resultado(); req(r)
      filas <- list()
      if (identical(r$metodo, "pearson")) {
        for (i in seq_along(r$variables)) {
          nrm <- r$normas[[i]]
          estado_p <- estado_por_p(nrm$p, .05, "mayor_igual")
          forma_razonable <- is.finite(nrm$skew) && is.finite(nrm$kurtosis) && abs(nrm$skew) <= 1 && abs(nrm$kurtosis) <= 1
          estado <- if (estado_p == "verde") "verde" else if (forma_razonable && is.finite(r$n) && r$n >= 50) "amarillo" else estado_p
          filas[[length(filas)+1]] <- fila_supuesto(
            estado,
            paste0("Distribución e influencia: ", r$etiquetas[i]),
            paste0("Shapiro W = ", ifelse(is.na(nrm$W), "NA", round(nrm$W,3)), "; ", p_texto_apa(nrm$p), "; asimetría = ", round(nrm$skew,2), "; curtosis = ", round(nrm$kurtosis,2)),
            "La inferencia de Pearson debe revisarse junto con la forma de la distribución, el tamaño muestral y observaciones influyentes; Shapiro-Wilk no funciona como interruptor Pearson/Spearman.",
            if (estado == "verde") "No aparece una alerta importante en esta evidencia." else "Revise Q-Q, histograma y casos influyentes. Una alerta de normalidad no obliga por sí sola a cambiar a Spearman."
          )
        }
        if (identical(r$modo, "dos")) filas[[length(filas)+1]] <- fila_supuesto(
          "revision", "Linealidad", "Revisión mediante diagrama de dispersión",
          "Pearson resume asociación lineal; la nube de puntos debe ser razonablemente representable mediante una tendencia recta.",
          "Revise el gráfico. Una forma curva puede producir un r pequeño aunque exista una relación sistemática."
        )
      } else {
        filas[[1]] <- fila_supuesto(
          "revision", "Monotonicidad", "Revisión mediante diagrama de dispersión",
          "Al aumentar una variable, la otra debería tender consistentemente a aumentar o a disminuir, aunque la forma no sea una recta.",
          "Spearman puede resumir relaciones monotónicas no lineales. Una relación en U no es monotónica y puede producir rho cercano a cero aunque exista un patrón fuerte."
        )
        filas[[2]] <- fila_supuesto(
          "verde", "Normalidad", "No requerida por Spearman",
          "Spearman opera sobre rangos; la normalidad no es un supuesto del coeficiente.",
          "No cambie a Spearman únicamente porque Shapiro-Wilk resulte significativo; elija el coeficiente según la pregunta, nivel de medición y forma de la relación."
        )
        filas[[3]] <- fila_supuesto(
          "revision", "Empates y observaciones influyentes", "Revise la cantidad de valores repetidos y el gráfico",
          "Los rangos reducen sensibilidad a magnitudes extremas, pero muchos empates y patrones inusuales todavía pueden afectar la información disponible.",
          "Inspeccione la distribución y el gráfico; usar rangos no elimina todos los problemas de calidad de datos."
        )
      }
      filas[[length(filas)+1]] <- fila_supuesto(
        "revision", "Independencia entre unidades", "Debe justificarse por el diseño",
        "Las parejas de observaciones deben corresponder a unidades independientes entre sí, salvo que se use un procedimiento que modele la dependencia.",
        "Si una misma persona aporta varias filas tratadas como independientes, cambiar Pearson por Spearman no resuelve el problema. Considere una estructura de medidas repetidas o un modelo mixto en Hatun Allqu."
      )
      tabla_cumplimiento_ui(do.call(rbind, filas), nota = "Las condiciones responden a preguntas distintas. Ninguna prueba aislada determina automáticamente el coeficiente que debe utilizarse.")
    })


    # v1.1.1: restauración de la figura interactiva de correlaciones y lectura determinista.
    grafico_obj <- reactive({
      r <- resultado(); req(r)
      if (identical(r$modo, "dos")) {
        validate(need(nrow(r$datos) >= 2, "No hay suficientes casos completos para generar el gráfico."))
      } else {
        validate(need(length(allqu_variables_mapa_correlacion(r)) >= 2,
                      "No hay suficientes variables para generar el mapa de correlaciones."))
      }
      allqu_figura_correlaciones(r, input$mostrar_ecuacion)
    })
    output$grafico <- renderPlot({ print(grafico_obj()) })

    output$lectura_grafico <- renderUI({
      r <- resultado(); req(r)
      if (identical(r$modo, "dos")) {
        coef <- r$matriz[1,2]
        allqu_lectura_grafico_ui(
          if (r$metodo == "pearson") "Cada punto es un caso y la línea resume la tendencia lineal entre las dos variables. Si varios casos tienen los mismos valores, el punto se dibuja más grande." else "Cada punto es un caso. La curva orientativa ayuda a inspeccionar si el patrón mantiene una dirección monotónica; el coeficiente se calcula sobre rangos.",
          paste0("La asociación es ", direccion_correlacion(coef), " y su magnitud es ", magnitud_correlacion(coef), " (", if(r$metodo=="pearson") "r" else "ρ", " = ", formato_num_apa(coef,2), ")."),
          if (r$metodo == "pearson") "Revise linealidad, concentración de puntos, casos alejados y si una recta representa razonablemente la nube." else "Revise monotonicidad, empates y observaciones que cambien sustancialmente el orden. Una forma en U no queda bien resumida por Spearman.",
          "La figura y el coeficiente no demuestran causalidad. Tampoco corrigen dependencia entre observaciones repetidas.",
          "comunicacion"
        )
      } else {
        m <- r$matriz; diag(m) <- NA_real_; idx <- which.max(abs(m)); ij <- arrayInd(idx, dim(m))
        par_txt <- if(length(idx) && is.finite(m[idx])) paste0("La asociación de mayor magnitud absoluta es ", rownames(m)[ij[1]], " con ", colnames(m)[ij[2]], " (", formato_num_apa(m[idx],2), ").") else "Revise conjuntamente las asociaciones mostradas."
        allqu_lectura_grafico_ui(
          "Cada celda representa una correlación; la intensidad y dirección del color ayudan a comparar el patrón global de asociaciones.",
          par_txt,
          "Busque bloques de variables que se muevan conjuntamente, asociaciones inesperadas y redundancias muy altas antes de pasar a modelos posteriores.",
          "Una matriz de correlaciones no establece causalidad ni sustituye la evaluación de estructura factorial cuando la pregunta es psicométrica.",
          "pedagogico"
        )
      }
    })

    output$estadisticos_adicionales <- renderUI({
      r <- resultado(); req(r)
      contenido <- tagList(
        p(paste0("Casos disponibles: ", r$n_inicial, ".")),
        p(paste0("Casos analizados: ", r$n, ".")),
        p(paste0("Casos excluidos por información incompleta: ", r$excluidos, ".")),
        p("Tratamiento de datos perdidos: eliminación por lista.")
      )
      if (r$modo == "dos" && r$metodo == "pearson" && r$n > 3) {
        coef <- r$matriz[1, 2]; z <- atanh(coef); se <- 1 / sqrt(r$n - 3)
        li <- tanh(z - 1.96 * se); ls <- tanh(z + 1.96 * se)
        contenido <- htmltools::tagAppendChildren(contenido, p(paste0("IC 95 % de r: [", formato_num_apa(li, 2), ", ", formato_num_apa(ls, 2), "].")))
      } else if (r$modo == "dos" && r$metodo == "spearman") {
        contenido <- htmltools::tagAppendChildren(contenido, p("El intervalo de confianza de Spearman no se muestra por defecto en este módulo."))
      }
      contenido
    })

    output$metodologia <- renderUI({
      tagList(
        p("Los supuestos y condiciones se interpretan como evidencias para revisar, no como interruptores automáticos entre Pearson y Spearman."),
        tags$small("La lectura de la figura se genera determinísticamente a partir del mismo resultado y los mismos datos que producen el gráfico.")
      )
    })

    detalle_supuestos_data <- reactive({
      r <- resultado(); req(r)
      allqu_detalle_correlacion(r)
    })
    output$detalle_supuestos <- renderUI({ detalle_supuestos_ui(detalle_supuestos_data(), "Revise los diagramas antes de interpretar la magnitud y dirección de la correlación.") })
    output$descargar_detalle_supuestos <- downloadHandler(
      filename=function() "informe_diagnostico_correlacion_allqu.docx",
      content=function(file) {
        r <- resultado(); req(r)
        allqu_word_supuestos_correlacion(file, r, input$incluir_graficos_diagnosticos)
      }
    )


    output$metodo_referencias <- renderUI({
      r <- resultado(); req(r)
      id_cor <- if (identical(r$metodo, "pearson")) "pearson" else "spearman"
      allqu_metodo_referencias_ui(
        c(id_cor, "shapiro_wilk"),
        paste0("Se aplicó correlación de ", if (id_cor == "pearson") "Pearson" else "Spearman", ". La decisión se documenta junto con la revisión de supuestos y gráficos.")
      )
    })

    output$exportar_word <- downloadHandler(
      filename = function() "tablas_correlaciones_allqu.docx",
      content = function(file) {
        tablas <- tablas_apa_data()
        r <- resultado(); req(r)
        allqu_word_correlaciones(file, tablas, r$metodo)
      }
    )

    output$exportar_excel <- downloadHandler(
      filename = function() "correlaciones_allqu.xlsx",
      content = function(file) {
        tablas <- tablas_apa_data()
        r <- resultado(); req(r)
        if (!requireNamespace("openxlsx", quietly = TRUE)) {
          stop("Para exportar a Excel instala openxlsx.")
        }
        wb <- openxlsx::createWorkbook()
        for (i in seq_along(tablas)) {
          nombre_hoja <- paste0("Tabla_", i)
          openxlsx::addWorksheet(wb, nombre_hoja)
          openxlsx::writeData(wb, nombre_hoja, tablas[[i]], startRow = 2)
          openxlsx::writeData(wb, nombre_hoja, names(tablas)[i], startRow = 1)
          openxlsx::setColWidths(wb, nombre_hoja, cols = seq_len(ncol(tablas[[i]])), widths = "auto")
        }
        openxlsx::addWorksheet(wb, "Matriz_completa")
        completa <- as.data.frame(r$matriz)
        completa <- cbind(Variable = r$etiquetas, completa)
        openxlsx::writeData(wb, "Matriz_completa", completa)
        openxlsx::setColWidths(wb, "Matriz_completa", cols = seq_len(ncol(completa)), widths = "auto")
        openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
      }
    )

    output$exportar_png <- downloadHandler(
      filename = function() "figura_correlaciones_allqu.png",
      content = function(file) {
        allqu_png_correlaciones(file, grafico_obj())
      }
    )
    codigo_r_correlacion <- reactive({
      r <- resultado(); req(r)
      if (identical(input$modo, "dos")) {
        codigo <- sprintf(
          'base_cor <- datos[c("%s", "%s")]\nbase_cor <- base_cor[complete.cases(base_cor), , drop = FALSE]\ncor.test(base_cor[["%s"]], base_cor[["%s"]], method = "%s", exact = FALSE)',
          input$x, input$y, input$x, input$y, r$metodo
        )
      } else {
        vars <- paste(sprintf('"%s"', r$variables), collapse = ", ")
        codigo <- sprintf(
          'variables <- c(%s)\nbase_cor <- datos[variables]\nbase_cor <- base_cor[complete.cases(base_cor), , drop = FALSE]\ncor(base_cor, method = "%s")',
          vars, r$metodo
        )
      }
      list(codigo=codigo, decision=paste0("Método: ", tools::toTitleCase(r$metodo), ". Se utilizan los mismos casos completos que alimentaron el resultado mostrado."))
    })
    output$procedimiento_correlacion <- renderUI({ z<-codigo_r_correlacion(); req(z); procedimiento_r_ui(z$codigo,z$decision) })


    datos_r_analisis <- reactive({
      r <- resultado(); req(r)
      d <- as.data.frame(datos_compartidos()[, r$variables, drop=FALSE], check.names=FALSE)
      d[complete.cases(d),,drop=FALSE]
    })
    transformaciones_r <- reactive({ r<-resultado(); req(r); c(paste0("Se conservaron casos completos para: ", paste(r$etiquetas, collapse=", "), "."), paste0("Coeficiente elegido: ", if(r$metodo=="pearson") "Pearson (asociación lineal)" else "Spearman (asociación monotónica basada en rangos)", "."), "La normalidad no se utilizó como regla automática para decidir Pearson o Spearman.") })

    output$datos_r_info <- renderUI({ allqu_resumen_dataset_ui(datos_r_analisis(), transformaciones_r()) })
    output$descargar_rds_r <- downloadHandler(filename=function() paste0("datos_analisis_correlación.rds"), content=function(file) saveRDS(datos_r_analisis(), file))
    output$descargar_csv_r <- downloadHandler(filename=function() paste0("datos_analisis_correlación.csv"), content=function(file) utils::write.csv(datos_r_analisis(), file, row.names=FALSE, fileEncoding="UTF-8", na=""))
    receta_reproduccion <- function(file = NULL) {
        r <- resultado(); req(r)
        if (is.null(r$datos)) {
          seleccion <- as.data.frame(lapply(datos_compartidos()[r$variables], convertir_numerica),
                                     check.names = FALSE)
          r$datos <- seleccion[stats::complete.cases(seleccion), , drop = FALSE]
          validate(need(nrow(r$datos) == r$n &&
                          isTRUE(all.equal(stats::cor(r$datos, method = r$metodo), r$matriz)),
                        "La base cambió. Vuelva a ejecutar la correlación antes de descargarla."))
        }
        allqu_proyecto_correlacion(file, r, input$mostrar_ecuacion, fuente_resultado(), raiz_proyecto_r,
                                  input$incluir_graficos_diagnosticos)
      }
    observeEvent(resultado(), {
      req(resultado())
      if (!isTRUE(ejecucion_registrable())) return()
      ejecucion_registrable(FALSE)
      allqu_anotar_receta_r(session, receta_reproduccion())
    }, ignoreInit = TRUE)

    output$descargar_paquete_r <- downloadHandler(
      filename=function() paste0("Allqu_Correlación_para_R_", Sys.Date(), ".zip"),
      content = receta_reproduccion
    )

  })
}
