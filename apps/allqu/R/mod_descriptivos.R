# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_descriptivos_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="barra-contextual aq23-contexto", div(h2("Explorar datos"), p("Seleccione una variable y explore sus características antes de decidir el análisis."))),
    tags$details(class="hatun-guia-inicio suite-plegable", tags$summary("Para comenzar"), tags$ol(tags$li("Elija la variable que desea comprender."), tags$li("Decida si necesita describirla en toda la muestra o por grupos."), tags$li("Revise distribución, casos inusuales e interpretación antes de pasar a una prueba inferencial."))),
    allqu_aula_ui("descriptivos"),
    div(class="aq23-workbench aq23-workbench-simple",
      card(class="card-seccion aq23-config", fill=FALSE, card_header("Variable y configuración"),
        uiOutput(ns("selector_variable")),
        div(class="aq23-actions", actionButton(ns("analizar"), "Analizar", class="btn btn-primary"), actionButton(ns("nuevo_analisis"), "Cambiar variable", class="btn btn-outline-secondary"))
      ),
      card(class="card-seccion aq23-status", fill=FALSE, card_header("Estado"), uiOutput(ns("estado_inicial")))
    ),
    conditionalPanel(condition=sprintf("output['%s']", ns("hay_resultados")),
      shiny::div(class="aq23-results",
        botones_exportacion_ui(ns),
        navset_card_tab(id=ns("resultados_tabs"),
        bslib::nav_panel("Resumen", uiOutput(ns("resumen_descriptivos_ui"))),
        bslib::nav_panel("Interpretación", uiOutput(ns("interpretacion"))),
        bslib::nav_panel("Distribución y lectura", uiOutput(ns("distribucion_ui"))),
        bslib::nav_panel("Caja y lectura", uiOutput(ns("boxplot_panel"))),
        bslib::nav_panel("Reproducir en R", uiOutput(ns("datos_r_info")), div(class="aq-export-row", downloadButton(ns("descargar_rds_r"), "Datos RDS", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_csv_r"), "Datos CSV", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_paquete_r"), "Análisis para R", class="btn btn-primary btn-sm")), uiOutput(ns("procedimiento_descriptivos")))
      ))
    )
  )
}

mod_descriptivos_server <- function(id, datos_compartidos, nombres_reportes,
                                      metadatos_variables = reactiveVal(NULL), initial_state = reactive(NULL), on_result = NULL,
                                      archivo_fuente = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    mantener_outputs_allqu_activos(session, output, c('selector_variable', 'estado', 'resumen_descriptivos_ui', 'distribucion_ui', 'tabla', 'histograma_panel', 'histograma', 'boxplot_panel', 'boxplot', 'codigo', 'hay_resultados'))

    resultados_guardados <- reactiveVal(NULL)
    contexto_replica <- reactiveVal(NULL)

    # v1.0.14. Presentación descriptiva orientada a lectura.
    tabla_html_descriptiva <- function(tabla) {
      if (is.null(tabla) || !nrow(tabla)) return(tags$p(class="text-muted", "No hay datos válidos para mostrar."))
      encabezado <- tags$thead(tags$tr(lapply(names(tabla), tags$th)))
      cuerpo <- tags$tbody(lapply(seq_len(nrow(tabla)), function(i) {
        tags$tr(lapply(tabla[i, , drop = FALSE], function(z) tags$td(as.character(z))))
      }))
      tags$table(class="table table-sm tabla-apa aq-desc-table", encabezado, cuerpo)
    }

    id_seguro_grupo <- function(i) paste0("grupo_", as.integer(i))

    # v1.0.0. persistencia del proceso
    observe({
      st <- initial_state()
      if (!is.null(st) && is.null(isolate(resultados_guardados()))) resultados_guardados(st)
    })
    observeEvent(resultados_guardados(), {
      val <- resultados_guardados()
      if (!is.null(val) && is.function(on_result)) on_result("descriptivos", val)
    }, ignoreInit = TRUE)

    variable_es_agrupacion <- function(var) {
      dat <- datos_compartidos()
      if (is.null(dat) || !var %in% names(dat)) return(FALSE)
      x <- dat[[var]]
      meta <- metadatos_variables()
      fila <- if (!is.null(meta)) meta[meta$Variable == var, , drop = FALSE] else NULL
      tipo <- if (!is.null(fila) && nrow(fila) == 1) trimws(fila$`Tipo detectado`) else ""
      tipo <- normalizar_tipo_ayllu(tipo)
      if (nzchar(tipo)) return(tipo_es_categorico_ayllu(tipo))
      validos <- x[!is.na(x)]
      n_unicos <- length(unique(validos))
      ((is.factor(x) || is.character(x) || is.logical(x)) && n_unicos >= 2 && n_unicos <= 100 && n_unicos < length(validos)) ||
        (is.numeric(x) && n_unicos >= 2 && n_unicos <= 20)
    }

    output$selector_variable <- renderUI({
      req(datos_compartidos())
      vars <- variables_elegibles(datos_compartidos(), metadatos_variables(), analisis = "descriptivos")
      validate(need(length(vars) > 0, "La base no contiene variables analizables."))
      seleccion <- input$variable
      if (is.null(seleccion) || !seleccion %in% vars) seleccion <- vars[1]
      candidatas_grupo <- setdiff(names(datos_compartidos()), seleccion)
      candidatas_grupo <- candidatas_grupo[vapply(candidatas_grupo, variable_es_agrupacion, logical(1))]
      tagList(
        selectInput(
          session$ns("variable"),
          "Variable",
          choices = choices_para_reporte(vars, nombres_reportes),
          selected = seleccion
        ),
        selectInput(
          session$ns("grupo"),
          "Agrupar por (opcional)",
          choices = c("Sin agrupación" = "", choices_para_reporte(candidatas_grupo, nombres_reportes)),
          selected = if (!is.null(input$grupo) && input$grupo %in% candidatas_grupo) input$grupo else ""
        ),
        div(class="form-text", "Use Agrupar por para obtener descriptivos separados por horario, grupo, turno u otra variable categórica. No ejecuta pruebas de significación.")
      )
    })

    observeEvent(input$variable, resultados_guardados(NULL), ignoreInit = TRUE)
    observeEvent(input$grupo, resultados_guardados(NULL), ignoreInit = TRUE)
    observeEvent(input$nuevo_analisis, resultados_guardados(NULL))

    observeEvent(input$analizar, {
      req(datos_compartidos())
      avisar_validacion(need(length(input$variable) > 0 && any(nzchar(input$variable)), "Seleccione la variable que desea describir."))
      original <- datos_compartidos()[[input$variable]]
      nombre <- nombre_para_reporte(input$variable, nombres_reportes)
      grupo_var <- if (!is.null(input$grupo) && nzchar(input$grupo)) input$grupo else NULL
      agrupada <- !is.null(grupo_var)
      grupo_nombre <- if (agrupada) nombre_para_reporte(grupo_var, nombres_reportes) else NULL
      grupo_original <- if (agrupada) datos_compartidos()[[grupo_var]] else NULL

      if (agrupada) {
        avisar_validacion(
          need(grupo_var %in% names(datos_compartidos()), "La variable de agrupación ya no está disponible."),
          need(!identical(grupo_var, input$variable), "La variable descrita y la variable de agrupación deben ser diferentes.")
        )
        grupo_chr <- as.character(grupo_original)
        grupo_valido <- !is.na(grupo_chr) & nzchar(trimws(grupo_chr))
        avisar_validacion(need(length(unique(grupo_chr[grupo_valido])) >= 2, "La variable de agrupación debe contener al menos dos grupos válidos."))
      }

      numerica <- suppressWarnings(convertir_numerica(original))
      proporcion_numerica <- mean(!is.na(numerica))

      # La caracterización realizada por el investigador tiene prioridad sobre
      # la inferencia técnica.
      meta <- metadatos_variables()
      fila_meta <- if (!is.null(meta)) meta[meta$Variable == input$variable, , drop = FALSE] else NULL
      tipo_detectado <- if (!is.null(fila_meta) && nrow(fila_meta) == 1) trimws(fila_meta$`Tipo detectado`) else ""
      tipo_detectado <- normalizar_tipo_ayllu(tipo_detectado)
      es_cuantitativa_meta <- tipo_es_cuantitativo_ayllu(tipo_detectado)
      es_cuantitativa <- if (nzchar(tipo_detectado)) {
        es_cuantitativa_meta
      } else {
        is.numeric(original) || isTRUE(proporcion_numerica >= .80)
      }

      configuracion <- list(variable = input$variable, grupo = grupo_var, nombre = nombre,
                            grupo_nombre = grupo_nombre, cuantitativa = es_cuantitativa)
      datos_usados <- as.data.frame(datos_compartidos()[unique(c(input$variable, grupo_var))], check.names = FALSE)
      r <- allqu_calcular_descriptivos(datos_usados, configuracion,
                                      validar = function(ok, mensaje) avisar_validacion(need(ok, mensaje)))
      contexto_replica(list(datos = datos_usados, fuente = archivo_fuente(), configuracion = configuracion))
      resultados_guardados(r)
    })

    output$hay_resultados <- reactive(!is.null(resultados_guardados()))
    outputOptions(output, "hay_resultados", suspendWhenHidden = FALSE)
    output$es_cuantitativa <- reactive({
      r <- resultados_guardados()
      !is.null(r) && identical(r$tipo, "cuantitativa")
    })
    outputOptions(output, "es_cuantitativa", suspendWhenHidden = FALSE)

    output$estado_inicial <- renderUI({
      r <- resultados_guardados()
      if (is.null(r)) {
        return(div(
          class = "alert alert-secondary aq-desc-status aq-desc-status-pending",
          strong("Listo para analizar."),
          br(),
          "Seleccione una variable y pulse Analizar. Puede describir toda la muestra o elegir Agrupar por."
        ))
      }
      div(
        class = "alert alert-success aq-desc-status aq-desc-status-complete",
        tags$span(class = "aq-desc-status-dot", `aria-hidden` = "true"),
        strong("Análisis completado."),
        br(),
        if (isTRUE(r$agrupada)) {
          paste0(r$nombre, " se analizó por ", r$grupo_nombre, ".")
        } else {
          paste0(r$nombre, " se analizó correctamente.")
        }
      )
    })

    tabla_exportable <- reactive({
      r <- resultados_guardados(); req(r)
      if (isTRUE(r$agrupada) && !is.null(r$tabla_grupos)) return(r$tabla_grupos)
      if (r$tipo == "cuantitativa") {
        d <- r$descriptivos
        data.frame(Variable=r$nombre,n=d$n,Media=round(d$mean,2),Mediana=round(d$median,2),`Desv. estándar`=round(d$sd,2),Mínimo=round(d$min,2),Máximo=round(d$max,2),Asimetría=round(d$skew,2),Curtosis=round(d$kurtosis,2),Atípicos=r$atipicos,check.names=FALSE)
      } else r$tabla
    })

    output$resumen_descriptivos_ui <- renderUI({
      r <- resultados_guardados(); req(r)
      if (isTRUE(r$agrupada) && length(r$grupos_orden)) {
        tarjetas <- lapply(seq_along(r$grupos_orden), function(i) {
          g <- r$grupos_orden[[i]]
          tab <- r$tablas_por_grupo[[g]]
          n_grupo <- if (!is.null(r$resumen_grupos)) r$resumen_grupos[r$resumen_grupos$Grupo == g, "Casos del grupo"][1] else NA
          card(
            class="card-seccion aq-desc-group-card", fill=FALSE,
            card_header(tags$span(strong(paste0("Grupo: ", g)), if (!is.na(n_grupo)) paste0(" · n = ", n_grupo) else "")),
            div(class="tabla-navegable tabla-apa", tabla_html_descriptiva(tab))
          )
        })
        return(tagList(
          div(class="aq-desc-intro", strong(paste0("Resultados separados por ", r$grupo_nombre)), p("Cada grupo conserva su propia tabla para facilitar la lectura y la comparación descriptiva.")),
          div(class="aq-desc-group-grid", tarjetas),
          uiOutput(session$ns("estadisticos_adicionales"))
        ))
      }
      tab <- if (identical(r$tipo, "cuantitativa")) tabla_cuantitativa_vertical(r) else tabla_categorica_con_total(r$tabla, r$total, r$perdidos)
      tagList(
        div(class="aq-desc-intro", strong(r$nombre), p(if (identical(r$tipo,"cuantitativa")) "Resumen de tendencia central, dispersión y forma." else "Frecuencias y porcentajes de cada categoría.")),
        div(class="tabla-navegable tabla-apa", tabla_html_descriptiva(tab)),
        uiOutput(session$ns("estadisticos_adicionales"))
      )
    })

    output$tabla_descriptivos <- renderTable({
      r <- resultados_guardados(); req(r)
      if (isTRUE(r$agrupada) && !is.null(r$tabla_grupos)) return(r$tabla_grupos)
      if (r$tipo == "cuantitativa") {
        d <- r$descriptivos
        data.frame(
          Variable = r$nombre,
          n = d$n,
          Media = round(d$mean, 2),
          Mediana = round(d$median, 2),
          `Desv. estándar` = round(d$sd, 2),
          Mínimo = round(d$min, 2),
          Máximo = round(d$max, 2),
          Asimetría = round(d$skew, 2),
          Curtosis = round(d$kurtosis, 2),
          Atípicos = r$atipicos,
          check.names = FALSE
        )
      } else r$tabla
    }, striped = FALSE, bordered = FALSE, spacing = "s")

    output$estadisticos_adicionales <- renderUI({
      r <- resultados_guardados(); req(r)
      if (isTRUE(r$agrupada)) {
        return(tagList(
          h5(paste0("Cobertura por ", r$grupo_nombre)),
          div(class="tabla-navegable tabla-apa", tableOutput(session$ns("tabla_resumen_grupos"))),
          p("Los porcentajes de una variable categórica se calculan dentro de cada grupo usando los casos válidos de ese grupo."),
          p("Esta salida es descriptiva. Para evaluar asociación entre dos variables categóricas use Asociar categorías; para comparar una variable cuantitativa entre grupos use Comparar grupos.")
        ))
      }
      pct_perdidos <- if (r$total > 0) round(r$perdidos / r$total * 100, 1) else 0
      if (r$tipo == "cuantitativa") {
        tableOutput(session$ns("tabla_adicional_cuantitativa"))
      } else {
        tagList(
          p(paste0("Casos totales: ", r$total, ".")),
          resumen_uso_datos_ui(nrow(datos_compartidos()), r$validos, "Casos válidos"),
          p(paste0("Casos válidos: ", r$validos, ".")),
          p(paste0("Datos perdidos: ", r$perdidos, " (", pct_perdidos, "%).")),
          p("El porcentaje válido se calcula únicamente con los casos que contienen información.")
        )
      }
    })

    output$tabla_resumen_grupos <- renderTable({
      r <- resultados_guardados(); req(r, isTRUE(r$agrupada), !is.null(r$resumen_grupos))
      r$resumen_grupos
    }, striped = FALSE, bordered = FALSE, spacing = "s")

    output$tabla_adicional_cuantitativa <- renderTable({
      r <- resultados_guardados(); req(r, r$tipo == "cuantitativa")
      pct_perdidos <- if (r$total > 0) round(r$perdidos / r$total * 100, 1) else 0
      data.frame(
        Q1 = round(r$q1, 2),
        Q3 = round(r$q3, 2),
        RIC = round(r$ric, 2),
        `Datos perdidos` = r$perdidos,
        `% perdido` = pct_perdidos,
        check.names = FALSE
      )
    }, striped = FALSE, bordered = FALSE, spacing = "s")

    output$interpretacion <- renderUI({
      r <- resultados_guardados(); req(r)
      if (isTRUE(r$agrupada)) {
        if (r$tipo == "cuantitativa") {
          tab <- r$tabla_grupos
          medias_validas <- tab[is.finite(tab$Media), , drop = FALSE]
          mayor <- if (nrow(medias_validas) > 0) medias_validas[which.max(medias_validas$Media), , drop = FALSE] else NULL
          tags$ul(
            tags$li(paste0("La variable se describió por ", r$grupo_nombre, ". Grupos observados: ", nrow(tab), ".")),
            if (!is.null(mayor)) tags$li(paste0("La media más alta se observa en ", mayor$Grupo, " (M = ", mayor$Media, ").")),
            tags$li("Compare conjuntamente media, mediana, dispersión y tamaño de cada grupo; una diferencia descriptiva no implica por sí sola una diferencia estadísticamente sustentada."),
            tags$li("Use Comparar grupos si desea evaluar inferencialmente las diferencias entre grupos.")
          )
        } else {
          tab <- r$tabla_grupos
          grupos <- unique(tab$Grupo)
          dominantes <- lapply(grupos, function(g) {
            tg <- tab[tab$Grupo == g, , drop = FALSE]
            tg[which.max(tg$`% dentro del grupo`), , drop = FALSE]
          })
          texto_dom <- if (length(dominantes) <= 6) {
            vapply(dominantes, function(z) paste0(z$Grupo, ": ", z$Categoría, " (", z$`% dentro del grupo`, "%)"), character(1))
          } else NULL
          tags$ul(
            tags$li(paste0("La distribución de ", r$nombre, " se presenta separada por ", r$grupo_nombre, ".")),
            if (!is.null(texto_dom)) tags$li(paste0("Categoría más frecuente por grupo: ", paste(texto_dom, collapse = "; "), ".")),
            tags$li("Los porcentajes se calculan dentro de cada grupo para facilitar comparaciones descriptivas."),
            tags$li("Use Asociar categorías si desea evaluar si ambas variables están asociadas.")
          )
        }
      } else if (r$tipo == "cuantitativa") {
        d <- r$descriptivos
        forma <- if (abs(d$skew) < .5) "La distribución es aproximadamente simétrica." else if (d$skew > 0) "La distribución presenta asimetría hacia la derecha." else "La distribución presenta asimetría hacia la izquierda."
        tags$ul(
          tags$li(paste0("Media = ", round(d$mean, 2), "; mediana = ", round(d$median, 2), ".")),
          tags$li(paste0("Desviación estándar = ", round(d$sd, 2), ".")),
          tags$li(forma),
          tags$li(paste0("Posibles valores atípicos según 1.5 RIC: ", r$atipicos, "."))
        )
      } else {
        categoria_principal <- r$tabla$Categoría[1]
        porcentaje_principal <- r$tabla$`% válido`[1]
        tags$ul(
          tags$li(paste0("Categorías observadas: ", nrow(r$tabla), ".")),
          tags$li(paste0("Categoría más frecuente: ", categoria_principal, " (", porcentaje_principal, "% de los casos válidos).")),
          tags$li(paste0("Datos perdidos: ", r$perdidos, "."))
        )
      }
    })

    # v1.0.15. Gráficos por grupo robustos.
    # Se dibujan con una función común para pantalla y PNG, evitando
    # inconsistencias entre dispositivos gráficos del servidor.
    dibujar_grafico_grupo <- function(grupo) {
      r <- resultados_guardados()
      if (is.null(r) || !isTRUE(r$agrupada)) return(invisible(NULL))

      df <- r$datos_grafico[r$datos_grafico$grupo == grupo, , drop = FALSE]
      if (identical(r$tipo, "cuantitativa")) {
        x <- suppressWarnings(as.numeric(df$variable))
        x <- x[is.finite(x)]
        if (length(x) < 2L) {
          graphics::plot.new()
          graphics::text(.5, .5, "No hay suficientes datos válidos en este grupo.", cex = 1.05)
          return(invisible(NULL))
        }
        op <- graphics::par(mar = c(4.6, 4.5, 3.2, 1.2) + .1)
        on.exit(graphics::par(op), add = TRUE)
        h <- graphics::hist(
          x,
          breaks = 12,
          probability = TRUE,
          col = "#8FB7C9",
          border = "#315C7D",
          main = as.character(grupo),
          xlab = r$nombre,
          ylab = "Densidad",
          las = 1
        )
        mu <- mean(x)
        sig <- stats::sd(x)
        if (is.finite(sig) && sig > 0) {
          xx <- seq(min(h$breaks), max(h$breaks), length.out = 240)
          graphics::lines(xx, stats::dnorm(xx, mean = mu, sd = sig), lwd = 2.2, col = "#203F59")
        }
        graphics::box(bty = "l")
      } else {
        catg <- as.character(df$categoria)
        catg <- catg[!is.na(catg) & nzchar(trimws(catg))]
        if (!length(catg)) {
          graphics::plot.new()
          graphics::text(.5, .5, "No hay datos válidos en este grupo.", cex = 1.05)
          return(invisible(NULL))
        }
        tab <- sort(table(catg), decreasing = TRUE)
        pct <- as.numeric(tab) / sum(tab) * 100
        labs <- names(tab)
        pal <- grDevices::colorRampPalette(c("#203F59", "#315C7D", "#20B89A"))(length(pct))
        # v1.0.22: una sola barra apilada, con espacio vertical reservado para
        # la leyenda. Sin un ylim explícito, barplot expande la única barra
        # hasta ocupar casi toda el área y la leyenda termina superpuesta.
        op <- graphics::par(mar = c(4.2, 2.2, 3.8, 1.2) + .1)
        on.exit(graphics::par(op), add = TRUE)
        centro_barra <- graphics::barplot(
          matrix(pct, ncol = 1),
          beside = FALSE,
          horiz = TRUE,
          col = pal,
          border = NA,
          xlim = c(0, 100),
          ylim = c(0, 1.65),
          width = 0.55,
          space = 0.55,
          axes = FALSE,
          main = as.character(grupo),
          xlab = "Porcentaje válido"
        )
        graphics::axis(1, at = seq(0, 100, 25), labels = paste0(seq(0, 100, 25), "%"))

        # v1.0.23: porcentaje centrado dentro de cada segmento de la barra.
        # Los segmentos menores de 5 % se dejan sin texto para evitar solapamientos.
        centros_pct <- cumsum(pct) - pct / 2
        etiquetas_pct <- ifelse(pct >= 5, paste0(format(round(pct, 1), nsmall = 1, trim = TRUE), "%"), "")
        graphics::text(
          x = centros_pct,
          y = rep(as.numeric(centro_barra[[1]]), length(pct)),
          labels = etiquetas_pct,
          col = "white",
          font = 2,
          cex = .82,
          xpd = FALSE
        )

        graphics::legend(
          "top", legend = labs, fill = pal, horiz = TRUE, bty = "n",
          cex = .85, inset = c(0, .02), xpd = FALSE
        )
      }
      invisible(NULL)
    }

    observe({
      r <- resultados_guardados()
      if (is.null(r) || !isTRUE(r$agrupada) || !length(r$grupos_orden)) return()
      for (i in seq_along(r$grupos_orden)) local({
        ii <- i
        g <- as.character(r$grupos_orden[[ii]])
        plot_id <- paste0("distribucion_grupo_", ii)
        dl_id <- paste0("exportar_distribucion_grupo_", ii)

        output[[plot_id]] <- renderPlot({
          dibujar_grafico_grupo(g)
        }, res = 96)
        outputOptions(output, plot_id, suspendWhenHidden = FALSE)

        output[[dl_id]] <- downloadHandler(
          filename = function() paste0(
            "Allqu_Descriptivos_",
            gsub("[^A-Za-z0-9_-]+", "_", iconv(g, to = "ASCII//TRANSLIT", sub = "")),
            "_", Sys.Date(), ".png"
          ),
          content = function(file) {
            grDevices::png(file, width = 2550, height = 1560, res = 300, bg = "white")
            on.exit(grDevices::dev.off(), add = TRUE)
            dibujar_grafico_grupo(g)
          }
        )
        outputOptions(output, dl_id, suspendWhenHidden = FALSE)
      })
    })

    output$distribucion_ui <- renderUI({
      r <- resultados_guardados(); req(r)
      if (isTRUE(r$agrupada) && length(r$grupos_orden)) {
        tarjetas <- lapply(seq_along(r$grupos_orden), function(i) {
          g <- r$grupos_orden[[i]]
          card(
            class="card-seccion aq-desc-group-plot", fill=FALSE,
            card_header(paste0("Grupo: ", g)),
            div(class="aq-plot-download", downloadButton(session$ns(paste0("exportar_distribucion_grupo_", i)), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
            plotOutput(session$ns(paste0("distribucion_grupo_", i)), height=if (identical(r$tipo, "cuantitativa")) "310px" else "220px")
          )
        })
        return(tagList(
          div(class="aq-desc-intro", strong(if (identical(r$tipo,"cuantitativa")) "Histogramas por grupo" else "Barras apiladas por grupo"), p(paste0("Cada gráfico corresponde a un nivel de ", r$grupo_nombre, "."))),
          div(class="aq-desc-group-grid", tarjetas),
          allqu_lectura_grafico_ui(
            paste0("Cada panel representa la distribución de ", r$nombre, " dentro de un nivel de ", r$grupo_nombre, "."),
            "La figura permite comparar forma, concentración y diferencias descriptivas entre los grupos sin convertir esas diferencias visuales en una prueba inferencial.",
            "Revise grupos con pocos casos, escalas distintas, asimetrías, valores poco frecuentes y si las diferencias observadas son coherentes con las tablas descriptivas.",
            "Una separación visual entre grupos no demuestra que la diferencia sea estadísticamente precisa ni causal.",
            "pedagogico"
          )
        ))
      }
      div(class="aq-plot-panel",
        div(class="aq-plot-hint", strong(if (identical(r$tipo,"cuantitativa")) "Distribución" else "Frecuencias y porcentajes"), span(if (identical(r$tipo,"cuantitativa")) "Observe forma, concentración, asimetrías y valores poco frecuentes." else "Una sola barra al 100 % resume la composición completa de la variable.")),
        div(class="aq-plot-download", downloadButton(session$ns("exportar_histograma_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
        plotOutput(session$ns("histograma"), height="380px"),
        allqu_lectura_grafico_ui(
          if (identical(r$tipo,"cuantitativa")) "El histograma muestra cómo se distribuyen los valores de la variable." else "La barra resume la composición porcentual de las categorías observadas.",
          if (identical(r$tipo,"cuantitativa")) paste0("La asimetría estimada es ", round(r$descriptivos$skew,2), " y se identifican ", r$atipicos, " posible(s) valor(es) atípico(s) con la regla 1.5 RIC.") else paste0("La categoría con mayor porcentaje válido es ", r$tabla$Categoría[1], " (", r$tabla$`% válido`[1], " %)."),
          if (identical(r$tipo,"cuantitativa")) "Compare centro, dispersión, forma y posibles valores poco frecuentes; no decida un análisis únicamente por la apariencia de normalidad." else "Revise categorías con frecuencias pequeñas, datos perdidos y si la codificación representa correctamente el significado sustantivo.",
          if (identical(r$tipo,"cuantitativa")) "La forma visual no determina automáticamente qué prueba debe utilizarse." else "Una diferencia porcentual descriptiva no constituye por sí sola evidencia de asociación o diferencia inferencial.",
          "pedagogico"
        )
      )
    })

    output$histograma_panel <- renderUI({
      r <- resultados_guardados(); req(r)
      titulo <- if (r$tipo == "cuantitativa") "Distribución" else "Frecuencias y porcentajes"
      pista <- if (r$tipo == "cuantitativa") {
        if (isTRUE(r$agrupada)) paste0("Se muestran distribuciones separadas por ", r$grupo_nombre, ".") else "Observe forma, concentración, asimetrías y valores poco frecuentes."
      } else {
        if (isTRUE(r$agrupada)) paste0("Cada barra representa la composición porcentual dentro de ", r$grupo_nombre, ".") else "Observe qué categorías concentran mayor proporción de casos válidos."
      }
      div(class="aq-plot-panel",
        div(class="aq-plot-hint", strong(titulo), span(pista)),
        div(class="aq-plot-download", downloadButton(session$ns("exportar_histograma_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
        plotOutput(session$ns("histograma"), height="100%"))
    })

    output$boxplot_panel <- renderUI({
      r <- resultados_guardados(); req(r)
      if (!identical(r$tipo, "cuantitativa")) {
        return(div(class="alert alert-secondary",
          strong("El diagrama de caja no corresponde a esta variable."),
          br(),
          "La variable fue caracterizada como categórica. Revise el tipo de medición en Allqucha si esperaba tratarla como cuantitativa."))
      }
      pista <- if (isTRUE(r$agrupada)) paste0("Compare posición y dispersión entre los grupos de ", r$grupo_nombre, ".") else "La caja resume posición y dispersión; los puntos alejados merecen revisión, no eliminación automática."
      div(class="aq-plot-panel",
        div(class="aq-plot-hint", strong("Resumen visual"), span(pista)),
        div(class="aq-plot-download", downloadButton(session$ns("exportar_boxplot_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
        plotOutput(session$ns("boxplot"), height="100%"),
        allqu_lectura_grafico_ui(
          "La caja resume mediana, cuartiles, dispersión y observaciones alejadas de los límites del boxplot.",
          if (isTRUE(r$agrupada)) paste0("La figura permite comparar la posición y dispersión de ", r$nombre, " entre los grupos de ", r$grupo_nombre, ".") else paste0("Se identifican ", r$atipicos, " posible(s) observación(es) fuera de los límites de 1.5 RIC."),
          "Revise si los puntos alejados corresponden a errores, casos plausibles o subgrupos sustantivos antes de tomar decisiones.",
          "Un punto fuera de los bigotes no es automáticamente un error y no justifica su exclusión.",
          "diagnostico"
        ))
    })

    histograma_obj <- reactive({
      r <- resultados_guardados(); req(r)
      allqu_grafico_descriptivos(r)
    })
    output$histograma <- renderPlot({ print(histograma_obj()) })

    boxplot_obj <- reactive({
      r <- resultados_guardados(); req(r)
      req(r$tipo == "cuantitativa")
      allqu_caja_descriptivos(r)
    })
    output$boxplot <- renderPlot({ print(boxplot_obj()) })

    output$exportar_word <- downloadHandler(
      filename=function() paste0("Allqu_Descriptivos_",Sys.Date(),".docx"),
      content=function(file) {
        r <- resultados_guardados(); req(r)
        allqu_word_descriptivos(file, r)
      }
    )
    output$exportar_excel <- downloadHandler(
      filename=function() paste0("Allqu_Descriptivos_",Sys.Date(),".xlsx"),
      content=function(file) {
        r <- resultados_guardados(); req(r)
        if (!isTRUE(r$agrupada) || !length(r$grupos_orden)) {
          tab <- if (identical(r$tipo,"cuantitativa")) tabla_cuantitativa_vertical(r) else tabla_categorica_con_total(r$tabla, r$total, r$perdidos)
          return(exportar_tabla_excel(tab,file))
        }
        if (!requireNamespace("openxlsx", quietly=TRUE)) stop("Para exportar a Excel instala openxlsx.")
        wb <- openxlsx::createWorkbook()
        for (i in seq_along(r$grupos_orden)) {
          g <- r$grupos_orden[[i]]
          hoja <- substr(gsub("[^A-Za-z0-9_-]+", "_", iconv(paste0("Grupo_", g), to="ASCII//TRANSLIT", sub="")),1,31)
          if (!nzchar(hoja)) hoja <- paste0("Grupo_",i)
          openxlsx::addWorksheet(wb, hoja)
          openxlsx::writeData(wb, hoja, r$tablas_por_grupo[[g]])
          openxlsx::freezePane(wb, hoja, firstRow=TRUE)
          openxlsx::setColWidths(wb, hoja, cols=seq_len(ncol(r$tablas_por_grupo[[g]])), widths="auto")
        }
        openxlsx::saveWorkbook(wb,file,overwrite=TRUE)
      }
    )
    output$exportar_histograma_png <- downloadHandler(
      filename=function() paste0("Allqu_Descriptivos_Distribucion_",Sys.Date(),".png"),
      content=function(file){ allqu_guardar_png_r(file, histograma_obj(), 10, 6.2) }
    )
    output$exportar_boxplot_png <- downloadHandler(
      filename=function() paste0("Allqu_Descriptivos_Caja_",Sys.Date(),".png"),
      content=function(file){ allqu_guardar_png_r(file, boxplot_obj(), 8, 6.2) }
    )

    codigo_r_descriptivos <- reactive({
      r <- resultados_guardados(); req(r); req(r, input$variable)
      if (r$tipo == "cuantitativa" && isTRUE(r$agrupada)) {
        codigo <- paste0(
          'x <- as.numeric(datos[["', input$variable, '"]])\n',
          'g <- as.character(datos[["', r$grupo_variable, '"]])\n',
          'd <- data.frame(x = x, grupo = g)\n',
          'd <- d[!is.na(d$grupo) & nzchar(trimws(d$grupo)), ]\n',
          'aggregate(x ~ grupo, d, function(z) c(n=sum(is.finite(z)), media=mean(z, na.rm=TRUE), sd=sd(z, na.rm=TRUE), mediana=median(z, na.rm=TRUE), Q1=quantile(z,.25,na.rm=TRUE), Q3=quantile(z,.75,na.rm=TRUE), IQR=IQR(z,na.rm=TRUE), min=min(z,na.rm=TRUE), max=max(z,na.rm=TRUE)))'
        )
        decision <- paste0("Variable cuantitativa descrita por ", r$grupo_nombre, "; se muestran estadísticos separados por grupo sin ejecutar una prueba inferencial.")
      } else if (r$tipo == "categorica" && isTRUE(r$agrupada)) {
        codigo <- paste0(
          'x <- as.character(datos[["', input$variable, '"]])\n',
          'g <- as.character(datos[["', r$grupo_variable, '"]])\n',
          'ok <- !is.na(x) & nzchar(trimws(x)) & !is.na(g) & nzchar(trimws(g))\n',
          'tab <- table(g[ok], x[ok])\n',
          'tab\n',
          'prop.table(tab, margin = 1) * 100'
        )
        decision <- paste0("Variable categórica descrita por ", r$grupo_nombre, "; los porcentajes se calculan dentro de cada grupo.")
      } else if (r$tipo == "cuantitativa") {
        codigo <- paste0(
          'x <- datos[["', input$variable, '"]]\n',
          'x <- as.numeric(x)\n',
          'x <- x[is.finite(x)]\n',
          'psych::describe(x)\n',
          'quantile(x, probs = c(.25, .50, .75), na.rm = TRUE)\n',
          'IQR(x, na.rm = TRUE)'
        )
        decision <- "Variable tratada como cuantitativa; se describen tendencia central, dispersión, forma y cuartiles."
      } else {
        codigo <- paste0(
          'x <- datos[["', input$variable, '"]]\n',
          'x <- x[!is.na(x) & nzchar(trimws(as.character(x)))]\n',
          'frecuencias <- sort(table(x), decreasing = TRUE)\n',
          'frecuencias\n',
          'prop.table(frecuencias) * 100'
        )
        decision <- "Variable tratada como categórica; se calculan frecuencias y porcentajes válidos."
      }
      list(codigo = codigo, decision = decision)
    })

    output$procedimiento_descriptivos <- renderUI({
      z <- codigo_r_descriptivos(); req(z)
      procedimiento_r_ui(z$codigo, z$decision)
    })


    datos_r_analisis <- reactive({
      r <- resultados_guardados(); req(r, input$variable)
      vars <- input$variable
      if (isTRUE(r$agrupada) && !is.null(r$grupo_variable) && nzchar(r$grupo_variable)) vars <- c(vars, r$grupo_variable)
      as.data.frame(datos_compartidos()[, unique(vars), drop=FALSE], check.names=FALSE)
    })
    transformaciones_r <- reactive({
      r <- resultados_guardados(); req(r)
      c("Se conservaron las variables seleccionadas para la descripción.", if (isTRUE(r$agrupada)) paste0("La descripción se estratificó por ", r$grupo_nombre, ".") else "No se aplicó agrupación.", "Los valores perdidos se manejan en el código según cada estadístico; la base original no se modifica.")
    })

    output$datos_r_info <- renderUI({ allqu_resumen_dataset_ui(datos_r_analisis(), transformaciones_r()) })
    output$descargar_rds_r <- downloadHandler(filename=function() paste0("datos_analisis_descriptivos.rds"), content=function(file) saveRDS(datos_r_analisis(), file))
    output$descargar_csv_r <- downloadHandler(filename=function() paste0("datos_analisis_descriptivos.csv"), content=function(file) utils::write.csv(datos_r_analisis(), file, row.names=FALSE, fileEncoding="UTF-8", na=""))
    receta_reproduccion <- function(file = NULL) {
        r <- resultados_guardados(); req(r)
        contexto <- contexto_replica()
        if (is.null(contexto)) {
          if (is.null(file)) return(NULL)
          datos <- datos_r_analisis()
          contexto <- list(datos = datos, configuracion = list(
            variable = input$variable, grupo = r$grupo_variable, nombre = r$nombre,
            grupo_nombre = r$grupo_nombre, cuantitativa = identical(r$tipo, "cuantitativa")
          ))
        }
        allqu_proyecto_reproducible(
          file, "Descriptivos", "descriptivos.R", contexto$datos, names(contexto$datos),
          nrow(contexto$datos), contexto$fuente, raiz_proyecto_r,
          list(configuracion = contexto$configuracion, estadisticos = allqu_referencia_descriptivos(r)),
          "R/descriptivos_reproducibles.R", c("ggplot2", "psych", "officer", "flextable", "ragg")
        )
      }
    observeEvent(resultados_guardados(), {
      req(resultados_guardados())
      if (is.null(contexto_replica())) return()
      allqu_anotar_receta_r(session, receta_reproduccion())
    }, ignoreInit = TRUE)

    output$descargar_paquete_r <- downloadHandler(
      filename=function() paste0("Allqu_Descriptivos_para_R_", Sys.Date(), ".zip"),
      content = receta_reproduccion
    )

  })
}
