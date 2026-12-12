# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_asociaciones_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="barra-contextual aq23-contexto", div(h2("Asociar categorías"), p("Seleccione dos variables categóricas directamente en pantalla."))),
    tags$details(class="hatun-guia-inicio suite-plegable", tags$summary("Para comenzar"), tags$ol(tags$li("Seleccione dos variables categóricas diferentes."), tags$li("Revise la tabla de contingencia y las frecuencias esperadas."), tags$li("Interprete la asociación junto con su tamaño y las celdas que más contribuyen al patrón."))),
    allqu_aula_ui("asociaciones"),
    div(class="aq23-workbench",
      card(class="card-seccion aq23-variables", fill=FALSE, card_header("Variables. dos variables"), uiOutput(ns("banco_variables")), uiOutput(ns("selector_filas")), uiOutput(ns("selector_columnas")), uiOutput(ns("alerta"))),
      card(class="card-seccion aq23-config", fill=FALSE, card_header("Ejecutar"), p(class="text-muted", "Allqu elegirá χ² o Fisher según las frecuencias esperadas."), div(class="aq23-actions", actionButton(ns("analizar"), "Analizar asociación", class="btn btn-primary"), actionButton(ns("nuevo"), "Cambiar variables", class="btn btn-outline-secondary"))),
      card(class="card-seccion aq23-status", fill=FALSE, card_header("Estado"), uiOutput(ns("estado")), uiOutput(ns("estado_resultado")))
    ),
    shiny::div(class="aq23-results",
      botones_exportacion_ui(ns),
      navset_card_tab(id=ns("resultados_tabs"),
      bslib::nav_panel("Resumen", uiOutput(ns("estrategia"))),
      bslib::nav_panel("Supuestos y condiciones", uiOutput(ns("cumplimiento")), uiOutput(ns("opciones_supuestos"))),
      bslib::nav_panel("Contingencia", div(class="tabla-navegable tabla-apa", tableOutput(ns("contingencia"))), uiOutput(ns("nota_contingencia")), h5("Porcentajes por fila"), div(class="tabla-navegable tabla-apa", tableOutput(ns("porcentajes_fila"))), h5("Porcentajes por columna"), div(class="tabla-navegable tabla-apa", tableOutput(ns("porcentajes_columna")))),
      bslib::nav_panel("Tabla", uiOutput(ns("titulo_apa")), div(class="tabla-navegable tabla-apa", tableOutput(ns("tabla_apa"))), uiOutput(ns("nota_apa")), h5("Residuos tipificados"), div(class="tabla-navegable tabla-apa", tableOutput(ns("residuos")))),
      bslib::nav_panel("Gráficos y lectura", div(class="aq-plot-panel",
        div(class="aq-plot-hint", strong("Patrón de asociación"), span("El tamaño relativo de las áreas permite reconocer qué combinaciones de categorías son más frecuentes.")),
        div(class="aq-plot-download", downloadButton(ns("exportar_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
        plotOutput(ns("mosaico"), height="100%"), uiOutput(ns("lectura_grafico")))),
      bslib::nav_panel("Interpretación", uiOutput(ns("campos_reporte"))),
      bslib::nav_panel("Método y referencias", uiOutput(ns("metodo_referencias"))),
      bslib::nav_panel("Reproducir en R", uiOutput(ns("datos_r_info")), div(class="aq-export-row", downloadButton(ns("descargar_rds_r"), "Datos RDS", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_csv_r"), "Datos CSV", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_paquete_r"), "Análisis para R", class="btn btn-primary btn-sm")), uiOutput(ns("procedimiento_asociacion")))
    ))
  )
}

mod_asociaciones_server <- function(id, datos_compartidos, nombres_reportes,
                                      metadatos_variables = reactiveVal(NULL), initial_state = reactive(NULL), on_result = NULL,
                                      archivo_fuente = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    mantener_outputs_allqu_activos(session, output, c('banco_variables', 'selector_filas', 'selector_columnas', 'alerta', 'estado', 'estado_resultado', 'estrategia', 'supuestos', 'contingencia', 'porcentajes', 'tabla', 'interpretacion', 'grafico', 'lectura_grafico', 'codigo', 'hay_resultados'))

    resultado <- reactiveVal(NULL)
    contexto_replica <- reactiveVal(NULL)
    output$banco_variables <- renderUI({
      d <- datos_compartidos()
      if (is.null(d)) return(div(class="alert alert-warning","No hay una base activa."))
      vars <- tryCatch(candidatas(), error=function(e) character(0))
      banco_variables_allqu_ui(d, vars, metadatos_variables(), "Variables categóricas disponibles")
    })


    # v1.0.0. persistencia del proceso
    observe({
      st <- initial_state()
      if (!is.null(st) && is.null(isolate(resultado()))) resultado(st)
    })
    observeEvent(resultado(), {
      val <- resultado()
      if (!is.null(val) && is.function(on_result)) on_result("asociaciones", val)
    }, ignoreInit = TRUE)


    candidatas <- reactive({
      req(datos_compartidos())
      variables_elegibles(datos_compartidos(), metadatos_variables(), analisis = "asociacion")
    })

    output$selector_filas <- renderUI({
      vars <- candidatas()
      validate(need(length(vars) >= 2, "Se requieren al menos dos variables categóricas."))
      selectInput(session$ns("filas"), "Variable 1", choices = choices_para_reporte(vars, nombres_reportes))
    })

    output$selector_columnas <- renderUI({
      vars <- candidatas()
      validate(need(length(vars) >= 2, "Se requieren al menos dos variables categóricas."))
      selectInput(session$ns("columnas"), "Variable 2", choices = choices_para_reporte(vars, nombres_reportes),
                  selected = if (length(vars) >= 2) vars[2] else vars[1])
    })

    output$alerta <- renderUI({
      req(input$filas, input$columnas)
      if (identical(input$filas, input$columnas)) {
        div(class = "alert alert-warning", "Selecciona dos variables diferentes.")
      } else {
        div(class = "alert alert-success",
            "Combinación válida para examinar asociación entre categorías.")
      }
    })

    observeEvent(list(input$filas, input$columnas), {
      resultado(NULL)
    }, ignoreInit = TRUE)

    observeEvent(input$nuevo, resultado(NULL))

    observeEvent(input$analizar, {
      req(datos_compartidos())
      avisar_validacion(need(nzchar(input$filas %||% "") && nzchar(input$columnas %||% ""), "Seleccione las dos variables categóricas."))
      avisar_validacion(need(input$filas != input$columnas, "Selecciona variables diferentes."))

      configuracion <- list(filas = input$filas, columnas = input$columnas, semilla = 11220L,
                            nombre_filas = nombre_para_reporte(input$filas, nombres_reportes),
                            nombre_columnas = nombre_para_reporte(input$columnas, nombres_reportes))
      datos <- as.data.frame(datos_compartidos()[c(input$filas, input$columnas)], check.names = FALSE)
      r <- allqu_calcular_asociacion(datos, configuracion,
                                     validar = function(ok, mensaje) avisar_validacion(need(ok, mensaje)))
      contexto_replica(list(datos = datos, fuente = archivo_fuente(), configuracion = configuracion))
      resultado(r)
    })

    observeEvent(resultado(), {
      r <- resultado()
      if (!is.null(r)) showNotification(
        "Asociación calculada correctamente. Revise frecuencias, supuestos, tabla y gráfico.",
        type="message", duration=5
      )
    }, ignoreInit=TRUE)

    output$hay_resultados <- reactive(!is.null(resultado()))
    outputOptions(output, "hay_resultados", suspendWhenHidden = FALSE)

    output$estado_resultado <- renderUI({
      r <- resultado()
      if (is.null(r)) {
        div(class="alert alert-secondary",
            strong("Resultados"), " Seleccione dos variables distintas y pulse «Analizar asociación».")
      } else {
        div(class="alert alert-success",
            strong("Asociación ejecutada. "),
            "Revise supuestos, estrategia, contingencia, porcentajes, tabla APA, interpretación y gráfico mosaico.")
      }
    })

    output$estado <- renderUI({
      if (is.null(resultado())) {
        div(
          class = "tarjeta-inicial",
          div(class = "tarjeta-inicial-icono", "📋"),
          h3("Aún no has configurado este análisis."),
          p("Pulsa “🎛 Elegir variables” para comenzar."),
          div(class = "flujo-mini",
              span("① Elegir variables"), span("→"),
              span("② Analizar"), span("→"),
              span("③ Revisar resultados"), span("→"),
              span("④ Exportar"))
        )
      }
    })

    output$opciones_supuestos <- renderUI({
      r <- resultado(); req(r)
      opciones_allqu_supuestos_ui("asociacion", if (isTRUE(r$usar_fisher) && !is.null(r$fisher)) "fisher" else "chi-cuadrado")
    })

    output$cumplimiento <- renderUI({
      r <- resultado(); req(r)
      req(r)
      pct_ok <- 100 * r$prop_menor_5
      estado_celdas <- if (!r$alguna_menor_1 && r$prop_menor_5 <= .20) "verde" else "rojo"
      filas <- list(
        fila_supuesto(
          estado_celdas,
          "Frecuencias esperadas",
          paste0(
            round(pct_ok, 1), "% de celdas con frecuencia esperada < 5; ",
            ifelse(r$alguna_menor_1, "existe al menos una celda < 1", "ninguna celda < 1")
          ),
          "Para usar la aproximación χ² se espera que ninguna frecuencia sea < 1 y que como máximo 20 % de las celdas sean < 5.",
          if (estado_celdas == "verde") {
            "Las frecuencias esperadas se encuentran dentro de los criterios de referencia para χ²."
          } else {
            "Las frecuencias esperadas están fuera de los criterios de referencia; la aproximación χ² requiere atención."
          }
        )
      )
      tabla_cumplimiento_ui(
        do.call(rbind, filas),
        nota = "Cuando las frecuencias esperadas no cumplen los criterios, Allqu calcula la prueba exacta de Fisher cuando es posible."
      )
    })

    output$estrategia <- renderUI({
      r <- resultado(); req(r)
      uso <- resumen_uso_datos_ui(nrow(datos_compartidos()), r$n)
      contenido <- if (r$usar_fisher && !is.null(r$fisher)) {
        div(
          class = "alert alert-warning",
          h4("Estrategia sugerida: prueba exacta de Fisher"),
          p("La distribución de frecuencias esperadas no respalda suficientemente la aproximación χ²."),
          tags$ul(
            tags$li(paste0(round(100 * r$prop_menor_5, 1),
                           "% de las celdas tienen frecuencia esperada menor que 5.")),
            tags$li(paste0("Alguna frecuencia esperada menor que 1: ",
                           ifelse(r$alguna_menor_1, "sí", "no"), "."))
          )
        )
      } else {
        div(
          class = "alert alert-success",
          h4("Estrategia sugerida: χ² de independencia"),
          p("Las frecuencias esperadas permiten utilizar la aproximación χ².")
        )
      }
      tagList(uso, contenido)
    })

    output$contingencia <- renderTable({
      r <- resultado(); req(r)
      tab <- as.data.frame.matrix(r$tab)
      tab <- cbind(Categoría = rownames(tab), tab)
      rownames(tab) <- NULL
      tab
    }, striped = FALSE, bordered = FALSE)

    output$porcentajes_fila <- renderTable({
      r <- resultado(); req(r)
      pct <- round(prop.table(r$tab, margin = 1) * 100, 1)
      salida <- as.data.frame.matrix(pct)
      salida <- cbind(Categoría = rownames(salida), salida)
      rownames(salida) <- NULL
      salida
    }, striped = TRUE, bordered = TRUE)

    output$porcentajes_columna <- renderTable({
      r <- resultado(); req(r)
      pct <- round(prop.table(r$tab, margin = 2) * 100, 1)
      salida <- as.data.frame.matrix(pct)
      salida <- cbind(Categoría = rownames(salida), salida)
      rownames(salida) <- NULL
      salida
    }, striped = TRUE, bordered = TRUE)

    output$nota_contingencia <- renderUI({
      r <- resultado(); req(r)
      tags$p(class = "nota-apa",
             tags$em(paste0("Nota. n = ", r$n,
                            ". Los valores representan frecuencias observadas.")))
    })

    prueba_final <- reactive({
      r <- resultado(); req(r)
      allqu_prueba_asociacion(r)
    })

    output$titulo_apa <- renderUI({
      r <- resultado(); req(r)
      tags$p(
        class = "titulo-apa",
        tags$strong(paste0(
          "Asociación entre ", r$nombre_filas,
          " y ", r$nombre_columnas
        ))
      )
    })

    tabla_apa_data <- reactive({
      r <- resultado(); req(r)
      allqu_tabla_asociacion(r)
    })

    output$tabla_apa <- renderTable(tabla_apa_data(), striped = FALSE, bordered = FALSE)

    output$nota_apa <- renderUI({
      tags$p(class = "nota-apa",
             tags$em("Nota. V de Cramér expresa la magnitud de la asociación. * p < .05. ** p < .01. *** p < .001."))
    })

    output$campos_reporte <- renderUI({
      r <- resultado(); req(r)
      p <- prueba_final()
      tabla <- data.frame(
        Indicador = c("Asociación", "Magnitud"),
        Evidencia = c(
          paste0(p$nombre, if (!is.na(p$estadistico)) paste0(" = ", round(p$estadistico, 2)) else "",
                 "; ", p_texto_apa(p$p)),
          paste0("V de Cramér = ", round(r$v, 3))
        ),
        `Dato para interpretar` = c(
          "Comparación de p con .05",
          "V = 0 indica ausencia de asociación; valores más alejados de 0 indican mayor intensidad"
        ),
        Interpretación = c(
          if (p$p < .05) {
            paste0("Se encontró evidencia de asociación entre ", r$nombre_filas, " y ", r$nombre_columnas, ".")
          } else {
            paste0("No se encontró evidencia suficiente de asociación entre ", r$nombre_filas, " y ", r$nombre_columnas, ".")
          },
          paste0("La intensidad observada de la asociación es ", magnitud_cramer(r$v), ".")
        ),
        check.names = FALSE
      )
      tagList(
        tabla_interpretacion_ui(tabla),
        allqu_marco_interpretacion_ui(
          paste0("Se examinó la asociación entre ",r$nombre_filas," y ",r$nombre_columnas," mediante ",p$nombre,"."),
          "La prueba evalúa si el patrón conjunto de frecuencias difiere del esperado bajo independencia. V de Cramér resume la intensidad de la asociación, no su causa.",
          "Revise frecuencias esperadas, celdas con mayor discrepancia y el tamaño de la tabla. Si la tabla es escasa, una prueba exacta puede responder mejor a la inferencia que el chi-cuadrado asintótico.",
          "Puede describir si existe evidencia de asociación y su magnitud en los datos analizados.",
          "Una asociación categórica no demuestra causalidad ni identifica por sí sola qué mecanismo explica el patrón.",
          "Reproduzca la tabla y la prueba en R; después identifique qué celdas contribuyen más al patrón observado."
        )
      )
    })

    dibujar_mosaico <- function() {
      r <- resultado(); req(r)
      allqu_mosaico_asociacion(r)
    }

    output$mosaico <- renderPlot({
      dibujar_mosaico()
    })

    output$lectura_grafico <- renderUI({
      r <- resultado(); req(r)
      rr <- r$residuos
      if (length(rr) && any(is.finite(rr))) {
        ij <- arrayInd(which.max(abs(rr)), dim(rr))
        obs <- paste0("La mayor discrepancia tipificada se encuentra en la combinación ", rownames(rr)[ij[1]], " × ", colnames(rr)[ij[2]], " (residuo = ", formato_num_apa(rr[ij[1],ij[2]],2), "). V de Cramér = ", formato_num_apa(r$v,2), ".")
      } else obs <- paste0("V de Cramér = ", formato_num_apa(r$v,2), ".")
      allqu_lectura_grafico_ui(
        "El mosaico representa el peso relativo de las combinaciones de categorías; las tablas de residuos permiten identificar dónde el patrón observado se aparta más de la independencia.",
        obs,
        "Contraste las áreas con porcentajes por fila/columna y residuos tipificados. Las celdas pequeñas o con frecuencias esperadas bajas requieren especial cautela.",
        "Una celda grande, un residuo destacado o una asociación significativa no identifican una causa.",
        "comunicacion"
      )
    })

    output$metodo_referencias <- renderUI({
      r <- resultado(); req(r)
      allqu_metodo_referencias_ui(
        c("chi_square", "cramer_v", if (isTRUE(r$usar_fisher)) "fisher_exact" else character()),
        paste0("La asociación entre variables categóricas se resume con χ² y V de Cramér. ", if (isTRUE(r$usar_fisher)) "Allqu también utiliza la prueba exacta de Fisher cuando los recuentos esperados lo aconsejan." else "Los recuentos esperados permiten interpretar la aproximación χ².")
      )
    })

    output$exportar_word <- downloadHandler(filename=function() paste0("Allqu_Asociacion_",Sys.Date(),".docx"), content = function(file) { r <- resultado(); req(r); allqu_word_asociacion(file, r) })
    output$exportar_excel <- downloadHandler(filename=function() paste0("Allqu_Asociacion_",Sys.Date(),".xlsx"), content=function(file){r<-resultado();req(r);exportar_tabla_excel(tabla_apa_data(),file,tabla_tecnica=as.data.frame.matrix(r$tab))})
    output$exportar_png <- downloadHandler(
      filename=function() paste0("Allqu_Asociacion_",Sys.Date(),".png"),
      content=function(file){
        r <- resultado(); req(r)
        allqu_png_asociacion(file, r)
      }
    )

    codigo_r_asociacion <- reactive({
      r <- resultado(); req(r); req(r, input$filas, input$columnas)
      base <- sprintf(
        'base_asociacion <- datos[c("%s", "%s")]\nbase_asociacion <- base_asociacion[complete.cases(base_asociacion), , drop = FALSE]\ntabla <- table(base_asociacion[["%s"]], base_asociacion[["%s"]])\n',
        input$filas, input$columnas, input$filas, input$columnas
      )
      if (isTRUE(r$usar_fisher) && !is.null(r$fisher)) {
        sim <- nrow(r$tab) * ncol(r$tab) > 4
        codigo <- paste0(base, if (sim) 'set.seed(11220L, kind = \"Mersenne-Twister\", normal.kind = \"Inversion\", sample.kind = \"Rejection\")\n' else '',
          'fisher.test(tabla, simulate.p.value = ', ifelse(sim, 'TRUE', 'FALSE'),
          if (sim) ', B = 20000)' else ')',
          '\n\n# Tamaño del efecto: V de Cramér\nchi <- suppressWarnings(chisq.test(tabla, correct = FALSE))\n',
          'n <- sum(tabla)\nk <- min(nrow(tabla) - 1, ncol(tabla) - 1)\n',
          'V <- sqrt(unname(chi$statistic) / (n * k))\nV')
        decision <- "Se utilizó la prueba exacta de Fisher porque las frecuencias esperadas no fueron adecuadas para interpretar χ²."
      } else {
        codigo <- paste0(base,
          'chi <- chisq.test(tabla, correct = FALSE)\nchi\n\n',
          '# V de Cramér\nn <- sum(tabla)\nk <- min(nrow(tabla) - 1, ncol(tabla) - 1)\n',
          'V <- sqrt(unname(chi$statistic) / (n * k))\nV')
        decision <- "Se utilizó χ² de Pearson; las frecuencias esperadas permitieron interpretar esta aproximación."
      }
      list(codigo = codigo, decision = decision)
    })

    output$procedimiento_asociacion <- renderUI({
      z <- codigo_r_asociacion(); req(z)
      procedimiento_r_ui(z$codigo, z$decision)
    })


    datos_r_analisis <- reactive({
      req(resultado(), input$filas, input$columnas)
      d <- as.data.frame(datos_compartidos()[, c(input$filas,input$columnas), drop=FALSE], check.names=FALSE)
      d[complete.cases(d),,drop=FALSE]
    })
    transformaciones_r <- reactive({ r<-resultado(); req(r); c("Se conservaron casos completos en las dos variables categóricas.", if(isTRUE(r$usar_fisher) && !is.null(r$fisher)) "La distribución de frecuencias esperadas llevó a utilizar Fisher." else "Las frecuencias esperadas permitieron utilizar la aproximación chi-cuadrado.", "La significación se interpreta junto con la tabla, residuos y V de Cramér.") })

    output$datos_r_info <- renderUI({ allqu_resumen_dataset_ui(datos_r_analisis(), transformaciones_r()) })
    output$descargar_rds_r <- downloadHandler(filename=function() paste0("datos_analisis_asociación_categórica.rds"), content=function(file) saveRDS(datos_r_analisis(), file))
    output$descargar_csv_r <- downloadHandler(filename=function() paste0("datos_analisis_asociación_categórica.csv"), content=function(file) utils::write.csv(datos_r_analisis(), file, row.names=FALSE, fileEncoding="UTF-8", na=""))
    receta_reproduccion <- function(file = NULL) {
        r <- resultado(); req(r)
        contexto <- contexto_replica()
        if (is.null(contexto)) {
          if (is.null(file)) return(NULL)
          z <- codigo_r_asociacion(); req(z)
          return(allqu_escribir_bundle_r(file, datos_r_analisis(), z$codigo,
                                        "Asociación categórica", transformaciones_r()))
        }
        allqu_proyecto_reproducible(
          file, "Asociacion", "asociacion.R", contexto$datos, names(contexto$datos),
          nrow(contexto$datos), contexto$fuente, raiz_proyecto_r,
          list(configuracion = contexto$configuracion, estadisticos = allqu_referencia_asociacion(r)),
          c("R/asociacion_reproducible.R", "R/referencias_metodologicas.R"),
          c("ggplot2", "officer", "flextable", "ragg", "withr")
        )
      }
    observeEvent(resultado(), {
      req(resultado())
      if (is.null(contexto_replica())) return()
      allqu_anotar_receta_r(session, receta_reproduccion())
    }, ignoreInit = TRUE)

    output$descargar_paquete_r <- downloadHandler(
      filename=function() paste0("Allqu_Asociación_categórica_para_R_", Sys.Date(), ".zip"),
      content = receta_reproduccion
    )

  })
}
