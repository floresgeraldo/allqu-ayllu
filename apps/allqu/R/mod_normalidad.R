# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
mod_normalidad_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="barra-contextual aq23-contexto", div(h2("Diagnóstico de supuestos"), p("Seleccione la variable y, si corresponde, el grupo. Los resultados se organizan en pestañas a ancho completo."))),
    tags$details(class="hatun-guia-inicio suite-plegable", tags$summary("Para comenzar"), tags$ol(tags$li("Seleccione la variable o los grupos cuya distribución desea examinar."), tags$li("Integre Shapiro-Wilk con Q-Q, histograma, asimetría, curtosis y casos extremos."), tags$li("No use un valor p de normalidad como regla automática para elegir la prueba posterior."))),
    allqu_aula_ui("normalidad"),
    div(class="aq23-workbench aq23-workbench-simple",
      card(class="card-seccion aq23-config", fill=FALSE, card_header("Variable y configuración"),
        checkboxInput(ns("mostrar_otras"), "Mostrar también variables no identificadas como cuantitativas continuas", FALSE),
        uiOutput(ns("selector_variable")), uiOutput(ns("selector_grupo")),
        div(class="aq23-actions", actionButton(ns("analizar"), "Analizar", class="btn btn-primary"), actionButton(ns("nuevo_analisis"), "Cambiar variable", class="btn btn-outline-secondary"))
      ),
      card(class="card-seccion aq23-status", fill=FALSE, card_header("Estado"), uiOutput(ns("estado_inicial")), uiOutput(ns("advertencia_variable")))
    ),
    conditionalPanel(condition=sprintf("output['%s']", ns("hay_resultados")),
      shiny::div(class="aq23-results",
        botones_exportacion_ui(ns),
        navset_card_tab(id=ns("resultados_tabs"),
        bslib::nav_panel("Resumen", div(class="tabla-navegable tabla-apa", tableOutput(ns("tabla_resumen"))), uiOutput(ns("evidencias"))),
        bslib::nav_panel("Supuestos y condiciones", uiOutput(ns("checklist")), uiOutput(ns("recomendaciones")), uiOutput(ns("opciones_supuestos")), acciones_detalle_supuestos_ui(ns)),
        bslib::nav_panel("Histograma y lectura", div(class="aq-plot-panel",
          div(class="aq-plot-hint", strong("Forma de la distribución"), span("Compare la forma observada con una distribución aproximadamente simétrica y unimodal.")),
          div(class="aq-plot-download", downloadButton(ns("exportar_histograma_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
          plotOutput(ns("histograma"), height="100%"), uiOutput(ns("lectura_histograma")))),
        bslib::nav_panel("Q-Q y lectura", div(class="aq-plot-panel",
          div(class="aq-plot-hint", strong("Lectura Q-Q"), span("Cuanto más siguen los puntos la línea de referencia, mayor compatibilidad visual con normalidad.")),
          div(class="aq-plot-download", downloadButton(ns("exportar_qq_png"), "Descargar PNG", class="btn btn-outline-primary btn-sm")),
          plotOutput(ns("qqplot"), height="100%"), uiOutput(ns("lectura_qq")))),
        bslib::nav_panel("Método y referencias", uiOutput(ns("metodo_referencias"))),
        bslib::nav_panel("Reproducir en R", uiOutput(ns("datos_r_info")), div(class="aq-export-row", downloadButton(ns("descargar_rds_r"), "Datos RDS", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_csv_r"), "Datos CSV", class="btn btn-outline-primary btn-sm"), downloadButton(ns("descargar_paquete_r"), "Análisis para R", class="btn btn-primary btn-sm")), uiOutput(ns("procedimiento_normalidad")))
      ))
    )
  )
}

mod_normalidad_server <- function(
    id,
    datos_compartidos,
    nombres_reportes,
    metadatos_variables = reactiveVal(NULL),
    initial_state = reactive(NULL),
    on_result = NULL,
    archivo_fuente = reactive(NULL)
) {

  moduleServer(id, function(input, output, session) {
    mantener_outputs_allqu_activos(session, output, c('selector_variable', 'estado', 'evidencias', 'tabla', 'histograma', 'lectura_histograma', 'qqplot', 'lectura_qq', 'codigo', 'hay_resultados'))

    resultados_guardados <- reactiveVal(NULL)
    contexto_replica <- reactiveVal(NULL)
    # v1.0.0. persistencia del proceso
    observe({
      st <- initial_state()
      if (!is.null(st) && is.null(isolate(resultados_guardados()))) resultados_guardados(st)
    })
    observeEvent(resultados_guardados(), {
      val <- resultados_guardados()
      if (!is.null(val) && is.function(on_result)) on_result("normalidad", val)
    }, ignoreInit = TRUE)


    output$selector_variable <- renderUI({
      req(datos_compartidos())
      numericas <- variables_elegibles(datos_compartidos(), metadatos_variables(), analisis = "normalidad")
      if (isTRUE(input$mostrar_otras)) {
        otras <- setdiff(names(datos_compartidos()), numericas)
        numericas <- unique(c(numericas, otras))
      }
      validate(need(length(numericas) > 0, "No se encontraron variables cuantitativas analizables."))
      selectInput(session$ns("variable"), "Variable cuantitativa",
                  choices = choices_para_reporte(numericas, nombres_reportes), selected = numericas[1])
    })

    output$selector_grupo <- renderUI({
      req(datos_compartidos())
      categoricas <- variables_elegibles(datos_compartidos(), metadatos_variables(),
                                         analisis = "comparacion", rol = "grupo")
      categoricas <- setdiff(categoricas, input$variable)
      selectInput(session$ns("grupo"), "Evaluar por subgrupos (opcional)",
                  choices = c("Muestra completa" = "", choices_para_reporte(categoricas, nombres_reportes)),
                  selected = "")
    })

    observeEvent(list(input$variable, input$grupo), {
      resultados_guardados(NULL)
    }, ignoreInit = TRUE)


    observeEvent(input$nuevo_analisis, {

      resultados_guardados(NULL)

      updateSelectInput(
        session,
        "variable",
        selected = ""
      )
    })


    observeEvent(input$analizar, {

      req(datos_compartidos())
      avisar_validacion(need(nzchar(input$variable %||% ""), "Seleccione la variable que desea analizar."))

      grupo <- if (!is.null(input$grupo) && nzchar(input$grupo)) input$grupo else NULL
      configuracion <- list(variable = input$variable, grupo = grupo,
                            nombre = nombre_para_reporte(input$variable, nombres_reportes),
                            nombre_grupo = if (!is.null(grupo)) nombre_para_reporte(grupo, nombres_reportes))
      datos <- as.data.frame(datos_compartidos()[unique(c(input$variable, grupo))], check.names = FALSE)
      r <- allqu_calcular_normalidad(datos, configuracion,
                                     validar = function(ok, mensaje) avisar_validacion(need(ok, mensaje)))
      contexto_replica(list(datos = datos, fuente = archivo_fuente(), configuracion = configuracion))
      resultados_guardados(r)
    })


    output$hay_resultados <- reactive({
      !is.null(resultados_guardados())
    })

    outputOptions(
      output,
      "hay_resultados",
      suspendWhenHidden = FALSE
    )


    output$estado_inicial <- renderUI({

      if (is.null(resultados_guardados())) {
        div(
          class = "alert alert-secondary",
          strong("Selecciona una variable y pulsa Analizar."),
          br(),
          "Al cambiar la variable, los resultados anteriores se limpiarán."
        )
      }
    })


    output$advertencia_variable <- renderUI({

      req(resultados_guardados())
      r <- resultados_guardados(); req(r)

      div(
        class = paste("alert", r$tipo$clase),
        strong("Revisión del tipo de variable: "),
        r$tipo$mensaje
      )
    })


    tabla_resumen_data <- reactive({
      r <- resultados_guardados(); req(r)
      allqu_tabla_normalidad(r)
    })

    output$tabla_resumen <- renderTable({
      r <- resultados_guardados(); req(r)
      tabla <- r$resumen_grupos
      if (is.null(r$nombre_grupo)) tabla$Grupo <- NULL
      if (is.null(r$nombre_grupo)) tabla <- cbind(Variable = r$nombre, tabla)
      tabla
    }, striped = FALSE, bordered = FALSE)




    output$lectura_histograma <- renderUI({
      r <- resultados_guardados(); req(r)
      allqu_lectura_grafico_ui(
        "El histograma resume la forma, concentración y dispersión de los valores observados; la curva de referencia, cuando aparece, sirve solo como comparación visual.",
        paste0("Asimetría = ", round(r$descriptivos$skew,2), " y curtosis = ", round(r$descriptivos$kurtosis,2), ". La síntesis debe integrarse con Q-Q, Shapiro-Wilk, tamaño muestral y observaciones atípicas."),
        "Busque asimetría marcada, multimodalidad, colas largas, valores aislados y diferencias entre grupos cuando corresponda.",
        "Una distribución que no parezca normal no ordena automáticamente usar una prueba no paramétrica ni Spearman.",
        "diagnostico"
      )
    })
    output$lectura_qq <- renderUI({
      r <- resultados_guardados(); req(r)
      allqu_lectura_grafico_ui(
        "El gráfico Q-Q compara los cuantiles observados con los que se esperarían bajo una distribución normal.",
        "Cuanto más cerca siguen los puntos la referencia, mayor compatibilidad visual. Las desviaciones sistemáticas en extremos o curvaturas merecen más atención que pequeñas separaciones aisladas.",
        "Revise especialmente colas, curvaturas, puntos extremos y, si hay grupos, si el patrón cambia entre ellos.",
        "El Q-Q no es un veredicto binario de normalidad y tampoco selecciona por sí solo la prueba posterior.",
        "diagnostico"
      )
    })

    output$evidencias <- renderUI({
      r <- resultados_guardados(); req(r)
      e <- r$evidencias

      tagList(
        tags$ul(
          lapply(
            e$bullets,
            function(x) tags$li(x)
          )
        ),

        div(
          class = if (e$total_ok >= 4) {
            "alert alert-success"
          } else if (e$total_ok >= 3) {
            "alert alert-warning"
          } else {
            "alert alert-danger"
          },
          strong("Síntesis: "),
          e$nivel
        )
      )
    })


    output$checklist <- renderUI({
      r <- resultados_guardados(); req(r)
      e <- r$evidencias

      item_check <- function(cumple, texto) {
        tags$li(
          style = "margin-bottom: 8px;",
          HTML(
            paste0(
              if (cumple) "✅ " else "⚠️ ",
              texto
            )
          )
        )
      }

      tags$ul(
        style = "list-style-type: none; padding-left: 0;",

        item_check(
          e$shapiro_ok,
          "Shapiro-Wilk no detecta una desviación significativa"
        ),

        item_check(
          e$asimetria_ok,
          "La asimetría se encuentra dentro de un rango reducido"
        ),

        item_check(
          e$curtosis_ok,
          "La curtosis se encuentra dentro de un rango reducido"
        ),

        item_check(
          e$qq_ok,
          "Los cuantiles muestran una alta alineación con la normal"
        ),

        item_check(
          e$atipicos_ok,
          "No se detectaron valores atípicos mediante 1.5 IQR"
        )
      )
    })


    output$opciones_supuestos <- renderUI({
      req(resultados_guardados())
      opciones_allqu_supuestos_ui("normalidad")
    })

    output$recomendaciones <- renderUI({
      r <- resultados_guardados(); req(r)
      recomendaciones <- r$evidencias$recomendaciones

      tags$ul(
        lapply(
          recomendaciones,
          function(x) tags$li(x)
        )
      )
    })



    detalle_supuestos_data <- reactive({
      r <- resultados_guardados(); req(r)
      allqu_detalle_normalidad(r)
    })
    output$detalle_supuestos <- renderUI({ detalle_supuestos_ui(detalle_supuestos_data(), "La normalidad no debe decidirse mediante una sola prueba.") })
    output$descargar_detalle_supuestos <- downloadHandler(
      filename=function() "informe_diagnostico_normalidad_allqu.docx",
      content=function(file) {
        r <- resultados_guardados(); req(r)
        allqu_word_supuestos_normalidad(file, r, input$incluir_graficos_diagnosticos)
      }
    )


    histograma_obj <- reactive({
      r <- resultados_guardados(); req(r)
      allqu_histograma_normalidad(r)
    })
    output$histograma <- renderPlot({ print(histograma_obj()) })


    output$ayuda_histograma <- renderUI({

      r <- resultados_guardados(); req(r)

      asimetria <- r$descriptivos$skew
      curtosis <- r$descriptivos$kurtosis
      media <- mean(r$variable)
      mediana <- median(r$variable)

      lectura_asimetria <- if (
        abs(asimetria) < 0.5
      ) {
        "La distribución es aproximadamente simétrica."
      } else if (
        asimetria > 0
      ) {
        "La distribución presenta una cola más prolongada hacia la derecha."
      } else {
        "La distribución presenta una cola más prolongada hacia la izquierda."
      }

      lectura_curtosis <- if (
        abs(curtosis) < 1
      ) {
        "La curtosis no sugiere una diferencia marcada respecto de una distribución normal."
      } else if (
        curtosis > 0
      ) {
        "La distribución presenta mayor concentración central o colas más pesadas."
      } else {
        "La distribución presenta una forma más aplanada que la normal."
      }

      cercania_centros <- if (
        abs(media - mediana) <= 0.1 * sd(r$variable)
      ) {
        "La media y la mediana se encuentran próximas."
      } else {
        "La media y la mediana muestran una separación apreciable."
      }

      tagList(
        h5("Cómo leer este histograma"),

        tags$ul(
          tags$li(lectura_asimetria),
          tags$li(lectura_curtosis),
          tags$li(cercania_centros),
          tags$li(
            "Compara la curva observada con la curva normal discontinua."
          ),
          tags$li(
            "Revisa si existe una sola concentración principal o varios agrupamientos."
          ),
          tags$li(
            "Busca barras aisladas o colas extensas que puedan indicar valores atípicos."
          )
        )
      )
    })


    qqplot_obj <- reactive({
      r <- resultados_guardados(); req(r)
      allqu_qq_normalidad(r)
    })
    output$qqplot <- renderPlot({ print(qqplot_obj()) })



    output$ayuda_qq <- renderUI({

      r <- resultados_guardados(); req(r)
      correlacion_qq <- r$evidencias$correlacion_qq

      lectura <- if (
        correlacion_qq >= 0.99
      ) {
        "Los puntos presentan una alineación muy alta con la distribución normal."
      } else if (
        correlacion_qq >= 0.98
      ) {
        "Los puntos presentan una alineación razonablemente alta con la distribución normal."
      } else {
        "Se observan desviaciones que requieren una revisión cuidadosa del gráfico."
      }

      tagList(
        h5("Cómo leer este gráfico Q-Q"),

        tags$ul(
          tags$li(lectura),
          tags$li(
            "Observa si los puntos siguen la diagonal en la zona central."
          ),
          tags$li(
            "Revisa si las separaciones aparecen solamente en los extremos."
          ),
          tags$li(
            "Una curvatura sistemática puede indicar asimetría."
          ),
          tags$li(
            "Uno o pocos puntos muy alejados pueden indicar valores atípicos."
          ),
          tags$li(
            "No se exige que todos los puntos coincidan exactamente con la línea."
          )
        )
      )
    })


    observeEvent(input$guia_histograma, {

      req(resultados_guardados())
      r <- resultados_guardados(); req(r)
      e <- r$evidencias

      showModal(
        modal_guia_visual(
          titulo = "Ayúdame a interpretar el histograma de normalidad",
          introduccion = paste0(
            "Compara la forma observada de ", r$nombre,
            " con la curva normal teórica, sin depender de un solo indicador."
          ),
          pasos = c(
            "Revisa si la distribución es aproximadamente simétrica.",
            "Compara la curva observada con la curva normal discontinua.",
            "Observa si la media y la mediana se encuentran próximas.",
            "Busca colas extensas, picos múltiples o barras aisladas."
          ),
          evidencia = c(
            paste0("Asimetría = ", round(r$descriptivos$skew, 2), "."),
            paste0("Curtosis = ", round(r$descriptivos$kurtosis, 2), "."),
            paste0("Valores atípicos según 1.5 IQR = ", e$atipicos, "."),
            paste0("Síntesis automatizada: ", e$nivel, ".")
          ),
          precauciones = c(
            "Una coincidencia perfecta con la curva normal no es necesaria.",
            "El histograma depende del número de intervalos.",
            "Integra esta lectura con Shapiro-Wilk y el gráfico Q-Q."
          )
        )
      )
    })


    observeEvent(input$guia_qq, {

      req(resultados_guardados())
      r <- resultados_guardados(); req(r)
      e <- r$evidencias

      showModal(
        modal_guia_visual(
          titulo = "Ayúdame a interpretar el gráfico Q-Q",
          introduccion = paste0(
            "El gráfico compara los cuantiles observados de ", r$nombre,
            " con los cuantiles esperados bajo normalidad."
          ),
          pasos = c(
            "Observa primero la zona central y verifica si sigue la diagonal.",
            "Revisa si las desviaciones aparecen solo en los extremos.",
            "Busca curvaturas sistemáticas en forma de arco o de S.",
            "Identifica uno o pocos puntos claramente alejados."
          ),
          evidencia = c(
            paste0("Correlación Q-Q = ", allqu_num_apa(e$correlacion_qq, 3, sin_cero = TRUE), "."),
            paste0("Shapiro-Wilk: ", p_texto_apa(r$shapiro$p.value), "."),
            paste0("Asimetría = ", round(r$descriptivos$skew, 2), "."),
            paste0("Curtosis = ", round(r$descriptivos$kurtosis, 2), ".")
          ),
          precauciones = c(
            "No se exige que todos los puntos coincidan exactamente con la línea.",
            "Desviaciones pequeñas en las colas pueden ser tolerables.",
            "Una curvatura sistemática es más informativa que un punto aislado."
          )
        )
      )
    })
    output$metodo_referencias <- renderUI({
      req(resultados_guardados())
      allqu_metodo_referencias_ui(
        c("shapiro_wilk", "tukey_outliers"),
        "La normalidad se evalúa integrando Shapiro-Wilk con asimetría, curtosis y evidencia gráfica. Un p significativo no se interpreta de forma aislada, especialmente en muestras grandes."
      )
    })

    output$exportar_word <- downloadHandler(filename=function() paste0("Allqu_Normalidad_",Sys.Date(),".docx"), content = function(file) { r <- resultados_guardados(); req(r); allqu_word_normalidad(file, r) })
    output$exportar_excel <- downloadHandler(filename=function() paste0("Allqu_Normalidad_",Sys.Date(),".xlsx"), content=function(file) exportar_tabla_excel(tabla_resumen_data(),file))
    output$exportar_histograma_png <- downloadHandler(
      filename=function() paste0("Allqu_Normalidad_Histograma_",Sys.Date(),".png"),
      content=function(file){
        allqu_guardar_png_r(file, histograma_obj(), 10, 6.2)
      }
    )
    output$exportar_qq_png <- downloadHandler(
      filename=function() paste0("Allqu_Normalidad_QQ_",Sys.Date(),".png"),
      content=function(file){
        allqu_guardar_png_r(file, qqplot_obj(), 8, 7)
      }
    )

    codigo_r_normalidad <- reactive({
      r <- resultados_guardados(); req(r); req(r, input$variable)
      prep <- paste0('x <- datos[["', input$variable, '"]]\nx <- as.numeric(x)\nx <- x[is.finite(x)]\n')
      if (!is.null(input$grupo) && nzchar(input$grupo)) {
        codigo <- paste0(
          'base_norm <- datos[c("', input$variable, '", "', input$grupo, '")]\n',
          'base_norm <- base_norm[complete.cases(base_norm), , drop = FALSE]\n',
          'by(base_norm[["', input$variable, '"]], base_norm[["', input$grupo, '"]], function(x) {\n',
          '  list(descriptivos = psych::describe(x), shapiro = shapiro.test(x))\n',
          '})\n\n', prep,
          'psych::describe(x)\nshapiro.test(x)\nqqnorm(x)\nqqline(x)'
        )
      } else {
        codigo <- paste0(prep,'psych::describe(x)\nshapiro.test(x)\nqqnorm(x)\nqqline(x)')
      }
      list(codigo = codigo, decision = "La normalidad se evalúa con evidencia numérica y gráfica; Shapiro-Wilk no se usa como criterio único.")
    })

    output$procedimiento_normalidad <- renderUI({
      z <- codigo_r_normalidad(); req(z)
      procedimiento_r_ui(z$codigo, z$decision)
    })


    datos_r_analisis <- reactive({
      req(resultados_guardados(), input$variable)
      d <- datos_compartidos()
      vars <- input$variable
      if (!is.null(input$grupo) && nzchar(input$grupo)) vars <- c(vars, input$grupo)
      out <- as.data.frame(d[, unique(vars), drop=FALSE], check.names=FALSE)
      if (length(vars)>1) out <- out[complete.cases(out),,drop=FALSE]
      out
    })
    transformaciones_r <- reactive({ c("Se conservaron las variables utilizadas por el diagnóstico.", if (!is.null(input$grupo) && nzchar(input$grupo)) "Para el análisis por grupos se conservaron casos completos en variable y grupo." else "La función R filtra valores no finitos antes de los diagnósticos.", "Shapiro-Wilk se interpreta junto con evidencia gráfica y descriptiva; no decide por sí solo la prueba posterior.") })

    output$datos_r_info <- renderUI({ allqu_resumen_dataset_ui(datos_r_analisis(), transformaciones_r()) })
    output$descargar_rds_r <- downloadHandler(filename=function() paste0("datos_analisis_diagnóstico_de_distribución.rds"), content=function(file) saveRDS(datos_r_analisis(), file))
    output$descargar_csv_r <- downloadHandler(filename=function() paste0("datos_analisis_diagnóstico_de_distribución.csv"), content=function(file) utils::write.csv(datos_r_analisis(), file, row.names=FALSE, fileEncoding="UTF-8", na=""))
    receta_reproduccion <- function(file = NULL) {
        r <- resultados_guardados(); req(r)
        contexto <- contexto_replica()
        if (is.null(contexto)) {
          if (is.null(file)) return(NULL)
          z <- codigo_r_normalidad(); req(z)
          return(allqu_escribir_bundle_r(file, datos_r_analisis(), z$codigo,
                                        "Diagnóstico de distribución", transformaciones_r()))
        }
        allqu_proyecto_reproducible(
          file, "Normalidad", "normalidad.R", contexto$datos, names(contexto$datos),
          nrow(contexto$datos), contexto$fuente, raiz_proyecto_r,
          list(configuracion = contexto$configuracion, estadisticos = allqu_referencia_normalidad(r),
               incluir_graficos = isTRUE(input$incluir_graficos_diagnosticos)),
          c("R/normalidad_reproducible.R", "R/referencias_metodologicas.R", "apps/allqu/R/supuestos.R"),
          c("ggplot2", "psych", "officer", "flextable", "ragg")
        )
      }
    observeEvent(resultados_guardados(), {
      req(resultados_guardados())
      if (is.null(contexto_replica())) return()
      allqu_anotar_receta_r(session, receta_reproduccion())
    }, ignoreInit = TRUE)

    output$descargar_paquete_r <- downloadHandler(
      filename=function() paste0("Allqu_Diagnóstico_de_distribución_para_R_", Sys.Date(), ".zip"),
      content = receta_reproduccion
    )

  })
}
